package providers

import (
	"fmt"
	"sort"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
)

// strandedCloser is a `*/` that stands after a comment with nothing but
// white space between: the comment ended at its `;` (`/* text; */`, issue
// #411), so the closer is read as code. A banner's closer has more stars,
// and one an earlier version formatted has a space in it (`* /`). Two in a
// row are one. The offsets are bytes of the document.
type strandedCloser struct {
	comment    int      // where the comment ends
	start, end int      // the closer
	after      int      // end, or the end of the `;` that goes with it
	semicolon  Range    // the comment's `;`
	afterPos   Position // after, as a position
	text       string
}

// blankStrandedClosers gives the tokens of the document as they are without
// its stranded closers, each blanked in place, and the closers. Read so, the
// code behind a comment is what it is once the closer is gone: a `:Name`
// after one goes on with its object, and an error there is the code's own.
func blankStrandedClosers(tokens []lexer.Token) ([]lexer.Token, []strandedCloser) {
	if !mayHoldStrandedCloser(tokens) {
		return tokens, nil
	}
	text := []byte(tokensText(tokens))
	original := string(text)
	var closers []strandedCloser
	// A closer can hide the next: in `a /* b; */[1 /* c; */]` the bracket
	// after the slash opens a string.
	for pass := 0; pass < maxNestedCodeBlockDepth; pass++ {
		found := findStrandedClosers(tokens, original, text, 0, 0)
		if len(found) == 0 {
			break
		}
		for _, c := range found {
			for i := c.start; i < c.end; i++ {
				if text[i] == '*' || text[i] == '/' {
					text[i] = ' '
				}
			}
		}
		closers = append(closers, found...)
		tokens = lexer.NewLexer(string(text)).Tokenize()
	}
	if closers == nil {
		return tokens, nil
	}
	sort.Slice(closers, func(i, j int) bool { return closers[i].start < closers[j].start })
	takeLoneSemicolons(tokens, closers)
	line, lineStart, at := 0, 0, 0
	position := func(offset int) Position {
		for ; at < offset; at++ {
			if original[at] == '\n' {
				line, lineStart = line+1, at+1
			}
		}
		return Position{Line: line, Character: utf8.RuneCountInString(original[lineStart:offset])}
	}
	for i := range closers {
		c := &closers[i]
		c.semicolon = Range{Start: position(c.comment - 1), End: position(c.comment)}
		c.afterPos = position(c.after)
	}
	return tokens, closers
}

// mayHoldStrandedCloser spares a document without one the second lexing.
func mayHoldStrandedCloser(tokens []lexer.Token) bool {
	afterComment := false
	for _, t := range tokens {
		switch t.Type {
		case lexer.TokenWhitespace:
			continue
		case lexer.TokenComment:
			afterComment = commentTakesSemicolon(t)
			continue
		case lexer.TokenCodeBlock:
			if strings.Contains(t.Text, "/*") {
				return true
			}
		}
		if afterComment && strings.HasPrefix(t.Text, "*") {
			return true
		}
		afterComment = false
	}
	return false
}

// findStrandedClosers finds the closers of the tokens that start at base of
// the document, those in code blocks included.
func findStrandedClosers(tokens []lexer.Token, original string, text []byte, base, depth int) []strandedCloser {
	var found []strandedCloser
	at := base
	for _, t := range tokens {
		start := at
		at += len(t.Text)
		switch {
		case t.Type == lexer.TokenCodeBlock && depth < maxNestedCodeBlockDepth && strings.Contains(t.Text, "/*"):
			found = append(found, findStrandedClosers(lexer.NewLexer(t.Text[1:]).Tokenize(), original, text, start+1, depth+1)...)
		case commentTakesSemicolon(t) && strings.HasPrefix(t.Text, "/*"):
			if first, end := closerAfter(text, at); end > 0 {
				found = append(found, strandedCloser{comment: at, start: first, end: end, after: end, text: original[first:end]})
			}
		}
	}
	return found
}

// closerAfter returns where the closers that stand at or after offset at
// begin and end, or 0 and 0. A `/` that opens a comment closes none: in
// `2 /* a; */* b; 3` it is a product with a comment on each side.
func closerAfter(text []byte, at int) (first, end int) {
	skip := func(i int, set string) int {
		for i < len(text) && strings.IndexByte(set, text[i]) >= 0 {
			i++
		}
		return i
	}
	for {
		stars := skip(at, " \t\r\n")
		slash := skip(stars, "*")
		if slash == stars {
			return first, end
		}
		slash = skip(slash, " \t")
		if slash >= len(text) || text[slash] != '/' || slash+1 < len(text) && text[slash+1] == '*' {
			return first, end
		}
		if end == 0 {
			first = stars
		}
		at = slash + 1
		end = at
	}
}

// takeLoneSemicolons adds to a closer the `;` behind it that would be left
// as a statement of its own (`/* text; */;`). In `nA := 1 /* text; */;` it
// ends the statement.
func takeLoneSemicolons(tokens []lexer.Token, closers []strandedCloser) {
	at, k := 0, 0
	for i, t := range tokens {
		at += len(t.Text)
		for k < len(closers) && closers[k].comment < at {
			k++ // one in a code block
		}
		if k == len(closers) {
			return
		}
		if t.Type != lexer.TokenComment || closers[k].comment != at {
			continue
		}
		next, end := i+1, at
		for next < len(tokens) && tokens[next].Type == lexer.TokenWhitespace {
			end += len(tokens[next].Text)
			next++
		}
		prev := previousSignificantTokenIndex(tokens, i-1)
		if next < len(tokens) && isStatementEnd(tokens[next]) && (prev < 0 || isStatementEnd(tokens[prev])) {
			closers[k].after = end + 1
		}
	}
}

// name is the closer as a message shows it, a banner's cut short.
func (c strandedCloser) name() string {
	if len(c.text) > 6 {
		return "**…" + c.text[len(c.text)-2:]
	}
	return c.text
}

// checkStrandedClosers says of each closer that it is what has to go.
// Without the `;` the comment would run on into the code below.
func checkStrandedClosers(closers []strandedCloser) []Diagnostic {
	var diagnostics []Diagnostic
	for _, c := range closers {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    c.semicolon,
			Message:  fmt.Sprintf("The comment has ended at this ';', so the '%s' after it is read as code; remove the '%s' and keep the ';'", c.name(), c.name()),
			Code:     CodeCommentTextAfterTerminator,
		})
	}
	return diagnostics
}

// strandedCloserFix takes away the closer behind the `;` d is on.
func strandedCloserFix(d Diagnostic, closers []strandedCloser) (CodeAction, bool) {
	i := sort.Search(len(closers), func(k int) bool {
		return comparePositions(closers[k].semicolon.Start, d.Range.Start) >= 0
	})
	if i == len(closers) || closers[i].semicolon != d.Range {
		return CodeAction{}, false
	}
	c := closers[i]
	return quickFix(d, fmt.Sprintf("Remove the '%s' after the comment", c.name()), []TextEdit{{
		Range: Range{Start: c.semicolon.End, End: c.afterPos},
	}}), true
}

// joinStrandedClosers makes a comment and the closer stranded after it one
// comment token for the formatter, which so leaves the two as they are
// written and lays out the code after them as it does after any comment.
// Read as operators, the closer became `* /` on a line of its own.
func joinStrandedClosers(tokens []lexer.Token) []lexer.Token {
	blanked, closers := blankStrandedClosers(tokens)
	if closers == nil {
		return tokens
	}
	original := tokensText(tokens)
	out := make([]lexer.Token, 0, len(blanked))
	at, k, taken := 0, 0, 0
	for _, t := range blanked {
		start := at
		at += len(t.Text)
		if at <= taken && t.Type != lexer.TokenEOF {
			continue // it went into the comment
		}
		if start < taken {
			gone := original[start:taken]
			t.Line, t.Column = positionAfter(t.Line, t.Column, gone)
			t.Offset += utf8.RuneCountInString(gone)
			start = taken
		}
		t.Text = original[start:at]
		for k < len(closers) && closers[k].comment < at {
			k++
		}
		if k < len(closers) && t.Type == lexer.TokenComment && closers[k].comment == at {
			taken = closers[k].end
			if closers[k].after == taken+1 {
				taken++
			}
			t.Text = original[start:taken]
		}
		out = append(out, t)
	}
	return out
}
