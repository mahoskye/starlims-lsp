// Package providers implements LSP feature providers for SSL.
package providers

import (
	"strings"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
)

// dataSourceHeaderKeywords are the statements that may legally precede the
// raw SQL body of a sql_data_source module: the builder directives
// (:DSN / :TABLENAME / :NULLASBLANK / :INVARIANTDATECOLUMNS := value;) and
// the :PARAMETERS header (issue #104; style-guide schema
// data_source_modules).
var dataSourceHeaderKeywords = map[string]bool{
	"DSN":                  true,
	"TABLENAME":            true,
	"NULLASBLANK":          true,
	"INVARIANTDATECOLUMNS": true,
	"PARAMETERS":           true,
}

// maskLeadingSQLComments blanks out the leading run of terminated SQL
// comments (`/* ... */` blocks and `--` line comments) and returns the
// result. Newlines are preserved and every masked byte becomes a space, so
// positions in the returned string line up with the original. Masking stops
// at the first non-comment content; an unterminated `/*` comment — the SSL
// form, which has no `*/` — is never masked (feature.diagnostics_pipeline
// A16/A17, issue #148).
func maskLeadingSQLComments(content string) string {
	i := 0
	for i < len(content) {
		switch {
		case content[i] == ' ' || content[i] == '\t' || content[i] == '\r' || content[i] == '\n':
			i++
		case content[i] >= utf8.RuneSelf && wideSpace(content[i:]) > 0:
			// White space of any width: the place of a byte-order mark.
			i += wideSpace(content[i:])
		case strings.HasPrefix(content[i:], "--"):
			end := strings.IndexByte(content[i:], '\n')
			if end < 0 {
				end = len(content) - i
			}
			i += end
		case strings.HasPrefix(content[i:], "/*"):
			end := strings.Index(content[i+2:], "*/")
			if end < 0 {
				// Unterminated: SSL comment territory — mask nothing here.
				return maskRange(content, i)
			}
			i += 2 + end + 2
			// Production banners close `*/;`. Left unmasked the `;`
			// aborted the header scan in SplitDataSourceHeader (issue
			// #208, criterion A24), so it is consumed here with any
			// same-line spacing before it.
			//
			// Masking it is a parsing convenience, NOT a judgement that
			// it is harmless. In an SSL document it genuinely is the
			// comment terminator. In a SQL-mode data source it is a
			// misplaced semicolon that STARLIMS rejects outright with
			// "Invalid SQL statement: remove any misplaced
			// semicolons(;)" — confirmed against a live server. That is
			// reported by checkDataSourceBannerSemicolon, which reads
			// the unmasked content (issue #249).
			j := i
			for j < len(content) && (content[j] == ' ' || content[j] == '\t') {
				j++
			}
			if j < len(content) && content[j] == ';' {
				i = j + 1
			}
		default:
			return maskRange(content, i)
		}
	}
	return maskRange(content, len(content))
}

// checkDataSourceHeaderSemicolons reports a semicolon in a SQL-mode
// data source's header region that terminates an *empty* statement.
//
// The body is covered by checkDataSourceSQLSemicolons; the header is not,
// because SplitDataSourceHeader masks it (comments to blanks, and the `;`
// closing a `*/;` banner consumed outright so the directive scan can
// proceed — criterion A24). Masking is a parsing convenience, not a
// verdict that what was masked is harmless.
//
// The rule is about the semicolon, not about any particular spelling
// around it: a data-source body runs as a single SQL command, so a `;`
// with no statement in front of it is a stray separator and STARLIMS
// refuses the document with "Invalid SQL statement: remove any misplaced
// semicolons(;)" — confirmed against a live server. A directive's own
// terminator has content before it and never flags. Deciding on
// emptiness rather than on a `*/;` pattern also covers the shapes a
// pattern misses: `*/` then `;` on its own line, a `;` after a `--`
// banner, and a doubled `;;` between directives (issue #249).
//
// Callers must already know the document is a SQL-mode data source.
func checkDataSourceHeaderSemicolons(region string) []Diagnostic {
	var diagnostics []Diagnostic
	// col counts runes, the unit every provider position counts in
	// (issue #307).
	line, col := 1, 1
	sawContent := false
	for i := 0; i < len(region); {
		c := region[i]
		switch {
		case c == '\n':
			line++
			col = 1
			i++
		case c == ' ' || c == '\t' || c == '\r':
			col++
			i++
		case strings.HasPrefix(region[i:], "/*"):
			end := strings.Index(region[i+2:], "*/")
			if end < 0 {
				return diagnostics
			}
			for _, r := range region[i : i+2+end+2] {
				if r == '\n' {
					line++
					col = 1
				} else {
					col++
				}
			}
			i += 2 + end + 2
		case strings.HasPrefix(region[i:], "--"):
			end := strings.IndexByte(region[i:], '\n')
			if end < 0 {
				return diagnostics
			}
			col += utf8.RuneCountInString(region[i : i+end])
			i += end
		case c == '\'':
			j := i + 1
			for j < len(region) {
				if region[j] == '\'' {
					if j+1 < len(region) && region[j+1] == '\'' {
						j += 2
						continue
					}
					j++
					break
				}
				j++
			}
			for _, r := range region[i:j] {
				if r == '\n' {
					line++
					col = 1
				} else {
					col++
				}
			}
			sawContent = true
			i = j
		case c == ';':
			if !sawContent {
				diagnostics = append(diagnostics, Diagnostic{
					Severity: SeverityError,
					Range: Range{
						Start: Position{Line: line - 1, Character: col - 1},
						End:   Position{Line: line - 1, Character: col},
					},
					Message: "Misplaced semicolon in a SQL data source. Nothing precedes it, so it is a stray statement separator - the body runs as a single SQL command and STARLIMS rejects the document with \"Invalid SQL statement: remove any misplaced semicolons(;)\". Delete it. (A ';' is required only after an SSL comment, and only in SSL documents.)",
					Code:    CodeDatasourceSQLSemicolon,
				})
			}
			sawContent = false
			col++
			i++
		default:
			sawContent = true
			_, size := utf8.DecodeRuneInString(region[i:])
			col++
			i += size
		}
	}
	return diagnostics
}

// maskLeadingSSLBannerComments blanks a leading run of SSL-style block
// comments — `/*` runs closed by `;` rather than `*/` — when a
// data-source header statement follows them.
//
// maskLeadingSQLComments deliberately stops at an unterminated `/*`,
// because for a whole-document verdict that shape means SSL. But a
// banner written in SSL comment style sitting *above* a builder-directive
// header is header furniture, exactly like the `--` runs already made
// transparent here: it says nothing about whether the body below the
// directives is SQL. Left unmasked it aborted the header scan outright,
// so the header came back empty, the directives fell into the body, and
// their `:=` read as a strong SSL marker — classifying a plain SQL data
// source as SSL and lexing its SQL body as SSL. 32 of 1,610 production
// data sources carry this shape (issue #249).
//
// Only the unterminated form is handled; anything with a `*/` ahead is
// left to maskLeadingSQLComments, whose position this must not take.
func maskLeadingSSLBannerComments(content string) string {
	i := 0
	for i < len(content) {
		switch c := content[i]; {
		case c == ' ' || c == '\t' || c == '\r' || c == '\n':
			i++
			continue
		}
		if !strings.HasPrefix(content[i:], "/*") {
			break
		}
		// A `*/` anywhere ahead means this is the SQL comment form.
		if strings.Contains(content[i:], "*/") {
			return content
		}
		semi := strings.IndexByte(content[i:], ';')
		if semi < 0 {
			// No terminator at all: a genuinely unterminated comment, the
			// signal that this document is SSL. Leave it visible.
			return content
		}
		i += semi + 1
	}
	if i == 0 {
		return content
	}
	// Mask only when the banner actually introduces a header; otherwise
	// this is an SSL document whose comment happens to be terminated.
	rest := content[i:]
	for _, line := range strings.SplitAfter(rest, "\n") {
		if strings.TrimSpace(line) == "" {
			continue
		}
		if !isDataSourceHeaderLine(line) {
			return content
		}
		break
	}
	return maskRange(content, i)
}

// blankLeadingMarks writes white space of the same width (an em space:
// three bytes, one character) for every byte-order mark that has nothing
// but white space before it. A file's reader takes the first mark; one
// that follows it is an encoding marker too, and no part of the header
// or the SQL (A46).
func blankLeadingMarks(content string) string {
	for i := 0; i < len(content); {
		r, size := utf8.DecodeRuneInString(content[i:])
		switch {
		case r == '\uFEFF':
			content = content[:i] + "\u2003" + content[i+size:]
		case !unicode.IsSpace(r):
			return content
		}
		i += size
	}
	return content
}

// wideSpace returns the length in bytes of the white space character text
// starts with, or 0 when it starts with anything else.
func wideSpace(text string) int {
	if r, size := utf8.DecodeRuneInString(text); unicode.IsSpace(r) {
		return size
	}
	return 0
}

// maskRange replaces content[:end] with white space, keeping line ends
// and every position after it (blankText).
func maskRange(content string, end int) string {
	if end == 0 {
		return content
	}
	return blankText(content[:end]) + content[end:]
}

// SplitDataSourceHeader splits data-source content into a leading header of
// builder-directive / :PARAMETERS lines and the remaining body. Leading
// terminated SQL comments (the schema's optional header_comment) are
// transparent: they are masked to blanks — positions preserved — so a
// banner before the first directive neither defeats detection nor reaches
// SSL diagnostics (issue #148). Comments among the header statements are
// equally transparent, because a data source's comments are taken out
// before its directives and parameters are read: `--` lines and
// `/* ... */` blocks between two statements when a further header
// statement follows them (issue #208, criteria A25 and A38), and a
// `/* ... */` or `--` comment after a statement on its line or inside
// the :PARAMETERS list (A38). Comments before the body stay with the body.
// A header statement starts with one of the known header keywords and runs
// through the line containing its terminating semicolon; blank lines
// between header statements belong to the header. Content that does not
// start with a header statement returns header == "" and body == content
// unchanged.
//
// The SQL may start on the line the header ends on (A42). The header then
// ends in the middle of that line, with no line end, and the body starts
// with one space for each character of the header on it: the body's first
// line is that line of the document, and a column in it is the document's.
// So the count of line ends in header is the line the body starts on in
// either case, and content[:len(header)] is the header as it was written.
func SplitDataSourceHeader(content string) (header, body string) {
	return splitHeader(content, false)
}

// splitHeader is SplitDataSourceHeader; with sslComments, a `/*` in a
// header statement ends at its `;`, as SSL reads it, whatever `*/` stands
// on a later line.
func splitHeader(content string, sslComments bool) (header, body string) {
	content = blankLeadingMarks(content)
	masked := maskLeadingSQLComments(maskLeadingSSLBannerComments(content))
	lines := strings.SplitAfter(masked, "\n")
	// A leading comment that shares its line with the first statement is
	// read with that line, where it stays a comment and keeps every
	// position after it (commentsAsSSL).
	for k, written := range strings.SplitAfter(content, "\n") {
		if strings.TrimSpace(lines[k]) == "" {
			continue
		}
		if at := skipInlineComments(written, 0); lines[k] != written && at > 0 && at == skipInlineComments(lines[k], 0) {
			lines[k] = written
		}
		break
	}
	parameters := false // a :PARAMETERS statement has been read
	end := 0            // number of leading lines consumed by the header
	cut := 0            // and how much of the line after them, when it ends mid-line
	i := 0
	run := headerCommentRuns{lines: lines, reach: map[int]int{}, tail: map[int]int{}}
	for i < len(lines) && cut == 0 {
		trimmed := strings.TrimSpace(lines[i])
		if trimmed == "" {
			i++
			continue
		}
		// A line holding nothing but stray separators is scanned past
		// rather than treated as the start of the body. Breaking here
		// dropped the directives below it into the body, where their
		// `:=` read as a strong SSL marker and misclassified a SQL
		// document. The separator itself is reported by
		// checkDataSourceHeaderSemicolons (issue #249).
		if strings.Trim(trimmed, "; \t") == "" {
			i++
			continue
		}
		at := headerStatementAt(lines[i], 0)
		if at < 0 && !parameters {
			at = unknownDirectiveAt(lines[i])
		}
		if at >= 0 {
			parameters = parameters || isParametersAt(lines[i], at)
			lines[i] = commentsAsSSL(lines[i], 0, at)
			i, cut = consumeHeaderStatement(lines, i, at, sslComments)
			end = i
			continue
		}
		if strings.HasPrefix(trimmed, "--") || strings.HasPrefix(trimmed, "/*") {
			// A run of comments belongs to the header only when another
			// header statement follows it; otherwise it is body
			// commentary. Masked so the header text never carries SQL
			// comment syntax into SSL diagnostics.
			j := run.end(i)
			if j < 0 {
				break
			}
			for k := i; k < j && k < len(lines); k++ {
				lines[k] = blankText(lines[k])
			}
			// The last comment of the run may close on the statement's
			// own line; that much of the line is comment.
			if tail := run.tail[j]; tail > 0 {
				lines[j] = blankSpan(lines[j], 0, tail)
			}
			i = j
			continue
		}
		break
	}

	if end == 0 && cut == 0 {
		return "", content
	}
	header = strings.Join(lines[:end], "")
	if cut == 0 {
		return header, strings.Join(lines[end:], "")
	}
	shared := lines[end][:cut]
	return header + shared,
		strings.Repeat(" ", utf8.RuneCountInString(shared)) + lines[end][cut:] + strings.Join(lines[end+1:], "")
}

// headerTailWidth returns how many characters of the body's first line
// stand for header text: the header's last line, when the header ends in
// the middle of it (SplitDataSourceHeader).
func headerTailWidth(header string) int {
	return utf8.RuneCountInString(header[strings.LastIndexByte(header, '\n')+1:])
}

// skipInlineComments returns the index in line, from at on, of the first
// text that is neither a blank nor a `/* ... */` comment closed on the
// line.
func skipInlineComments(line string, at int) int {
	for at < len(line) {
		if strings.HasPrefix(line[at:], "/*") {
			closeAt := strings.Index(line[at+2:], "*/")
			if closeAt < 0 {
				return at
			}
			at += 2 + closeAt + 2
			continue
		}
		// White space of any width: blankText writes wide ones.
		r, size := utf8.DecodeRuneInString(line[at:])
		if !unicode.IsSpace(r) {
			return at
		}
		at += size
	}
	return at
}

// headerStatementAt returns where on line, from at on, a header statement
// starts, with nothing before it but blanks and comments closed on the
// line. Otherwise -1.
func headerStatementAt(line string, at int) int {
	at = skipInlineComments(line, at)
	if isDataSourceHeaderLine(line[at:]) && strings.HasPrefix(line[at:], ":") {
		return at
	}
	return -1
}

// unknownDirectiveAt returns where a line starts a statement with a colon
// word that is neither a builder directive nor an SSL keyword (`:TABLENAMES
// t;`), -1 when it does not. Before :PARAMETERS the builder drops it with
// the rest of the header (the SSL runner's RunDS returns [[1]] past it);
// after, it is SQL text, and the SQL fails.
func unknownDirectiveAt(line string) int {
	at := skipInlineComments(line, 0)
	word := leadingColonWord(line[at:])
	if word == "" || dataSourceHeaderKeywords[word] || constants.IsKeyword(word) {
		return -1
	}
	return at
}

// isParametersAt reports whether the statement at line[at:] is :PARAMETERS.
func isParametersAt(line string, at int) bool {
	return leadingColonWord(line[at:]) == "PARAMETERS"
}

// leadingColonWord returns, in upper case, the letters after a leading `:`
// of text; "" when text does not start with `:` and a letter.
func leadingColonWord(text string) string {
	if !strings.HasPrefix(text, ":") {
		return ""
	}
	end := 1
	for end < len(text) && isASCIILetter(text[end]) {
		end++
	}
	return strings.ToUpper(text[1:end])
}

// onlyCommentsFrom reports whether line holds nothing from at on but
// blanks and comments: `/* ... */` closed on the line, and a `--` comment
// to its end.
func onlyCommentsFrom(line string, at int) bool {
	rest := line[skipInlineComments(line, at):]
	return strings.TrimSpace(rest) == "" || strings.HasPrefix(rest, "--")
}

// headerCommentRuns finds where a run of comments between header
// statements ends. reach remembers the answer per line, so a file of many
// comments is read once; tail holds, for a line the run ends on, how much
// of that line still belongs to the run's last comment.
type headerCommentRuns struct {
	lines []string
	reach map[int]int
	tail  map[int]int
}

// end returns the index of the header statement line that follows the run
// of comments and blank lines starting at line i, or -1 when the run is
// followed by anything else. A `--` comment is its line. A block comment
// ends at its `*/`, or, written the SSL way, at its `;`; after it on that
// line may stand further comments, or the header statement itself. When
// both readings are possible the one that reaches a header statement is
// taken, the SQL one first.
func (r *headerCommentRuns) end(i int) int {
	if got, ok := r.reach[i]; ok {
		return got
	}
	got := -1
	if i < len(r.lines) {
		switch trimmed := strings.TrimSpace(r.lines[i]); {
		case trimmed == "" || strings.HasPrefix(trimmed, "--"):
			got = r.end(i + 1)
		case headerStatementAt(r.lines[i], 0) >= 0:
			got = i
		case strings.HasPrefix(trimmed, "/*"):
			for _, closer := range []string{"*/", ";"} {
				k, after := blockCommentClose(r.lines, i, strings.Index(r.lines[i], "/*"), closer)
				// After the comment, on the line it closes on: further
				// comments, one of which may run on over lines in turn.
				for k >= 0 {
					at := skipInlineComments(r.lines[k], after)
					if !strings.HasPrefix(r.lines[k][at:], "/*") {
						break
					}
					k, after = blockCommentClose(r.lines, k, at, "*/")
				}
				if k < 0 {
					continue
				}
				if onlyCommentsFrom(r.lines[k], after) {
					got = r.end(k + 1)
				} else if headerStatementAt(r.lines[k], after) >= 0 {
					got = k
					r.tail[k] = after
				}
				if got >= 0 {
					break
				}
			}
		}
	}
	r.reach[i] = got
	return got
}

// blockCommentClose returns the line on which the block comment that
// opens on line i at open closes with closer, and the index after the
// closer on that line. The line is -1 when the comment does not close.
func blockCommentClose(lines []string, i, open int, closer string) (line, after int) {
	from := open + 2
	for k := i; k < len(lines); k++ {
		if at := strings.Index(lines[k][from:], closer); at >= 0 {
			return k, from + at + len(closer)
		}
		from = 0
	}
	return -1, 0
}

// consumeHeaderStatement reads the header statement that starts on line i
// at from, through its `;`, and returns where the text after it starts:
// the index of a line and, when that is in the middle of the line, how
// far into it. A `;` inside a quoted default is text, not the end.
// Comments in the statement end nothing: a `/* ... */` comment, whatever
// it holds and however many lines it runs over (A44), and a `--` comment
// to the end of its line. A `/*` with no `*/` after it anywhere is a
// comment written the SSL way (`/* note;`): it ends at its `;` and is left
// for the SSL lexer, which reads it as the comment it is.
//
// A statement with no `;` ends where its line does, when what stands
// there can end a value and the next line starts with a word (A43): the
// SQL below it is not more of the list.
func consumeHeaderStatement(lines []string, i, from int, sslComments bool) (line, cut int) {
	var quote byte
	// The keyword is not a value the statement could end on.
	for from < len(lines[i]) && (lines[i][from] == ':' || isASCIILetter(lines[i][from])) {
		from++
	}
	var prev byte // the last character of the statement's text so far
	depth := 0
	for k := i; k < len(lines); k++ {
		for at := from; at < len(lines[k]); at++ {
			line := lines[k]
			c := line[at]
			switch {
			case quote != 0:
				if c == quote {
					quote = 0
				}
				prev = c
			case c == '"' || c == '\'':
				quote = c
			case c == '[':
				// A bracket string, as the builder reads it: a quote in
				// it (`[it's]`) opens nothing.
				quote = ']'
			case c == '-' && strings.HasPrefix(line[at:], "--"):
				lines[k] = blankSpan(line, at, len(line))
				at = len(line)
			case c == '/' && strings.HasPrefix(line[at:], "/*"):
				if closeAt := strings.Index(line[at+2:], "*/"); closeAt >= 0 {
					lines[k] = commentsAsSSL(line, at, at+2+closeAt+2)
					at += 2 + closeAt + 1
					continue
				}
				if last, after := blockCommentClose(lines, k, at, "*/"); last > k && !sslComments {
					lines[k] = blankSpan(line, at, len(line))
					for m := k + 1; m < last; m++ {
						lines[m] = blankText(lines[m])
					}
					lines[last] = blankSpan(lines[last], 0, after)
					k, at = last, after-1
					continue
				}
				// Written the SSL way: to its `;`, which is not the
				// statement's.
				last, after := blockCommentClose(lines, k, at, ";")
				if last < 0 {
					return len(lines), 0
				}
				k, at = last, after-1
			case c == ';':
				return consumeTrailingHeaderComments(lines, k, at+1, sslComments)
			case c == '(' || c == '[' || c == '{':
				depth++
				prev = c
			case c == ')' || c == ']' || c == '}':
				depth--
				prev = c
			case c == ' ' || c == '\t' || c == '\r' || c == '\n':
			case c >= utf8.RuneSelf:
				// White space of any width: blankText writes wide ones.
				r, size := utf8.DecodeRuneInString(line[at:])
				if !unicode.IsSpace(r) {
					prev = c
				}
				at += size - 1
			default:
				prev = c
			}
		}
		from = 0
		if quote == 0 && depth <= 0 && endsValue(prev, lines[k]) && startsWithWord(lines, k+1) {
			return k + 1, 0
		}
	}
	return len(lines), 0
}

func isASCIILetter(c byte) bool {
	return c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z'
}

// endsValue reports whether last, the last character of a statement's
// text on line, can end a value: a name, a number, a string, a closing
// bracket, or the dot of `.T.` and `.F.`. An operator and a comma cannot:
// after them the statement goes on.
func endsValue(last byte, line string) bool {
	switch {
	case isASCIILetter(last), last >= '0' && last <= '9', last == '_',
		last == '"', last == '\'', last == ')', last == ']', last == '}':
		return true
	case last == '.':
		text := strings.ToUpper(strings.TrimRightFunc(line, unicode.IsSpace))
		return strings.HasSuffix(text, ".T.") || strings.HasSuffix(text, ".F.")
	}
	return false
}

// startsWithWord reports whether the text from line k on starts, after
// blank lines and comments, with a word, a number, a string or a keyword
// (`:RETURN`): something that cannot stand after a value in one statement.
func startsWithWord(lines []string, k int) bool {
	rest := textFrom(lines, k)
	if rest == "" {
		return false
	}
	c := rest[0]
	if c == ':' && len(rest) > 1 {
		c = rest[1]
		return isASCIILetter(c) || c == '_'
	}
	return isASCIILetter(c) || c >= '0' && c <= '9' || c == '_' || c == '"' || c == '\''
}

// textFrom returns the text from the start of line k on, past comments and
// blank lines, to the end of the line it is on; "" when there is none.
func textFrom(lines []string, k int) string {
	at := 0
	for k < len(lines) {
		line := lines[k]
		at = skipInlineComments(line, at)
		switch rest := line[at:]; {
		case rest == "" || strings.HasPrefix(rest, "--"):
			k, at = k+1, 0
		case strings.HasPrefix(rest, "/*"):
			last, after := blockCommentClose(lines, k, at, "*/")
			if last < 0 {
				return ""
			}
			k, at = last, after
		default:
			return rest
		}
	}
	return ""
}

// consumeTrailingHeaderComments reads what follows a header statement's
// `;` at lines[k][at:] and returns where the text after the header
// starts, as consumeHeaderStatement does: after SQL comments, which are
// masked, and after a further header statement on the same line, which is
// read as the first was. Anything else on the line is the SQL, and the
// header ends in front of it (A42).
func consumeTrailingHeaderComments(lines []string, k, at int, sslComments bool) (line, cut int) {
	for {
		line := lines[k]
		for at < len(line) && (line[at] == ' ' || line[at] == '\t' || line[at] == '\r') {
			at++
		}
		rest := line[at:]
		switch {
		case strings.TrimSpace(rest) == "":
			return k + 1, 0
		case strings.HasPrefix(rest, "--"):
			lines[k] = blankSpan(line, at, len(line))
			return k + 1, 0
		case strings.HasPrefix(rest, "/*"):
			if closeAt := strings.Index(rest[2:], "*/"); closeAt >= 0 {
				lines[k] = commentsAsSSL(line, at, at+2+closeAt+2)
				at += 2 + closeAt + 2
				continue
			}
			last, after := blockCommentClose(lines, k, at, "*/")
			if last < 0 {
				// No `*/` anywhere: written the SSL way, or with no end.
				return k + 1, 0
			}
			if !(onlyCommentsFrom(lines[last], after) || headerStatementAt(lines[last], after) >= 0) {
				// SQL follows the comment on its last line: the comment
				// is the first of the SQL.
				return k, at
			}
			lines[k] = blankSpan(line, at, len(line))
			for m := k + 1; m < last; m++ {
				lines[m] = blankText(lines[m])
			}
			lines[last] = blankSpan(lines[last], 0, after)
			k, at = last, after
		case headerStatementAt(line, at) == at:
			return consumeHeaderStatement(lines, k, at, sslComments)
		case rest[0] == ';':
			// A stray separator, reported where it stands
			// (checkDataSourceHeaderSemicolons).
			at++
		default:
			return k, at
		}
	}
}

// commentsAsSSL rewrites every `/* ... */` comment in line[from:to] as the
// SSL comment of the same length, closed by `;` where the `*/` stood, so
// that the SSL lexer reads it as a comment and every character after it
// keeps its place. A `;` inside the comment would end it early and
// becomes a blank.
func commentsAsSSL(line string, from, to int) string {
	b := []byte(line)
	for at := from; at+1 < to && at+1 < len(b); at++ {
		if b[at] != '/' || b[at+1] != '*' {
			continue
		}
		closeAt := strings.Index(line[at+2:], "*/")
		if closeAt < 0 || at+2+closeAt+2 > to {
			break
		}
		last := at + 2 + closeAt
		for j := at + 2; j < last; j++ {
			if b[j] == ';' {
				b[j] = ' '
			}
		}
		b[last], b[last+1] = ' ', ';'
		at = last + 1
	}
	return string(b)
}

// blankSpan replaces line[from:to] with white space, keeping line ends.
func blankSpan(line string, from, to int) string {
	if to > len(line) {
		to = len(line)
	}
	if from >= to {
		return line
	}
	return line[:from] + blankText(line[from:to]) + line[to:]
}

// blankText replaces text with white space that keeps every position
// after it, line by line: the same count of bytes and the same count of
// characters. A space is one byte, a no-break space two and an em space
// three, each one character and each white space to the lexer; a line's
// bytes are shared out among as many of them as the line had characters.
// So a comment may hold any character, one outside the basic plane too,
// and what follows it on its line is found where it stands. Only a run
// with more than three bytes to the character (nothing but such
// characters, which no comment with its delimiters is) cannot be shared
// out so, and is filled byte for byte. Line ends stay.
func blankText(text string) string {
	var sb strings.Builder
	sb.Grow(len(text))
	for len(text) > 0 {
		end := strings.IndexAny(text, "\r\n")
		if end < 0 {
			end = len(text)
		}
		if end == 0 {
			sb.WriteByte(text[0])
			text = text[1:]
			continue
		}
		bytes, chars := end, utf8.RuneCountInString(text[:end])
		// Each character takes one byte; the bytes left over go two to
		// an em space and one to a no-break space.
		wide := (bytes - chars) / 2
		mid := (bytes - chars) % 2
		if wide+mid > chars {
			wide, mid = bytes/3, 0
			if bytes%3 == 2 {
				mid = 1
			}
			chars = wide + mid + bytes%3%2
		}
		for i := 0; i < wide; i++ {
			sb.WriteRune('\u2003')
		}
		for i := 0; i < mid; i++ {
			sb.WriteRune('\u00a0')
		}
		for i := wide + mid; i < chars; i++ {
			sb.WriteByte(' ')
		}
		text = text[end:]
	}
	return sb.String()
}

// isDataSourceHeaderLine reports whether a line starts a builder-directive
// or :PARAMETERS header statement.
func isDataSourceHeaderLine(line string) bool {
	return dataSourceHeaderKeywords[leadingColonWord(strings.TrimSpace(line))]
}

// hasStrongSSLMarker reports whether body contains a SQL-exclusive SSL
// construct — decisive evidence that a data-source body is SSL, not SQL
// (issue #153):
//
//   - a non-directive colon keyword (:DECLARE, :IF, :RETURN, :PROCEDURE, …)
//     in **statement-leading** position: the start of the body, or just
//     after a `;`. SSL always writes them there. The position requirement
//     is what separates them from an Oracle-style bind, which sits after
//     an operator — `WHERE s = :default` used to read as the `:DEFAULT`
//     keyword and misclassify a plain SQL document as SSL, which is the
//     loud direction to get wrong (its SQL keywords then report as
//     undeclared variables). Binds whose name is not an SSL keyword were
//     always safe; this makes the colliding names safe too (issue #249).
//     The one SSL keyword that is also a data-source header directive,
//     :PARAMETERS, is excluded; the builder directives (:DSN/:TABLENAME/…)
//     are not SSL keywords, so they never match regardless.
//   - a `:=` assignment. A plain SQL statement never contains one; the
//     inline `:=` defaults of a :PARAMETERS header do, which is why callers
//     scan the body with the directive header already stripped by
//     SplitDataSourceHeader.
//
// Strings and comments are consumed as single tokens, so a `:DECLARE` or
// `:=` inside a SQL string or comment does not trip the check. The
// unterminated SSL comment form is detected separately
// (hasUnterminatedLeadingBlockComment) because the SSL lexer stops a `/*`
// at the first `;`, mis-reading SQL comments.
//
// Note the asymmetry this heuristic is built around: it tests for what
// SQL *cannot* contain rather than for what SSL looks like, and defaults
// to SQL. A document wrongly called SSL floods with bogus diagnostics; one
// wrongly called SQL merely runs fewer checks. Bias toward the quiet
// failure.
//
// With taken, the header holds the :PARAMETERS the builder takes, and the
// defaults of one in the body are no marker: the builder sends it with
// the SQL (the SSL runner's SQL builder puts `:PARAMETERS nB := 2;` in the
// query). Without, a :PARAMETERS in the body is the one the builder takes,
// dropping the SQL before it, and its `:=` stays a marker.
// builderDirectiveName reports whether a keyword is a SQL data source
// builder directive, in any case: in the SQL it is no SSL, whether the
// builder takes it or not.
func builderDirectiveName(keyword string) bool {
	switch strings.ToUpper(keyword) {
	case ":DSN", ":TABLENAME", ":NULLASBLANK", ":INVARIANTDATECOLUMNS":
		return true
	}
	return false
}

func hasStrongSSLMarker(body string, taken bool) bool {
	// Line-leading `--` SQL comments are commentary, not code — a
	// commented-out directive (`--:PARAMETERS p := '';`, corpus-observed)
	// must not read as a `:=` marker (issue #208, criterion A26). So is a
	// `--` comment after SQL on its line (A45); in SSL a `--` there is the
	// decrement, which blankDashComments tells from a comment.
	lines := strings.SplitAfter(body, "\n")
	for i, line := range lines {
		if strings.HasPrefix(strings.TrimSpace(line), "--") {
			lines[i] = blankText(line)
		}
	}
	body = blankDashComments(strings.Join(lines, ""))
	statementLeading, inParameters := true, false
	var prev lexer.Token
	for _, t := range lexer.NewLexer(body).Tokenize() {
		// After a name, `:DSN` lexes as a member access: ':' and `DSN`;
		// so does `: DSN`, which the builder leaves in the SQL.
		if t.Type == lexer.TokenIdentifier && prev.Text == ":" && builderDirectiveName(":"+t.Text) {
			inParameters = true
		}
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			prev = t
		}
		switch t.Type {
		case lexer.TokenWhitespace, lexer.TokenComment:
			// Neither content nor a statement boundary: leave the
			// leading flag as it was.
			continue
		case lexer.TokenKeyword:
			name := strings.ToUpper(strings.TrimPrefix(t.Text, ":"))
			if statementLeading && name != "PARAMETERS" && constants.IsKeyword(name) {
				return true
			}
			// The defaults of a :PARAMETERS after the builder's are no
			// SSL: the builder sends it with the SQL. Nor is a builder
			// directive after the SQL, which the builder takes out from
			// anywhere (RunDS runs `SELECT …` then `:DSN := DATABASE;`).
			inParameters = inParameters || taken && name == "PARAMETERS" || builderDirectiveName(t.Text)
		case lexer.TokenOperator:
			if t.Text == ":=" && !inParameters {
				return true
			}
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			inParameters = false
		}
		// Only a `;` opens a new statement; anything else means the
		// next token sits mid-expression.
		statementLeading = t.Type == lexer.TokenPunctuation && t.Text == ";"
	}
	return false
}

// blankDashComments blanks every `--` comment that stands after other
// text on its line, to the end of the line. Strings and block comments are
// passed over. A `--` is SSL's decrement and stays when it reads as one:
//
//   - after a value (`n--`), when a `;`, a closing bracket, a comma, an
//     operator other than `:=`, or the end of the line follows it;
//   - before a value (`--n`), when it stands after an operator, a comma, a
//     `;` or an opening bracket, the name follows it with no blank
//     between, and after the name comes what may follow a value.
//
// Anything else is a comment: `FROM T -- was x := 1`, `A, -- the count`.
func blankDashComments(body string) string {
	var out []byte
	var prev byte // the last character before here that is not a blank
	for i := 0; i < len(body); i++ {
		c := body[i]
		switch {
		case c == '\'' || c == '"':
			end := strings.IndexByte(body[i+1:], c)
			if end < 0 {
				return finishBlanked(body, out)
			}
			i += end + 1
			prev = c
		case c == '/' && strings.HasPrefix(body[i:], "/*"):
			closer := "*/"
			if !strings.Contains(body[i:], closer) {
				closer = ";"
			}
			end := strings.Index(body[i+2:], closer)
			if end < 0 {
				return finishBlanked(body, out)
			}
			i += 2 + end + len(closer) - 1
		case c == '-' && strings.HasPrefix(body[i:], "--"):
			lineEnd := strings.IndexByte(body[i:], '\n')
			if lineEnd < 0 {
				lineEnd = len(body) - i
			}
			rest := body[i+2 : i+lineEnd]
			if isDecrement(prev, rest) {
				i++
				prev = '-'
				continue
			}
			if out == nil {
				out = []byte(body)
			}
			copy(out[i:i+lineEnd], blankText(body[i:i+lineEnd]))
			i += lineEnd - 1
		case c == ' ' || c == '\t' || c == '\r':
		case c == '\n':
			prev = 0
		default:
			prev = c
		}
	}
	return finishBlanked(body, out)
}

func finishBlanked(body string, out []byte) string {
	if out == nil {
		return body
	}
	return string(out)
}

// isDecrement reports whether a `--` with prev before it on its line (0
// for none) and rest after it, to the end of the line, reads as SSL's
// decrement (blankDashComments).
func isDecrement(prev byte, rest string) bool {
	followsValue := func(text string) bool {
		text = strings.TrimLeft(text, " \t\r")
		if text == "" {
			return true
		}
		if strings.HasPrefix(text, ":=") {
			return false
		}
		return strings.IndexByte(";)]},+-*/^%=<>!.$#", text[0]) >= 0
	}
	if endsValue(prev, "") {
		return followsValue(rest)
	}
	// Before a value: the name with no blank between, then what may
	// follow a value.
	n := 0
	for n < len(rest) && (isASCIILetter(rest[n]) || rest[n] == '_' || n > 0 && rest[n] >= '0' && rest[n] <= '9') {
		n++
	}
	return n > 0 && followsValue(rest[n:])
}

// hasUnterminatedLeadingBlockComment reports whether content begins with a
// `/*` block comment that has no `*/` terminator — the SSL comment form,
// which the comment-termination check must still flag
// (feature.diagnostics_pipeline A16). maskLeadingSQLComments blanks every
// leading terminated SQL comment (closing on `*/`, so embedded `;` and
// string content are irrelevant); if a bare `/*` still leads what remains,
// it is unterminated and the document is SSL, not SQL.
func hasUnterminatedLeadingBlockComment(content string) bool {
	rest := strings.TrimLeftFunc(maskLeadingSQLComments(blankLeadingMarks(content)), unicode.IsSpace)
	return strings.HasPrefix(rest, "/*")
}

// sqlStatementStarts are the words a SQL statement of a data source starts
// with.
var sqlStatementStarts = map[string]bool{
	"SELECT": true, "WITH": true, "INSERT": true, "UPDATE": true,
	"DELETE": true, "MERGE": true, "EXEC": true, "EXECUTE": true,
}

// startsSQLStatement reports whether text starts with a SQL statement: one
// of its first words, and then a blank and something other than what makes
// the word a name of SSL (`Select := 1;`, `With[1]`).
func startsSQLStatement(text string) bool {
	end := strings.IndexFunc(text, func(r rune) bool { return !unicode.IsLetter(r) })
	if end < 0 || !sqlStatementStarts[strings.ToUpper(text[:end])] {
		return false
	}
	rest := strings.TrimLeftFunc(text[end:], unicode.IsSpace)
	return rest != "" && len(rest) < len(text)-end && !strings.ContainsRune(":=;,.[", rune(rest[0]))
}

// unclosedSQLBanner finds the comments that lead a data source with no
// header, are ended the SSL way, with a `;`, and have a SQL statement below
// them, at sql: each is content[c[0]:c[1]], the `;` included. No `*/`
// follows them, so to the database the first one never ends
// (diag.datasource_sql_unclosed_comment). `--` lines may stand between
// them and the SQL. It returns none when there is no such statement.
func unclosedSQLBanner(content string) (comments [][2]int, sql int) {
	// Masking keeps every byte offset.
	masked := maskLeadingSQLComments(blankLeadingMarks(content))
	skipBlank := func(at int) int {
		return len(masked) - len(strings.TrimLeftFunc(masked[at:], unicode.IsSpace))
	}
	for at := skipBlank(0); ; at = skipBlank(at) {
		comment := strings.HasPrefix(masked[at:], "/*")
		closer := "\n"
		switch {
		case comment:
			closer = ";"
		case len(comments) == 0:
			return nil, 0
		case !strings.HasPrefix(masked[at:], "--"):
			if !startsSQLStatement(masked[at:]) {
				return nil, 0
			}
			return comments, at
		}
		length := strings.Index(masked[at:], closer)
		if length < 0 {
			return nil, 0
		}
		start := at
		at += length + 1
		if comment {
			comments = append(comments, [2]int{start, at})
		}
	}
}

// withoutUnclosedBanner returns content with the comments
// unclosedSQLBanner finds blanked, so that the SQL below them is read as it
// will be once they are closed. Lines and columns stay as they are.
func withoutUnclosedBanner(content string) string {
	comments, sql := unclosedSQLBanner(content)
	if len(comments) == 0 {
		return content
	}
	blank := func(r rune) rune {
		if r == '\n' || r == '\r' {
			return r
		}
		return ' '
	}
	return content[:comments[0][0]] + strings.Map(blank, content[comments[0][0]:sql]) + content[sql:]
}

// checkDataSourceUnclosedComment reports each comment unclosedSQLBanner
// finds (diag.datasource_sql_unclosed_comment, issue #421). Callers must
// already know the document is a SQL-mode data source with no header.
func checkDataSourceUnclosedComment(content string) []Diagnostic {
	comments, _ := unclosedSQLBanner(content)
	position := func(offset int) Position {
		before := content[:offset]
		return Position{
			Line:      strings.Count(before, "\n"),
			Character: utf8.RuneCountInString(before[strings.LastIndexByte(before, '\n')+1:]),
		}
	}
	var diagnostics []Diagnostic
	for _, c := range comments {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    Range{Start: position(c[0]), End: position(c[1])},
			Message:  "Comment in a SQL data source is not closed - ';' does not end a SQL comment, so the SQL below it is part of the comment and the query fails. End it with '*/' in place of the ';'",
			Code:     CodeDatasourceSQLUnclosedComment,
		})
	}
	return diagnostics
}

// IsSQLModeDataSource reports whether data-source content is in SQL mode.
// A data-source file is SQL by default — the overwhelmingly common case —
// and only classifies as SSL when its body carries a strong SSL marker
// (hasStrongSSLMarker) or leads with an unterminated SSL comment that has
// no SQL statement below it (issues #153, #421). The directive / :PARAMETERS header is stripped first so its
// keywords and inline `:=` defaults never read as SSL (A13/A17/A18); plain
// SQL (A10), a comment-only stub (A16), and the hybrid header-then-SQL
// shapes all fall through to SQL because their bodies hold no SSL marker.
// Callers must already know the document is a data-source file; this
// function only classifies its content.
func IsSQLModeDataSource(content string) bool {
	header, body := SplitDataSourceHeader(content)
	return IsSQLModeDataSourceSplit(content, header, body)
}

// strayCommentClose reports whether SSL reads a `*/` in body as code, not
// in a comment or a string.
func strayCommentClose(body string) bool {
	tokens := lexer.NewLexer(body).Tokenize()
	for i := 0; i+1 < len(tokens); i++ {
		if tokens[i].Text == "*" && tokens[i+1].Text == "/" && tokens[i+1].Offset == tokens[i].Offset+1 {
			return true
		}
	}
	return false
}

// headerHasParameters reports whether a data source header holds a
// :PARAMETERS keyword.
func headerHasParameters(header string) bool {
	for _, t := range lexer.NewLexer(header).Tokenize() {
		if t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":PARAMETERS") {
			return true
		}
	}
	return false
}

// IsSQLModeDataSourceSplit is IsSQLModeDataSource for a caller that has
// already split the header, so the two cannot drift apart.
//
// When a builder-directive header was found, the body decides and the
// leading-comment signal is not consulted: a banner above the header is
// furniture whatever comment style it uses, and the structure beneath it
// is the stronger evidence. The leading-comment rule still decides the
// headerless shapes it was written for — a comment-only stub, and an SSL
// data source that opens with an unterminated comment (issue #153,
// criteria A16/A22) — unless a SQL statement stands below the comment.
func IsSQLModeDataSourceSplit(content, header, body string) bool {
	if hasStrongSSLMarker(body, headerHasParameters(header)) {
		return false
	}
	// A `/* note;` in a header statement, read the SSL way, may leave SSL
	// below it that a `*/` further down made one comment of (the SSL
	// runner's RunDS returns [1, 2] for `:PARAMETERS aIds := {1, /* more;
	// 2};` above `:RETURN aIds; /* the list */;`). Where that reading
	// leaves the `*/` standing as code, the comment was SQL's.
	if strings.TrimSpace(header) != "" && strings.Contains(content, "/*") {
		if h, b := splitHeader(content, true); h != header && !strayCommentClose(b) && hasStrongSSLMarker(b, headerHasParameters(h)) {
			return false
		}
	}
	if strings.TrimSpace(header) != "" {
		return true
	}
	if !hasUnterminatedLeadingBlockComment(content) {
		return true
	}
	// Nothing in the body is SSL's. With a SQL statement below it the
	// comment is a SQL data source's, closed the wrong way (issue #421).
	comments, _ := unclosedSQLBanner(content)
	return len(comments) > 0
}
