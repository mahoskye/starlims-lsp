package providers

import (
	"fmt"
	"slices"
	"strings"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// checkUnexpectedTokens reports the first token in each statement that the
// statement grammar could not accept (catalog: diag.unexpected_token,
// issue #240). The parser already computes the position; this check owns
// the wording and the one-finding-per-cause deferrals to the lexer- and
// operator-level rules that already name the same token.
// madeBy names what a head makes, for the finding on a comment that
// took its `;`.
var madeBy = map[string]string{"REGION": "region", "BEGININLINECODE": "inline code", "CLASS": "class", "INHERIT": "parent", "INCLUDE": "include"}

func checkUnexpectedTokens(tokens []lexer.Token, stmts []parser.StatementExprs) []Diagnostic {
	var diagnostics []Diagnostic
	reported := map[int]bool{}
	for i := range stmts {
		se := &stmts[i]
		idx := se.Unexpected
		if idx < 0 || idx >= len(tokens) {
			continue
		}
		if deferredToOtherRule(tokens, se, idx) {
			continue
		}
		tok := tokens[idx]

		expected := se.Expected
		if expected == "" {
			expected = expectedAt(tokens, se, idx)
		}
		msg := "Unexpected " + describeToken(tok)
		if se.Kind == parser.StmtFor {
			msg += " in ':FOR' header"
		}
		msg += " - expected " + expected
		if se.Kind == parser.StmtFor && expected == "':='" && len(se.Exprs) > 0 &&
			strings.EqualFold(se.Exprs[0].Name, "EACH") {
			msg += " (SSL has no ':FOR EACH' form)"
		}
		if terminatorAcceptable(expected) && lineLeading(tokens, idx) {
			msg += " (is the previous statement missing its ';'?)"
		}

		reported[idx] = true
		r := tokenToRange(tok)
		if tok.Type == lexer.TokenEOF {
			r.End.Character = r.Start.Character + 1
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    r,
			Message:  msg,
			Code:     CodeUnexpectedToken,
		})
	}
	diagnostics = append(diagnostics, declarationListKeywords(tokens, reported)...)
	diagnostics = append(diagnostics, bareKeywordTails(tokens, reported)...)
	diagnostics = append(diagnostics, assignmentTargets(tokens, stmts)...)
	return append(diagnostics, orphanColons(tokens, reported)...)
}

// assignmentTargets reports an assignment whose left side is no variable,
// member or element (in brackets or not): `1 := 2`, `Len(x) := 2`, and a
// condition `:IF a == 1 .AND. b := 2`, which is `(a == 1 .AND. b) := 2`.
// None compiles, even where it never runs (the SSL runner: "Assignment:
// invalid left-hand side").
func assignmentTargets(tokens []lexer.Token, stmts []parser.StatementExprs) (out []Diagnostic) {
	check := func(target *parser.Expr) {
		inner := target
		for inner.Kind == parser.ExprGroup && len(inner.Children) > 0 {
			inner = inner.Children[0]
		}
		switch inner.Kind {
		case parser.ExprIdentifier, parser.ExprMember, parser.ExprIndex, parser.ExprUnknown:
			return
		}
		if op := nextSignificantTokenIndex(tokens, target.End+1); op >= 0 {
			out = append(out, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[op]),
				Message:  fmt.Sprintf("Unexpected '%s' - what it assigns to is no variable, member or element, which the compiler takes no other", tokens[op].Text),
				Code:     CodeUnexpectedToken,
			})
		}
	}
	// A member of something in brackets is read only from a variable, a
	// call, a member or an element: of a literal, an operation or a code
	// block the compiler takes none, even where it never runs (the SSL
	// runner: "Expecting ME,BASE,IDENT,COLON,CALL" for `(NIL):Name`,
	// `(1 + 2):Name`; `(o):Name` and `(Len(s)):Name` run).
	member := func(group *parser.Expr) {
		inner := group
		for inner.Kind == parser.ExprGroup && len(inner.Children) > 0 {
			inner = inner.Children[0]
		}
		switch inner.Kind {
		case parser.ExprLiteral, parser.ExprArrayLiteral, parser.ExprCodeBlock, parser.ExprUnary, parser.ExprBinary, parser.ExprIncrement:
		default:
			return
		}
		if colon := nextSignificantTokenIndex(tokens, group.End+1); colon >= 0 {
			out = append(out, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[colon]),
				Message:  "Unexpected ':' - a member is read from a variable, a call, a member or an element: the compiler takes none of a literal or an operation, in brackets or not",
				Code:     CodeUnexpectedToken,
			})
		}
	}
	for _, se := range stmts {
		if !se.Complete {
			continue
		}
		if se.Kind == parser.StmtAssign && len(se.Exprs) > 0 {
			check(se.Exprs[0])
		}
		walkExprs([]parser.StatementExprs{se}, func(e *parser.Expr) {
			if e.Kind == parser.ExprBinary && assignmentOperators[e.Op] && len(e.Children) == 2 {
				check(e.Children[0])
			}
			if e.Kind == parser.ExprMember && len(e.Children) == 1 && e.Children[0].Kind == parser.ExprGroup {
				member(e.Children[0])
			}
		})
	}
	return out
}

// declarationKeywords take a bare name list: `:DECLARE a, b;`. The
// statement extractor carries no expressions for them, so the parser
// never judges their content.
var declarationKeywords = map[string]bool{"DECLARE": true, "PARAMETERS": true, "PUBLIC": true}

// declarationListEnd returns the index of the token that ends the name
// list of the declaration keyword at kw: its `;`, the next keyword, the
// end of input, or the token that stands where a `,` or `;` was expected.
// That last one is the list missing its `;` (`:DECLARE a, b` and then
// `a := 1;` on the next line): unexpected_token reports it, and what
// follows is the next statement, not more of the list. A rule that read
// on to the next `;` reported that statement as a second declaration
// (one finding per cause, diag.unexpected_token).
func declarationListEnd(tokens []lexer.Token, kw int) int {
	next := func(i int) int {
		for i++; i < len(tokens); i++ {
			if tokens[i].Type != lexer.TokenWhitespace && tokens[i].Type != lexer.TokenComment {
				return i
			}
		}
		return len(tokens)
	}
	// A statement keyword (`:DECLARE` after a missing `;`) ends it; `.T.`,
	// `.F.` and NIL are values (the SSL runner: RunDS runs
	// `:PARAMETERS bA := .T., nB := 2;`).
	ends := func(i int) bool {
		return i >= len(tokens) || tokens[i].Type == lexer.TokenEOF ||
			tokens[i].Type == lexer.TokenKeyword && strings.HasPrefix(tokens[i].Text, ":") ||
			(tokens[i].Type == lexer.TokenPunctuation && tokens[i].Text == ";")
	}
	item := next(kw)
	for {
		if ends(item) || tokens[item].Type != lexer.TokenIdentifier {
			return item
		}
		sep := next(item)
		if !ends(sep) && tokens[sep].Type == lexer.TokenOperator && tokens[sep].Text == ":=" {
			// A default (data source) or an initializer: its value runs
			// to the next comma outside brackets.
			depth := 0
			for sep = next(sep); !ends(sep); sep = next(sep) {
				if tokens[sep].Type != lexer.TokenPunctuation {
					continue
				}
				switch tokens[sep].Text {
				case "(", "[", "{":
					depth++
				case ")", "]", "}":
					depth--
				}
				if tokens[sep].Text == "," && depth <= 0 {
					break
				}
			}
		}
		if ends(sep) || tokens[sep].Text != "," {
			return sep
		}
		item = next(sep)
	}
}

// declarationListKeywords reports the first keyword inside a declaration
// list — `:PARAMETERS sIn :DEFAULT sIn, "";` — which can only mean the
// list is missing its `;` (issue #323). A :DEFAULT inside a :DECLARE list
// is default_on_declare_line's finding, named there with its fix.
func declarationListKeywords(tokens []lexer.Token, reported map[int]bool) []Diagnostic {
	var out []Diagnostic
	for i := 0; i < len(tokens); i++ {
		t := tokens[i]
		if t.Type != lexer.TokenKeyword {
			continue
		}
		head := strings.ToUpper(strings.TrimPrefix(t.Text, ":"))
		if !declarationKeywords[head] {
			continue
		}
		for j := i + 1; j < len(tokens); j++ {
			tok := tokens[j]
			if tok.Type == lexer.TokenEOF || (tok.Type == lexer.TokenPunctuation && tok.Text == ";") {
				break
			}
			if tok.Type != lexer.TokenKeyword || isValueKeyword(tok) {
				continue
			}
			kw := strings.ToUpper(strings.TrimPrefix(tok.Text, ":"))
			if !reported[j] && !(head == "DECLARE" && kw == "DEFAULT") {
				reported[j] = true
				msg := fmt.Sprintf("Unexpected %s - expected ',' or ';' (is the ':%s' list missing its ';'?)", describeToken(tok), head)
				out = append(out, Diagnostic{
					Severity: SeverityError,
					Range:    tokenToRange(tok),
					Message:  msg,
					Code:     CodeUnexpectedToken,
				})
			}
			// The keyword starts whatever follows; resume the outer scan
			// there so a :DECLARE after it is judged on its own.
			i = j - 1
			break
		}
	}
	return out
}

// bareKeywords are the keyword statements that are complete at the
// keyword: the grammar gives each as the keyword and its `;`
// (`EndIfStatement ::= ":" "ENDIF" ";"`). `:CATCH` is one too, and
// catch_clause_form reports what follows it.
var bareKeywords = map[string]bool{
	"ELSE": true, "ENDIF": true, "ENDWHILE": true, "EXITWHILE": true,
	"NEXT": true, "EXITFOR": true, "LOOP": true, "BEGINCASE": true,
	"OTHERWISE": true, "ENDCASE": true, "EXITCASE": true, "TRY": true,
	"FINALLY": true, "ENDTRY": true, "ENDPROC": true, "ERROR": true,
	"RESUME": true, "ENDREGION": true, "ENDINLINECODE": true,
}

// bareKeywordTails reports the first token that cannot stand where it does
// in a keyword statement the parser does not model. The statement extractor
// carries no expression for these statements, so the parser never judges
// what follows the keyword, and such code validated clean:
//
//   - a keyword that takes nothing, where only its `;` can follow
//     (`:ENDIF 1;`, `:ELSE nX := 1;`, an `:ENDIF` whose `;` is missing
//     before the next statement);
//   - a `:PROCEDURE` header, which is the keyword, one name and the `;`;
//   - a `:DECLARE`, `:PARAMETERS` or `:PUBLIC` list, which is names
//     separated by commas (`:DECLARE 1;`, `:DECLARE nA nB;`, `:PUBLIC;`);
//   - `:CLASS`, with an optional name; `:REGION`, with one name; and
//     `:INHERIT` and `:INCLUDE`, each with one name that may be dotted.
//     Here only a missing name and a second word are reported.
//
// A statement that ends at end of file is not reported, as for any other
// statement. What another rule already names stays with it:
// `:PROCEDURE Name(` (procedure_declaration_syntax), `:PARAMETERS;`
// (empty_parameters), a `:=` in a list (declare_initializer,
// inline_default_outside_datasource), a keyword in a list
// (declarationListKeywords above), and a quoted `:INCLUDE` target
// (include_quoted_target). A quoted `:INHERIT` parent is not reported at
// all.
func bareKeywordTails(tokens []lexer.Token, reported map[int]bool) []Diagnostic {
	var out []Diagnostic

	// One finding per statement, as for the statements the parser judges:
	// a statement is the tokens up to a ';', and one that already has an
	// unexpected token gets no second one here.
	statement := make([]int, len(tokens))
	for i, id := 0, 0; i < len(tokens); i++ {
		statement[i] = id
		if tokens[i].Type == lexer.TokenPunctuation && tokens[i].Text == ";" {
			id++
		}
	}
	judged := map[int]bool{}
	for idx := range reported {
		judged[statement[idx]] = true
	}

	report := func(idx int, expected, hint string) {
		tok := tokens[idx]
		// An unknown token is unknown_token's finding, and one finding
		// per cause is enough.
		if judged[statement[idx]] || tok.Type == lexer.TokenUnknown {
			return
		}
		judged[statement[idx]] = true
		reported[idx] = true
		msg := "Unexpected " + describeToken(tok) + " - expected " + expected
		if hint != "" && lineLeading(tokens, idx) {
			msg += " " + hint
		}
		out = append(out, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tok),
			Message:  msg,
			Code:     CodeUnexpectedToken,
		})
	}
	// flag reports tokens[idx], an unknown one too, with message.
	flag := func(idx int, message string) {
		if !judged[statement[idx]] {
			judged[statement[idx]], reported[idx] = true, true
			out = append(out, Diagnostic{Severity: SeverityError, Range: tokenToRange(tokens[idx]), Message: message, Code: CodeUnexpectedToken})
		}
	}
	// following returns the index of the first token after i that is
	// neither whitespace nor a comment, or -1 at end of file.
	following := func(i int) int {
		next := nextSignificantTokenIndex(tokens, i+1)
		if next < 0 || tokens[next].Type == lexer.TokenEOF {
			return -1
		}
		return next
	}

	isColonKeyword := func(idx int) bool {
		return tokens[idx].Type == lexer.TokenKeyword && strings.HasPrefix(tokens[idx].Text, ":")
	}
	// oneName judges a statement that is the keyword, one name and the
	// `;`. The name is the identifier and whatever is written against it
	// with no space: the lexer gives the rest of a dotted name
	// (`Category.Level2Base`) as several tokens, and production code has
	// names this check cannot vouch for (`:CLASS Name[];`), so only a
	// second word, set apart by whitespace, is reported. what names the
	// name for the message.
	oneName := func(i int, head, what string, optional bool) {
		next := following(i)
		if next < 0 || (optional && tokens[next].Text == ";") {
			return
		}
		if tokens[next].Type != lexer.TokenIdentifier {
			expected := fmt.Sprintf("%s after ':%s'", what, head)
			if optional {
				expected = fmt.Sprintf("%s or ';' after ':%s'", what, head)
			}
			report(next, expected, "")
			return
		}
		last := next
		for last+1 < len(tokens) {
			t := tokens[last+1]
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment ||
				t.Type == lexer.TokenEOF || t.Text == ";" {
				break
			}
			last++
		}
		// A region or inline code is named with letters, digits and `_`
		// alone, as a name token is: the compiler makes none for `:REGION
		// Sql.Main;` or `R-1`, and runs a region's text as code then, an
		// inline body not at all (the SSL runner).
		if bad := next + 1; (head == "REGION" || head == "BEGININLINECODE") && last > next {
			flag(bad, fmt.Sprintf("Unexpected '%s' - %s is letters, digits and '_' alone: the compiler takes no other, and makes no %s", tokens[bad].Text, what, madeBy[head]))
			return
		}
		after := following(last)
		// A comment before an inline-code head's `;` (`:BEGININLINECODE Q
		// /* c;;`), as before a region's, which the lexer reads as body:
		// the compiler takes nothing between the name and the `;`, and
		// GetInlineCode gives "" (the SSL runner).
		if head == "BEGININLINECODE" && after >= 0 && tokens[after].Text == ";" {
			if c := slices.IndexFunc(tokens[last+1:after], func(t lexer.Token) bool { return t.Type == lexer.TokenComment }); c >= 0 {
				report(last+1+c, fmt.Sprintf("';' after the name in ':%s' - a comment runs to its first ';', so this one takes the head's, and no %s is made", head, madeBy[head]), "")
				return
			}
		}
		if after < 0 || tokens[after].Text == ";" {
			return
		}
		// A name's dotted rest set apart by a space (`:CLASS A .B;`) is no
		// part of it (the SSL runner: "Unexpected character '.'"). The
		// token is unknown, which report leaves to unknown_token, a rule
		// that is not run in a head.
		if a := tokens[after]; a.Type == lexer.TokenUnknown && strings.HasPrefix(a.Text, ".") {
			if head == "REGION" || head == "BEGININLINECODE" {
				flag(after, fmt.Sprintf("Unexpected '%s' - ';' after the name in ':%s', which takes no dotted name", a.Text, head))
			} else {
				flag(after, fmt.Sprintf("Unexpected '%s' - a dotted name in ':%s' is written with no space before its dot", a.Text, head))
			}
			return
		}
		// A comment that took the head's `;` (`:REGION R1 /* c */ ;`) is
		// the finding, not the body after it: no region is made, and
		// GetRegion gives "" (the SSL runner).
		for j := last + 1; j < after; j++ {
			if tokens[j].Type == lexer.TokenComment && strings.HasSuffix(tokens[j].Text, ";") {
				report(j, fmt.Sprintf("';' after the name in ':%s' - a comment runs to its first ';', so this one takes the head's, and no %s is made", head, madeBy[head]), "")
				return
			}
		}
		report(after, fmt.Sprintf("';' after the name in ':%s'", head),
			fmt.Sprintf("(is the ':%s' line missing its ';'?)", head))
	}
	// nameList judges a declaration list: one or more names separated by
	// commas.
	nameList := func(i int, head string) {
		item := following(i)
		if item < 0 {
			return
		}
		if tokens[item].Text == ";" {
			if head != "PARAMETERS" { // empty_parameters reports that one
				report(item, fmt.Sprintf("a name after ':%s'", head), "")
			}
			return
		}
		after := fmt.Sprintf("':%s'", head)
		for {
			if tokens[item].Type != lexer.TokenIdentifier {
				if !isColonKeyword(item) { // a keyword is the list missing its ';'
					report(item, "a name after "+after, "")
				}
				return
			}
			sep := following(item)
			if sep < 0 || tokens[sep].Text == ";" || tokens[sep].Text == ":=" || isColonKeyword(sep) {
				return
			}
			if tokens[sep].Text != "," {
				report(sep, "',' or ';'", fmt.Sprintf("(is the ':%s' list missing its ';'?)", head))
				return
			}
			if item = following(sep); item < 0 {
				return
			}
			after = "','"
		}
	}

	// firstCase judges the statement after `:BEGINCASE;`: the compiler
	// takes only a :CASE, an :OTHERWISE or the :ENDCASE there (the SSL
	// runner: "Expected :, found x"), comments and regions aside, which it
	// strips first. An :EXITCASE there is exitcase_last_in_branch's.
	firstCase := func(semi int) {
		at := following(semi)
		for at >= 0 && strings.EqualFold(tokens[at].Text, ":REGION") {
			for at < len(tokens) && !strings.EqualFold(tokens[at].Text, ":ENDREGION") {
				at++
			}
			if at == len(tokens) {
				return
			}
			if at = following(at); at >= 0 && tokens[at].Text == ";" {
				at = following(at)
			}
		}
		if at < 0 {
			return
		}
		switch strings.ToUpper(tokens[at].Text) {
		case ":CASE", ":OTHERWISE", ":ENDCASE", ":EXITCASE":
			return
		}
		report(at, "':CASE', ':OTHERWISE' or ':ENDCASE' after ':BEGINCASE'", "")
	}

	for i, t := range tokens {
		if !isColonKeyword(i) {
			continue
		}
		head := strings.ToUpper(t.Text[1:])
		next := following(i)
		if next < 0 {
			continue
		}
		switch {
		case bareKeywords[head]:
			if tokens[next].Text != ";" {
				report(next, fmt.Sprintf("';' after ':%s'", head),
					fmt.Sprintf("(is ':%s' missing its ';'?)", head))
			} else if head == "BEGINCASE" {
				firstCase(next)
			}
		case head == "PROCEDURE":
			if tokens[next].Type != lexer.TokenIdentifier {
				report(next, "a procedure name after ':PROCEDURE'", "")
				continue
			}
			after := following(next)
			if after < 0 || tokens[after].Text == ";" || tokens[after].Text == "(" {
				continue
			}
			report(after, "';' after the procedure name",
				"(is the ':PROCEDURE' line missing its ';'?)")
		case declarationKeywords[head]:
			nameList(i, head)
		case head == "CLASS":
			oneName(i, head, "a class name", true)
		case head == "REGION":
			oneName(i, head, "a region name", false)
		case head == "BEGININLINECODE":
			// Its name is inline_code_naming's; a comment in it, which
			// takes its `;` (`:BEGININLINECODE I1 /* c */;`), is this rule's,
			// and so is what stands between the name and the `;`.
			comment := slices.IndexFunc(tokens[i+1:next], commentTakesSemicolon)
			switch {
			case comment >= 0: // before the name (`:BEGININLINECODE /* c */ Q;`)
				report(i+1+comment, "a name after ':BEGININLINECODE' - a comment runs to its first ';', so this one takes the head's, and no inline code is made", "")
			case tokens[next].Type == lexer.TokenIdentifier:
				oneName(i, head, "an inline-code name", false)
			case tokens[next].Type == lexer.TokenString:
				// A quoted name is any text but its quote, then the `;`.
				after, end := following(next), len(tokens)
				if after >= 0 {
					end = after
				}
				if comment := slices.IndexFunc(tokens[next+1:end], commentTakesSemicolon); comment >= 0 {
					report(next+1+comment, "';' after the name in ':BEGININLINECODE' - a comment runs to its first ';', so this one takes the head's, and no inline code is made", "")
				} else if after >= 0 && tokens[after].Text != ";" {
					flag(after, fmt.Sprintf("Unexpected '%s' - ';' after the name in ':BEGININLINECODE': the compiler takes nothing more, and makes no inline code", tokens[after].Text))
				}
			}
		case head == "INHERIT":
			// A quoted parent is left alone: what the compiler makes of it
			// is not documented (scenario classes/inherit_quoted_name).
			if tokens[next].Type != lexer.TokenString {
				oneName(i, head, "a class name", false)
			}
		case head == "INCLUDE":
			if tokens[next].Type != lexer.TokenString { // include_quoted_target's
				oneName(i, head, "a script name", false)
			}
		}
	}
	return out
}

// orphanColons reports a ':' that starts a statement with nothing to be the
// member-access receiver before it — `:;`, `: IF x;`, a trailing `:`. The
// parser forms no statement around it, so no other finding names it
// (issue #328).
func orphanColons(tokens []lexer.Token, reported map[int]bool) []Diagnostic {
	var out []Diagnostic
	var prev *lexer.Token
	for i := range tokens {
		t := tokens[i]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenEOF {
			continue
		}
		if t.Type == lexer.TokenPunctuation && t.Text == ":" && !reported[i] &&
			(prev == nil || prev.Text == ";") {
			msg := "Unexpected ':' - a colon starts a keyword (written with no space, ':IF') or follows the object in a member access"
			if next := nextSignificant(tokens, i); next != nil && next.Type == lexer.TokenIdentifier && next.Line == t.Line &&
				isKeywordName(next.Text) {
				msg += fmt.Sprintf(" (remove the space: ':%s')", strings.ToUpper(next.Text))
			}
			out = append(out, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(t),
				Message:  msg,
				Code:     CodeUnexpectedToken,
			})
		}
		// A comment between a receiver and its `:` is passed over, as the
		// lexer passes it (the SSL runner: `oReq⏎/* c;⏎:body` is a member).
		if t.Type != lexer.TokenComment {
			prev = &tokens[i]
		}
	}
	return out
}

// nextSignificant returns the first token after i that is neither
// whitespace nor a comment, or nil.
func nextSignificant(tokens []lexer.Token, i int) *lexer.Token {
	for j := i + 1; j < len(tokens); j++ {
		if tokens[j].Type == lexer.TokenEOF {
			return nil
		}
		if tokens[j].Type != lexer.TokenWhitespace && tokens[j].Type != lexer.TokenComment {
			return &tokens[j]
		}
	}
	return nil
}

// isKeywordName reports whether word, without its colon, is an SSL keyword.
func isKeywordName(word string) bool {
	return constants.IsKeyword(strings.ToUpper(word))
}

// describeToken renders a token for the message as `<class> '<text>'`,
// with the class dropped for punctuation (`';'`) and a plain phrase for
// end of input.
func describeToken(tok lexer.Token) string {
	text := tok.Text
	if r := []rune(text); len(r) > 40 {
		text = string(r[:40]) + "…"
	}
	switch tok.Type {
	case lexer.TokenIdentifier:
		return "identifier '" + text + "'"
	case lexer.TokenKeyword:
		return "keyword '" + text + "'"
	case lexer.TokenNumber:
		return "number '" + text + "'"
	case lexer.TokenString:
		return "string " + text
	case lexer.TokenOperator:
		return "operator '" + text + "'"
	case lexer.TokenCodeBlock:
		return "code block"
	case lexer.TokenEOF:
		return "end of file"
	default:
		return "'" + text + "'"
	}
}

// expectedAt words the expectation for an unexpected token the parser
// left unlabelled, from its surroundings inside the statement: inside an
// open delimiter the list wanted a separator or its closer; after an
// operator, a separator, or an opener an operand was due; after a finished
// operand only an operator or the terminator may follow.
func expectedAt(tokens []lexer.Token, se *parser.StatementExprs, idx int) string {
	prev := previousSignificantTokenIndex(tokens, idx-1)
	if prev < se.Start {
		return "a statement"
	}
	p := tokens[prev]
	switch {
	case p.Type == lexer.TokenOperator:
		return "an expression"
	case p.Type == lexer.TokenPunctuation && (p.Text == "," || closerFor[p.Text] != ""):
		return "an expression"
	}
	if opener := innermostOpener(tokens, se.Start, idx); opener != "" {
		return fmt.Sprintf("',' or '%s'", closerFor[opener])
	}
	if tokens[idx].Type == lexer.TokenOperator {
		// The token is an operator the grammar cannot place here — an
		// assignment inside a condition, say — so "an operator" would
		// read as a contradiction.
		return "a binary operator or ';'"
	}
	return "an operator or ';'"
}

var closerFor = map[string]string{"(": ")", "[": "]", "{": "}"}

// innermostOpener returns the delimiter still open at `idx` when scanning
// the statement from `start`, or "" when the position is at depth zero.
func innermostOpener(tokens []lexer.Token, start, idx int) string {
	var stack []string
	for j := start; j < idx && j < len(tokens); j++ {
		t := tokens[j]
		if t.Type != lexer.TokenPunctuation {
			continue
		}
		if closerFor[t.Text] != "" {
			stack = append(stack, t.Text)
		} else if len(stack) > 0 && closerFor[stack[len(stack)-1]] == t.Text {
			stack = stack[:len(stack)-1]
		}
	}
	if len(stack) == 0 {
		return ""
	}
	return stack[len(stack)-1]
}

// terminatorAcceptable reports whether a `;` would have satisfied the
// expectation — the case where a missing terminator on the previous line
// is the likely cause when the unexpected token leads its line.
func terminatorAcceptable(expected string) bool {
	return strings.HasSuffix(expected, "';'")
}

// lineLeading reports whether idx is the first significant token on its
// line: a line break sits between it and the previous significant token.
// Token line numbers alone would misread a multi-line string token ending
// just before idx as a line break.
func lineLeading(tokens []lexer.Token, idx int) bool {
	prev := previousSignificantTokenIndex(tokens, idx-1)
	if prev < 0 {
		return true
	}
	for j := prev + 1; j < idx; j++ {
		if tokens[j].Type == lexer.TokenWhitespace && strings.Contains(tokens[j].Text, "\n") {
			return true
		}
	}
	return false
}

// deferredToOtherRule reports whether another rule already names this
// token, so reporting it here would be a second finding for one cause.
// Each case mirrors the detection of the rule it defers to.
func deferredToOtherRule(tokens []lexer.Token, se *parser.StatementExprs, idx int) bool {
	tok := tokens[idx]

	// unknown_token (and its dot_property_access carve-out) report every
	// token the lexer could not classify.
	if tok.Type == lexer.TokenUnknown {
		return true
	}

	// bare_logical_operator, prefix form: in `:IF Not bA;` the parser reads
	// `Not` as an operand and stops on `bA`, but the cause is the bare
	// `Not` that rule already reports (issue #255).
	if prev := previousSignificantTokenIndex(tokens, idx-1); prev >= 0 &&
		tokens[prev].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[prev].Text, "NOT") &&
		bareLogicalOperatorPosition(tokens, prev) {
		return true
	}

	// unterminated_string: a string with no closer runs to end of file, so
	// whatever stands around it is a symptom; that rule names the opener
	// (issue #255).
	if tok.Type == lexer.TokenString && tok.Unterminated {
		return true
	}

	// unclosed_delimiter: an opener never closed swallows the rest of the
	// file into this statement, so whatever the parser stopped on is a
	// symptom of that.
	if unclosedOpenerIn(tokens, se.Start, se.End) {
		return true
	}

	if tok.Type == lexer.TokenOperator {
		// invalid_operator_sequence: C-style operators, and the glued
		// `!==` / `===` pairs whose second half is what the parser trips on.
		switch tok.Text {
		case "&&", "||", "&", "|":
			return true
		}
		if idx > 0 && tokens[idx-1].Type == lexer.TokenOperator &&
			tokens[idx-1].Offset+len(tokens[idx-1].Text) == tok.Offset {
			switch tokens[idx-1].Text + tok.Text {
			case "!==", "===":
				return true
			}
		}
	}

	// An unknown colon form is not deferred to unknown_keyword: that rule
	// stays a warning, because a gap in the keyword list must not fail
	// validation, while a token the statement grammar cannot place is a
	// parse failure whatever its spelling (issue #291). A statement that
	// is only an unknown keyword (`:FOOBAR;`) is not a parse failure here
	// and stays unknown_keyword's alone. endfor_invalid is already an
	// error and owns `:ENDFOR`.
	if tok.Type == lexer.TokenKeyword && strings.EqualFold(tok.Text, ":ENDFOR") {
		return true
	}

	if tok.Type == lexer.TokenPunctuation && closerFor[tok.Text] == "" {
		if _, isCloser := openerFor[tok.Text]; isCloser {
			// unmatched_delimiter / mismatched_delimiter own a closer with
			// no matching opener; a closer that does match but arrives
			// where an operand was due (`(1 + )`) is this rule's.
			opener := innermostOpener(tokens, se.Start, idx)
			return opener == "" || closerFor[opener] != tok.Text
		}
	}

	if tok.Type == lexer.TokenIdentifier {
		// bare_logical_operator: AND / OR / NOT written without periods, in
		// operator position.
		if bareLogicalOperatorPosition(tokens, idx) {
			return true
		}
		// procedure_declaration_syntax: a C-style `PROCEDURE Name(` with no
		// leading colon stops the parser at the name; that rule names the
		// declaration typo. Only the shape it reports — the name followed
		// by `(` — is its; a bare `PROCEDURE Name;` stays here.
		if prev := previousSignificantTokenIndex(tokens, idx-1); prev >= 0 &&
			tokens[prev].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[prev].Text, "PROCEDURE") {
			if next := nextSignificantTokenIndex(tokens, idx+1); next >= 0 &&
				tokens[next].Type == lexer.TokenPunctuation && tokens[next].Text == "(" {
				return true
			}
		}
		// scientific_notation: `7e2` lexes as number `7` glued to
		// identifier `e2`, and `.5e1` as `.5` glued to `e1`; the number is
		// what that rule reports. Only those shapes — a number with no
		// decimal point, or one starting with the point — are its. A
		// well-formed number glued to a stray `E` (`2.0E+nVar`) is nobody
		// else's and stays here.
		if idx > 0 && tokens[idx-1].Type == lexer.TokenNumber &&
			tokens[idx-1].Offset+len(tokens[idx-1].Text) == tok.Offset &&
			(tok.Text[0] == 'e' || tok.Text[0] == 'E') {
			num := tokens[idx-1].Text
			if !strings.Contains(num, ".") || strings.HasPrefix(num, ".") {
				return true
			}
		}
	}
	return false
}

var openerFor = map[string]string{")": "(", "]": "[", "}": "{"}

// unclosedOpenerIn reports whether an opener inside [start, end] is never
// closed within it.
func unclosedOpenerIn(tokens []lexer.Token, start, end int) bool {
	depth := 0
	for j := start; j <= end && j < len(tokens); j++ {
		t := tokens[j]
		if t.Type != lexer.TokenPunctuation {
			continue
		}
		if closerFor[t.Text] != "" {
			depth++
		} else if openerFor[t.Text] != "" && depth > 0 {
			depth--
		}
	}
	return depth > 0
}

// bareLogicalOperatorPosition mirrors checkBareLogicalOperators: the
// identifier is AND / OR / NOT, not a member name, and sits where an
// operator would.
func bareLogicalOperatorPosition(tokens []lexer.Token, i int) bool {
	upper := strings.ToUpper(tokens[i].Text)
	if upper != "AND" && upper != "OR" && upper != "NOT" {
		return false
	}
	prevIdx := previousSignificantTokenIndex(tokens, i-1)
	nextIdx := nextSignificantTokenIndex(tokens, i+1)
	var prev, next lexer.Token
	if prevIdx >= 0 {
		prev = tokens[prevIdx]
	}
	if nextIdx >= 0 {
		next = tokens[nextIdx]
	}
	if prev.Type == lexer.TokenPunctuation && prev.Text == ":" {
		return false
	}
	if upper == "NOT" {
		// A bare AND/OR before it is an operator too (`c AND NOT(c)`),
		// not an operand, as checkBareLogicalOperators has it.
		prevOperand := prevIdx >= 0 && operandEnd(prev) && !bareLogicalOperatorPosition(tokens, prevIdx)
		return nextIdx >= 0 && notOperandStart(tokens, next) && !prevOperand
	}
	return prevIdx >= 0 && operandEnd(prev) && nextIdx >= 0 && operandStart(next)
}

// notOperandStart reports whether next can start the operand of a bare
// prefix NOT. A `[` lexes as a subscript after a name, and SSL reads
// `NOT [b]` as one of a variable NOT ("Variable [NOT] is undefined!" in the
// SSL runner), and `NOT -a` as a subtraction from it: each is the operator
// misspelt unless the file declares NOT.
func notOperandStart(tokens []lexer.Token, next lexer.Token) bool {
	if operandStart(next) {
		return true
	}
	if next.Text != "[" && !(next.Type == lexer.TokenOperator && (next.Text == "-" || next.Text == "+")) {
		return false
	}
	for _, d := range parser.CollectDeclarations(tokens) {
		for _, v := range d.Names {
			if strings.EqualFold(v.Name, "NOT") {
				return false
			}
		}
	}
	return true
}
