package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/lexer"
)

// gluedLogicalOperator reports whether tokens[i] is `.AND.`, `.OR.` or
// `.NOT.` written straight after a letter, digit or underscore. SSL reads
// no operator there: the dot belongs to the name before it (`nA.AND.nB`
// is one undefined name) or to the number (`0.` then the name `AND.nB`).
// The lexer splits the text into name, operator, name, so every reading
// of the tokens takes it for an operator; this is where that is caught.
func gluedLogicalOperator(tokens []lexer.Token, i int) bool {
	if i <= 0 || i >= len(tokens) {
		return false
	}
	if tokens[i-1].Line != tokens[i].Line || tokens[i-1].Column+tokens[i-1].RuneLen() != tokens[i].Column {
		return false
	}
	switch strings.ToUpper(tokens[i].Text) {
	case ".AND.", ".OR.", ".NOT.":
	default:
		return false
	}
	return endsInWordChar(tokens[i-1])
}

// exponentSign reports whether tokens[i] is the sign of an exponent
// written into a number: `1e-6`, `9E+1`, `.5e-1`, `1.e-2`. The lexer reads
// such a literal as a number, `e`, the sign and a number, with nothing
// between them; SSL reads one literal (diag.scientific_notation), and a
// space around the sign makes failing code of it ("could not convert
// string to float: '1e'" in the SSL runner).
func exponentSign(tokens []lexer.Token, i int) bool {
	if i < 2 || i+1 >= len(tokens) || tokens[i].Type != lexer.TokenOperator || tokens[i].Text != "-" && tokens[i].Text != "+" {
		return false
	}
	e := strings.ToLower(tokens[i-1].Text)
	return tokens[i-2].Type == lexer.TokenNumber && (e == "e" || e == ".e") && tokens[i+1].Type == lexer.TokenNumber
}

// endsInWordChar reports whether a token's text ends in a letter, digit or
// underscore: a name, a number, or a word keyword such as NIL. A number
// that has its decimal point already takes no second one: the SSL runner
// reads `2.5.AND.b` as the operator.
func endsInWordChar(t lexer.Token) bool {
	switch t.Type {
	case lexer.TokenWhitespace, lexer.TokenComment, lexer.TokenString, lexer.TokenEOF:
		return false
	case lexer.TokenNumber:
		// `.5` is the exception: the SSL runner reads `.5.AND.` as the
		// number `.5.` and fails ("could not convert string to float").
		if strings.Contains(t.Text, ".") && !(strings.HasPrefix(t.Text, ".") && strings.Count(t.Text, ".") == 1) {
			return false
		}
	}
	if t.Text == "" {
		return false
	}
	return isIdentifierChar(t.Text[len(t.Text)-1])
}

// checkGluedLogicalOperators reports each `.AND.`, `.OR.` or `.NOT.` that
// touches the name or number before it (diag.glued_logical_operator).
func checkGluedLogicalOperators(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for i := range tokens {
		if dotAfterKeyword(tokens, i) && !gluedLogicalOperator(tokens, i) {
			kw := tokens[i-1].Text
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[i]),
				Message: fmt.Sprintf("SSL reads '%s%s' as one directive, which it does not know, so the line fails when it runs. Put a space after '%s'",
					kw, tokens[i].Text, kw),
				Code: CodeGluedLogicalOperator,
			})
			continue
		}
		if !gluedLogicalOperator(tokens, i) {
			continue
		}
		op, before := strings.ToUpper(tokens[i].Text), tokens[i-1].Text
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(tokens[i]),
			Message: fmt.Sprintf("SSL reads no '%s' here: its dot joins '%s' before it, so the line fails when it runs. Put a space before '%s'",
				op, before, op),
			Code: CodeGluedLogicalOperator,
		})
	}
	return diagnostics
}

// dotAfterKeyword reports whether tokens[i] starts with a dot written
// straight after a ':' keyword (`:RETURN.T.`, `:IF.F.`, `:TO.5`): SSL reads
// the dot and what follows it as part of the directive ("Unsupported
// directive :RETURN.T." in the SSL runner). A label's text is its own.
func dotAfterKeyword(tokens []lexer.Token, i int) bool {
	if i <= 0 || i >= len(tokens) || !strings.HasPrefix(tokens[i].Text, ".") {
		return false
	}
	kw := tokens[i-1]
	if kw.Line != tokens[i].Line || kw.Column+kw.RuneLen() != tokens[i].Column {
		return false
	}
	return kw.Type == lexer.TokenKeyword && strings.HasPrefix(kw.Text, ":") && !strings.EqualFold(kw.Text, ":LABEL") && !isLabelKeywordMashed(kw.Text)
}

// isDotGluedLogicalOp reports whether tokens[k] is a `.AND.`/`.OR.`/`.NOT.`
// TokenOperator immediately glued after a dot-ended TokenUnknown (`o.b..AND.c`,
// `o..AND.c`, `o...AND.c`, `Request.b..AND.Response`) or another glued logical
// operator (`o.AND..NOT.b`). Valid `.T..AND.c`, `2.5.AND.c`, and `.NOT..NOT.b`
// return false.
func isDotGluedLogicalOp(tokens []lexer.Token, k int) bool {
	if k <= 0 || k >= len(tokens) || tokens[k].Type != lexer.TokenOperator {
		return false
	}
	switch strings.ToUpper(tokens[k].Text) {
	case ".AND.", ".OR.", ".NOT.":
	default:
		return false
	}
	prev := tokens[k-1]
	if prev.Line != tokens[k].Line || prev.Column+prev.RuneLen() != tokens[k].Column {
		return false
	}
	if prev.Type == lexer.TokenUnknown && strings.HasSuffix(prev.Text, ".") {
		return true
	}
	if isGluedDotBooleanToken(tokens, k-1) || isDotGluedNumber(tokens, k-1) {
		return true
	}
	return gluedLogicalOperator(tokens, k-1) || isDotGluedLogicalOp(tokens, k-1)
}

// isDotGluedNumber reports whether tokens[k] is a TokenNumber glued without
// whitespace onto a dot-chain receiver (`o.2`, `o.2.5`, `o.b.2.5`, `o.v2.5`,
// `o.t.2.5`, `o.AND.2.5`, `GetObj().2.5`, `o.b.2.5.3`) rather than a
// standalone numeric literal (`2.5`, `0.5`).
func isDotGluedNumber(tokens []lexer.Token, k int) bool {
	if k <= 0 || k >= len(tokens) || tokens[k].Type != lexer.TokenNumber {
		return false
	}
	t, prev := tokens[k], tokens[k-1]
	if prev.Line != t.Line || prev.Column+prev.RuneLen() != t.Column {
		return false
	}
	if prev.Type == lexer.TokenUnknown && strings.HasPrefix(prev.Text, ".") {
		return true
	}
	if isGluedDotBooleanToken(tokens, k-1) || gluedLogicalOperator(tokens, k-1) || isDotGluedLogicalOp(tokens, k-1) || isDotGluedNumber(tokens, k-1) {
		return true
	}
	if k >= 3 && exponentSign(tokens, k-1) &&
		tokens[k-2].Line == tokens[k-1].Line && tokens[k-2].Column+tokens[k-2].RuneLen() == tokens[k-1].Column &&
		tokens[k-3].Line == tokens[k-2].Line && tokens[k-3].Column+tokens[k-3].RuneLen() == tokens[k-2].Column &&
		isDotGluedNumber(tokens, k-3) {
		return true
	}
	if !strings.HasPrefix(t.Text, ".") {
		return false
	}
	switch prev.Type {
	case lexer.TokenIdentifier, lexer.TokenString, lexer.TokenCodeBlock:
		return true
	case lexer.TokenKeyword:
		return strings.EqualFold(prev.Text, "NIL")
	case lexer.TokenPunctuation:
		return prev.Text == ")" || prev.Text == "]" || prev.Text == "}"
	}
	return false
}
