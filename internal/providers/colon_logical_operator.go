package providers

import (
	"fmt"
	"slices"
	"strings"

	"starlims-lsp/internal/lexer"
)

// `a :AND. b`: the operator opened with a colon in the place of its first
// full stop (diag.bare_logical_operator, issue #406). The lexer reads the
// `:AND` as a member of what stands before it, or as a keyword where that
// can have none (`.T. :AND. b`), and the `.` as a token of no kind.

// colonLogicalOperatorAt reports whether tokens[i] opens a `:AND.` or
// `:OR.` with an operand before it, and returns the operator's word and
// the index of the token its last `.` is. The full stop has to stand by
// itself: `o:And.Name` reads a member And, and is dot_property_access's.
func colonLogicalOperatorAt(tokens []lexer.Token, i int) (word string, last int, ok bool) {
	switch {
	case tokens[i].Type == lexer.TokenKeyword:
		word, last = strings.TrimPrefix(tokens[i].Text, ":"), i+1
	case tokens[i].Type == lexer.TokenPunctuation && tokens[i].Text == ":" && i+1 < len(tokens) &&
		tokens[i+1].Type == lexer.TokenIdentifier && touching(tokens[i], tokens[i+1]):
		word, last = tokens[i+1].Text, i+2
	default:
		return "", 0, false
	}
	if !strings.EqualFold(word, "AND") && !strings.EqualFold(word, "OR") {
		return "", 0, false
	}
	if last >= len(tokens) || tokens[last].Type != lexer.TokenUnknown || tokens[last].Text != "." || !touching(tokens[last-1], tokens[last]) {
		return "", 0, false
	}
	prev := previousSignificantTokenIndex(tokens, i-1)
	if prev < 0 || !operandEnd(tokens[prev]) {
		return "", 0, false
	}
	return word, last, true
}

// touching reports whether b starts where a ends.
func touching(a, b lexer.Token) bool {
	return a.Offset+a.RuneLen() == b.Offset
}

// checkColonLogicalOperators reports each, on the whole operator.
func checkColonLogicalOperators(tokens []lexer.Token) []Diagnostic {
	var diagnostics []Diagnostic
	for i := range tokens {
		word, last, ok := colonLogicalOperatorAt(tokens, i)
		if !ok {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    Range{Start: tokenToRange(tokens[i]).Start, End: tokenToRange(tokens[last]).End},
			Message:  fmt.Sprintf("Use '.%s.' instead of ':%s.' for logical operations in SSL", strings.ToUpper(word), word),
			Code:     CodeBareLogicalOperator,
		})
	}
	return diagnostics
}

// colonLogicalOperatorFix writes the operator with its full stop, spaced
// from what it touches: `n.AND.` would read the dot as part of the name
// (diag.glued_logical_operator).
func colonLogicalOperatorFix(d Diagnostic, tokens []lexer.Token, tokIdx int) (CodeAction, bool) {
	word, _, ok := colonLogicalOperatorAt(tokens, tokIdx)
	if !ok {
		return CodeAction{}, false
	}
	replacement := "." + strings.ToUpper(word) + "."
	newText := replacement
	if tokens[tokIdx-1].Type != lexer.TokenWhitespace {
		newText = " " + newText
	}
	return quickFix(d, fmt.Sprintf("Replace ':%s.' with '%s'", word, replacement), []TextEdit{{Range: d.Range, NewText: newText}}), true
}

// dropInsideColonOperators drops what other rules say of the pieces of a
// `:AND.`: the full stop is no token of SSL, and the `:AND` no keyword and
// no member. bare_logical_operator names the whole.
func dropInsideColonOperators(diagnostics []Diagnostic) []Diagnostic {
	var operators []Range
	for _, d := range diagnostics {
		// `:OR.` is four characters; the longest bare word, NOT, is three.
		if d.Code == CodeBareLogicalOperator && d.Range.End.Character-d.Range.Start.Character > len("NOT") {
			operators = append(operators, d.Range)
		}
	}
	if len(operators) == 0 {
		return diagnostics
	}
	return slices.DeleteFunc(diagnostics, func(d Diagnostic) bool {
		return !slices.ContainsFunc(operators, func(o Range) bool { return d.Code == CodeBareLogicalOperator && o == d.Range }) &&
			slices.ContainsFunc(operators, func(o Range) bool {
				return comparePositions(o.Start, d.Range.Start) <= 0 && comparePositions(d.Range.End, o.End) <= 0
			})
	})
}
