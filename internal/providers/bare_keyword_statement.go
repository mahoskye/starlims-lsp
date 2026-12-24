package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/lexer"
)

// bareStatementKeywords are the keywords that are a whole statement by
// themselves, without their colon. `NEXT`, `ENDIF` and the other closers
// are not here: without its colon a closer leaves its block open, which
// unclosed_block reports.
var bareStatementKeywords = map[string]bool{
	"EXITFOR": true, "EXITWHILE": true, "EXITCASE": true, "LOOP": true, "RETURN": true,
}

// bareKeywordStatements returns, by token index, the keyword each
// statement that is one bare name spells: `EXITFOR;` for `:EXITFOR;`. A
// name the file declares or assigns is a variable, and an inline-code body
// is text (often JavaScript, whose `return;` is one).
func bareKeywordStatements(tokens []lexer.Token) map[int]string {
	var found map[int]string
	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier {
			continue
		}
		word := strings.ToUpper(token.Text)
		if !bareStatementKeywords[word] {
			continue
		}
		if next := nextSignificantTokenIndex(tokens, i+1); next < 0 || !isStatementEnd(tokens[next]) {
			continue
		}
		if prev := previousSignificantTokenIndex(tokens, i-1); prev >= 0 && !isStatementEnd(tokens[prev]) {
			continue
		}
		if found == nil {
			found = map[int]string{}
		}
		found[i] = word
	}
	if found == nil {
		return nil
	}
	declared, assigned := namesBoundIn(tokens)
	inline := InlineBodyAt(tokens)
	for i, word := range found {
		name := strings.ToLower(word)
		if declared[name] || assigned[name] || inline(tokenToRange(tokens[i]).Start) {
			delete(found, i)
		}
	}
	return found
}

// isStatementEnd reports whether t is the `;` that ends a statement.
func isStatementEnd(t lexer.Token) bool {
	return t.Type == lexer.TokenPunctuation && t.Text == ";"
}

// checkBareKeywordStatements reports them (diag.bare_keyword_statement,
// issue #403): the statement reads a variable of that name, which fails
// when the line is reached.
func checkBareKeywordStatements(tokens []lexer.Token) []Diagnostic {
	found := bareKeywordStatements(tokens)
	if len(found) == 0 {
		return nil
	}
	var diagnostics []Diagnostic
	for i, token := range tokens {
		word, ok := found[i]
		if !ok {
			continue
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    tokenToRange(token),
			Message:  fmt.Sprintf("Use ':%s' instead of '%s' - without its colon this reads a variable of that name, and fails when the line runs", word, token.Text),
			Code:     CodeBareKeywordStatement,
		})
	}
	return diagnostics
}
