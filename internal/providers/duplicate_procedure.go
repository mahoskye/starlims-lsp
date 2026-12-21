package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// checkDuplicateProcedures reports each :PROCEDURE whose name, in any
// case, an earlier :PROCEDURE of the file already took
// (diag.duplicate_procedure), or a script it includes has (included). The
// SSL runner refuses the file: "Duplicate procedure a".
func checkDuplicateProcedures(tokens []lexer.Token, included map[string]string) []Diagnostic {
	var diagnostics []Diagnostic
	first := map[string]int{}
	inline := InlineCodeLines(tokens)
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(t.Text, ":PROCEDURE") || inline(t.Line) {
			continue
		}
		j := nextSignificantToken(tokens, i+1)
		if j < 0 || tokens[j].Type != lexer.TokenIdentifier {
			continue
		}
		written := parser.WrittenName(tokens, j)
		name := strings.ToLower(written)
		if line, seen := first[name]; seen {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[j]),
				Message:  fmt.Sprintf("Procedure '%s' is already defined on line %d; names are compared without case, and the file does not compile", written, line),
				Code:     CodeDuplicateProcedure,
			})
			continue
		}
		if script, ok := included[name]; ok {
			diagnostics = append(diagnostics, Diagnostic{
				Severity: SeverityError,
				Range:    tokenToRange(tokens[j]),
				Message:  fmt.Sprintf("Procedure '%s' is also defined in %s, which this script brings in with :INCLUDE; names are compared without case, and the joined script does not compile", tokens[j].Text, script),
				Code:     CodeDuplicateProcedure,
			})
		}
		first[name] = tokens[j].Line
	}
	return diagnostics
}

// InlineCodeLines reports whether a 1-based line stands in a
// :BEGININLINECODE body: text the script reads (GetInlineCode), not code
// it compiles, so a :PROCEDURE there is no procedure (the SSL runner runs
// a file whose body repeats one of its procedures).
func InlineCodeLines(tokens []lexer.Token) func(line int) bool {
	var spans [][2]int
	start := -1
	for _, t := range tokens {
		switch {
		case t.Type != lexer.TokenKeyword:
		case start < 0 && strings.EqualFold(t.Text, ":BEGININLINECODE"):
			start = t.Line
		case start >= 0 && strings.EqualFold(t.Text, ":ENDINLINECODE"):
			spans = append(spans, [2]int{start, t.Line})
			start = -1
		}
	}
	if start >= 0 {
		spans = append(spans, [2]int{start, 1 << 30})
	}
	return func(line int) bool {
		for _, s := range spans {
			if s[0] < line && line < s[1] {
				return true
			}
		}
		return false
	}
}
