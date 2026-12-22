package providers

import (
	"fmt"
	"sort"
	"strings"
	"sync"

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
	inline := InlineBodyAt(tokens)
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(t.Text, ":PROCEDURE") || inline(tokenToRange(t).Start) {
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

type keptInlineBody struct {
	tokens []lexer.Token
	fn     func(Position) bool
}

var inlineBodyMemo struct {
	sync.Mutex
	kept []keptInlineBody
}

func neverInline(Position) bool { return false }

// InlineBodyAt reports whether a 0-based position stands in a
// :BEGININLINECODE body: after the `;` that ends its :BEGININLINECODE head
// and before its :ENDINLINECODE, including on the same line as the head or
// closer (`:BEGININLINECODE I1;:PROCEDURE P;:ENDPROC;:ENDINLINECODE;`).
func InlineBodyAt(tokens []lexer.Token) func(Position) bool {
	if len(tokens) == 0 {
		return neverInline
	}
	inlineBodyMemo.Lock()
	for k, kept := range inlineBodyMemo.kept {
		if len(kept.tokens) == len(tokens) && &kept.tokens[0] == &tokens[0] {
			inlineBodyMemo.kept[0], inlineBodyMemo.kept[k] = kept, inlineBodyMemo.kept[0]
			inlineBodyMemo.Unlock()
			return kept.fn
		}
	}
	inlineBodyMemo.Unlock()

	var spans [][2]Position
	from := Position{Line: -1}
	head, sawName := false, false
	for _, t := range tokens {
		switch {
		case t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":BEGININLINECODE") && from.Line < 0:
			head, sawName = true, false
		case head && t.Text == ";" && t.Type == lexer.TokenPunctuation:
			head, from = false, tokenEnd(t)
		case head && t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment:
			if !sawName && (t.Type == lexer.TokenIdentifier || t.Type == lexer.TokenString) {
				sawName = true
			} else {
				head = false
			}
		case !head && from.Line >= 0 && t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":ENDINLINECODE"):
			spans = append(spans, [2]Position{from, tokenToRange(t).Start})
			from = Position{Line: -1}
		}
	}
	if from.Line >= 0 {
		spans = append(spans, [2]Position{from, {Line: 1 << 30}})
	}
	var fn func(Position) bool
	switch {
	case len(spans) == 0:
		fn = neverInline
	case len(spans) <= 8:
		fn = func(p Position) bool {
			for _, s := range spans {
				if !positionBefore(p, s[0]) && positionBefore(p, s[1]) {
					return true
				}
			}
			return false
		}
	default:
		fn = func(p Position) bool {
			idx := sort.Search(len(spans), func(i int) bool { return positionBefore(p, spans[i][0]) })
			if idx == 0 {
				return false
			}
			s := spans[idx-1]
			return !positionBefore(p, s[0]) && positionBefore(p, s[1])
		}
	}
	inlineBodyMemo.Lock()
	inlineBodyMemo.kept = append([]keptInlineBody{{tokens, fn}}, inlineBodyMemo.kept[:min(len(inlineBodyMemo.kept), 7)]...)
	inlineBodyMemo.Unlock()
	return fn
}

func nonInlineTokens(tokens []lexer.Token) []lexer.Token {
	if len(tokens) == 0 {
		return tokens
	}
	inline := InlineBodyAt(tokens)
	var out []lexer.Token
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			if out == nil {
				out = make([]lexer.Token, 0, len(tokens))
				out = append(out, tokens[:i]...)
			}
			continue
		}
		if out != nil {
			out = append(out, t)
		}
	}
	if out == nil {
		return tokens
	}
	return out
}

// NonInlineProcedures returns the procedures whose declarations stand outside
// every :BEGININLINECODE body.
func NonInlineProcedures(tokens []lexer.Token, procedures []parser.ProcedureInfo) []parser.ProcedureInfo {
	if len(tokens) == 0 || len(procedures) == 0 {
		return procedures
	}
	inline := InlineBodyAt(tokens)
	out := make([]parser.ProcedureInfo, 0, len(procedures))
	for _, proc := range procedures {
		if inline(ProcedureNameRange(tokens, proc).Start) {
			continue
		}
		out = append(out, proc)
	}
	return out
}

// NonInlineVariables returns the variable declarations whose positions stand
// outside every :BEGININLINECODE body.
func NonInlineVariables(tokens []lexer.Token, variables []parser.VariableInfo) []parser.VariableInfo {
	if len(tokens) == 0 || len(variables) == 0 {
		return variables
	}
	inline := InlineBodyAt(tokens)
	out := make([]parser.VariableInfo, 0, len(variables))
	for _, v := range variables {
		if inline(Position{Line: v.Line - 1, Character: v.Column - 1}) {
			continue
		}
		out = append(out, v)
	}
	return out
}

func nonInlineVariables(tokens []lexer.Token, variables []parser.VariableInfo) []parser.VariableInfo {
	return NonInlineVariables(tokens, variables)
}
