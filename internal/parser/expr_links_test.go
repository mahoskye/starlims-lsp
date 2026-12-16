package parser

import (
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// A chain nests the tree one level per link without nesting the source. Past
// maxExprLinks the parser gives up on the expression, so that no walk over
// the tree can exhaust the stack.
func TestExpressionChainsAreBounded(t *testing.T) {
	const n = maxExprLinks + 1000
	for name, src := range map[string]string{
		"members":    "x := a" + strings.Repeat(":b", n) + ";",
		"operators":  "x := a" + strings.Repeat("+a", n) + ";",
		"subscripts": "x := a" + strings.Repeat("[1]", n) + ";",
		"assignment": "x := a" + strings.Repeat(":=a", n) + ";",
	} {
		deepest := 0
		for _, stmt := range ExtractStatementExpressions(lexer.NewLexer(src).Tokenize()) {
			for _, e := range stmt.Exprs {
				deepest = max(deepest, exprDepth(e))
			}
		}
		if deepest > maxExprLinks+maxExprDepth {
			t.Errorf("%s: tree is %d levels deep, want at most %d", name, deepest, maxExprLinks+maxExprDepth)
		}
	}

	// Long but plausible chains still parse whole.
	src := "x := a" + strings.Repeat(" + a", 5000) + ";"
	stmts := ExtractStatementExpressions(lexer.NewLexer(src).Tokenize())
	if len(stmts) == 0 || !stmts[0].Complete {
		t.Error("a 5,000-operand expression did not parse")
	}
}

// exprDepth walks with its own stack: the test must not overflow either.
func exprDepth(root *Expr) int {
	type item struct {
		e     *Expr
		depth int
	}
	deepest := 0
	for stack := []item{{root, 1}}; len(stack) > 0; {
		it := stack[len(stack)-1]
		stack = stack[:len(stack)-1]
		if it.e == nil {
			continue
		}
		deepest = max(deepest, it.depth)
		for _, child := range it.e.Children {
			stack = append(stack, item{child, it.depth + 1})
		}
	}
	return deepest
}
