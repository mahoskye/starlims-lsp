package providers

// What a string literal stands in (feature.lexical_tokens, issue #420).

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// The places a string's value goes to. A client treats one it does not
// know as StringInOther.
const (
	StringInArgument   = "argument"
	StringInAssignment = "assignment"
	StringInReturn     = "return"
	StringInReceiver   = "receiver"
	StringInSubscript  = "subscript"
	StringInOther      = "other"
)

// StringContext says what a string literal stands in.
type StringContext struct {
	// In is where the value the string is part of goes: one of StringIn….
	In string
	// Call is the call it is an argument of, with In StringInArgument.
	Call *StringCall
	// Assignment is the assignment it is the value of, with In
	// StringInAssignment.
	Assignment *StringAssignment
	// Operator is the operator the string is an operand of, "" when it
	// stands alone, and Expression the whole expression it is then part of.
	Operator   string
	Expression *Range
	// Array reports that it is an item of an array literal, at any depth,
	// and the array is what goes to In.
	Array bool
}

// StringCall is a call, or the creation of an object of a built-in class,
// and the 1-based number of an argument, skipped ones counted.
type StringCall struct {
	Name     string
	Argument int
	Class    bool
}

// StringAssignment is the target of an assignment as written, and its
// operator: `:=`, a compound one, or `:DEFAULT` for that statement.
type StringAssignment struct {
	Target   string
	Operator string
}

// stringContexts returns what each string literal of tokens stands in, by
// token index. A string of a statement that does not parse to its end has
// no entry, nor has one in a statement that holds no expression
// (`:DECLARE`, `:PARAMETERS`, `:INCLUDE`).
func stringContexts(tokens []lexer.Token) map[int]StringContext {
	w := stringContextWalk{tokens: tokens, found: map[int]StringContext{}}
	for _, se := range parser.ExtractStatementExpressions(tokens) {
		if !se.Complete {
			continue
		}
		for i, e := range se.Exprs {
			at := StringContext{In: StringInOther}
			switch {
			case se.Kind == parser.StmtReturn:
				at.In = StringInReturn
			case se.Kind == parser.StmtAssign && i == 1:
				at = w.assignedTo(se.Exprs[0], se.Assign)
			case se.Kind == parser.StmtDefault && i == 1:
				at = w.assignedTo(se.Exprs[0], ":DEFAULT")
			}
			w.walk(e, at)
		}
	}
	return w.found
}

type stringContextWalk struct {
	tokens []lexer.Token
	found  map[int]StringContext
}

// walk records the strings of e, whose value goes to at.
func (w stringContextWalk) walk(e *parser.Expr, at StringContext) {
	whole := func() {
		if at.Expression == nil {
			at.Expression = &Range{Start: tokenToRange(w.tokens[e.Start]).Start, End: tokenEnd(w.tokens[e.End])}
		}
	}
	rest := e.Children
	switch e.Kind {
	case parser.ExprLiteral:
		if w.tokens[e.Start].Type == lexer.TokenString {
			if at.Operator == "" {
				at.Expression = nil // brackets around the string alone
			}
			w.found[e.Start] = at
		}
		return
	case parser.ExprGroup:
		whole()
	case parser.ExprUnary:
		whole()
		at.Operator = e.Op
	case parser.ExprBinary:
		if assignmentOperators[e.Op] {
			w.walk(e.Children[0], StringContext{In: StringInOther})
			w.walk(e.Children[1], w.assignedTo(e.Children[0], e.Op))
			return
		}
		whole()
		at.Operator = e.Op
	case parser.ExprArrayLiteral:
		at.Operator, at.Expression, at.Array = "", nil, true
	case parser.ExprCall:
		w.walk(e.Children[0], StringContext{In: StringInReceiver})
		w.arguments(StringCall{Name: w.written(e.Children[0])}, e.Children[1:])
		return
	case parser.ExprInstantiate:
		w.arguments(StringCall{Name: e.Name, Class: true}, e.Children)
		return
	case parser.ExprMember, parser.ExprIndex:
		w.walk(e.Children[0], StringContext{In: StringInReceiver})
		rest, at = e.Children[1:], StringContext{In: StringInSubscript}
	}
	for _, child := range rest {
		w.walk(child, at)
	}
}

func (w stringContextWalk) arguments(call StringCall, arguments []*parser.Expr) {
	for i, argument := range arguments {
		to := call
		to.Argument = i + 1
		w.walk(argument, StringContext{In: StringInArgument, Call: &to})
	}
}

func (w stringContextWalk) assignedTo(target *parser.Expr, operator string) StringContext {
	return StringContext{In: StringInAssignment, Assignment: &StringAssignment{Target: w.written(target), Operator: operator}}
}

// written returns e as the source has it, without white space and comments.
func (w stringContextWalk) written(e *parser.Expr) string {
	var b strings.Builder
	for _, t := range w.tokens[e.Start : e.End+1] {
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			b.WriteString(t.Text)
		}
	}
	return b.String()
}
