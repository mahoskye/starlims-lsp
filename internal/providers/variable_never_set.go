package providers

// diag.variable_never_set (issue #419): a local that is read and that
// nothing gives a value.

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// variableTouch is one place the code names a variable outside a
// declaration.
type variableTouch struct {
	line, column int
	// set: the place gives the variable, or a part of it, a value.
	set bool
}

// nameSetters are the built-in functions that may give a value to a
// variable their call does not name as one: they run text as code, or take
// the name as text.
var nameSetters = map[string]bool{"setbyname": true, "execudf": true, "limstype": true, "lcase": true}

// blockRunners are the built-in functions that run a code block, and which
// argument it is. The body of a block written in the call is read like the
// code around it; one held in a variable may set any name.
var blockRunners = map[string]int{
	"eval": 0, "aeval": 1, "aevala": 1, "ascan": 1, "ascanexact": 1, "arraycalc": 2, "sortarray": 1,
}

// stringStatics are the members of .NET's String that ask nothing of the
// value they are called on. A variable declared and left empty, often named
// String, is how SSL reaches them: `String:Format("{0}", {nA})`.
var stringStatics = map[string]bool{
	"format": true, "empty": true, "isnullorempty": true, "isnullorwhitespace": true,
	"join": true, "concat": true, "compare": true,
}

// variableTouches is what checkVariablesNeverSet reads of a file.
type variableTouches struct {
	// names lists the places each variable is named, by its upper-case
	// name, in source order.
	names map[string][]variableTouch
	// unseen are the calls that may set a variable unseen.
	unseen []variableTouch
}

// read adds what tokens hold, hidden being the parameters of the code
// blocks around them.
func (v *variableTouches) read(tokens []lexer.Token, hidden map[string]bool, depth int) {
	inline := InlineBodyAt(tokens)
	declared := parser.DeclarationSpans(tokens)
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
		at := variableTouch{line: t.Line, column: t.Column}
		switch t.Type {
		case lexer.TokenString:
			for _, name := range sqlMarkerReads(t.Text) {
				if !hidden[name] {
					v.names[name] = append(v.names[name], at)
				}
			}
		case lexer.TokenCodeBlock:
			block := readCodeBlock(t)
			if block == nil || depth >= maxNestedCodeBlockDepth {
				v.unseen = append(v.unseen, at)
				continue
			}
			inside := make(map[string]bool, len(hidden)+len(block.Parameters))
			for name := range hidden {
				inside[name] = true
			}
			for _, p := range block.Parameters {
				inside[strings.ToUpper(p.Name)] = true
			}
			v.read(block.body(), inside, depth+1)
		case lexer.TokenIdentifier:
			if followsMemberColon(tokens, i) || IsDotGluedName(tokens, i) {
				continue
			}
			next := nextSignificantToken(tokens, i+1)
			if next >= 0 && tokens[next].Text == "(" {
				if setsUnseen(tokens, t.Text, next) {
					v.unseen = append(v.unseen, at)
				}
				continue
			}
			name := strings.ToUpper(t.Text)
			if hidden[name] {
				continue
			}
			prev := previousSignificantTokenIndex(tokens, i-1)
			defaulted := prev >= 0 && strings.EqualFold(tokens[prev].Text, ":DEFAULT")
			if declared[i] && !defaulted {
				continue
			}
			at.set = defaulted || givenValue(tokens, prev, next)
			if !at.set && next >= 0 && tokens[next].Text == ":" {
				if member := nextSignificantToken(tokens, next+1); member >= 0 && stringStatics[strings.ToLower(tokens[member].Text)] {
					continue
				}
			}
			v.names[name] = append(v.names[name], at)
		}
	}
}

// setsUnseen reports whether the call of function, whose parenthesis opens
// at open, may set a variable the code does not name there.
func setsUnseen(tokens []lexer.Token, function string, open int) bool {
	lower := strings.ToLower(function)
	if nameSetters[lower] {
		return true
	}
	block, ok := blockRunners[lower]
	if !ok {
		return false
	}
	arguments := callArguments(tokens, open)
	return block < len(arguments) && holdsName(arguments[block])
}

// givenValue reports whether the name between the tokens prev and next, or
// an element or a property of it, is assigned, counted up or down, or the
// variable of a :FOR.
func givenValue(tokens []lexer.Token, prev, next int) bool {
	if prev >= 0 {
		switch before := tokens[prev]; {
		case before.Text == "++", before.Text == "--", strings.EqualFold(before.Text, ":FOR"):
			return true
		}
	}
	for next >= 0 {
		switch text := tokens[next].Text; {
		case tokens[next].Type == lexer.TokenOperator:
			return text == "++" || text == "--" || assignmentOperators[text]
		case text == "[":
			end := matchingClose(tokens, next)
			if end < 0 {
				return false
			}
			next = nextSignificantToken(tokens, end+1)
		case text == ":":
			if next = nextSignificantToken(tokens, next+1); next >= 0 {
				next = nextSignificantToken(tokens, next+1)
			}
		default:
			return false
		}
	}
	return false
}

// checkVariablesNeverSet reports each variable a procedure declares with
// :DECLARE and reads, and that nothing can give a value
// (diag.variable_never_set). It is silent where a value may come from code
// it does not see: a file with an :INCLUDE, a procedure that runs text or a
// passed code block, and a name that other code of the file sets without
// declaring it, which sets the variable of the procedure that called it.
func checkVariablesNeverSet(tokens []lexer.Token, ast *parser.Node, p *parser.Parser) []Diagnostic {
	if len(ExtractIncludeTargets(tokens)) > 0 {
		return nil
	}
	spans := buildProcSpans(tokens, p.ExtractProcedures(ast))
	if len(spans) == 0 {
		return nil
	}
	touches := variableTouches{names: map[string][]variableTouch{}}
	touches.read(tokens, nil, 0)

	// The procedures that have a variable of the name themselves, and
	// those something in which may set any.
	variables := nonInlineVariables(tokens, p.ExtractVariables())
	own := map[string]map[*procSpan]bool{}
	for _, v := range variables {
		if span := findProcSpan(spans, v.Line, v.Column); span != nil && v.Scope != parser.ScopePublic {
			name := strings.ToUpper(v.Name)
			if own[name] == nil {
				own[name] = map[*procSpan]bool{}
			}
			own[name][span] = true
		}
	}
	unseen := map[*procSpan]bool{}
	for _, call := range touches.unseen {
		unseen[findProcSpan(spans, call.line, call.column)] = true
	}

	var diagnostics []Diagnostic
	reported := map[string]map[*procSpan]bool{}
	for _, v := range variables {
		if v.Scope != parser.ScopeLocal {
			continue
		}
		span, name := findProcSpan(spans, v.Line, v.Column), strings.ToUpper(v.Name)
		if span == nil || unseen[span] || reported[name][span] {
			continue
		}
		var read *variableTouch
		set := false
		for i, touch := range touches.names[name] {
			in := findProcSpan(spans, touch.line, touch.column)
			switch {
			case touch.set && (in == span || !own[name][in]):
				set = true
			case in == span && read == nil:
				read = &touches.names[name][i]
			}
		}
		if set || read == nil {
			continue
		}
		if reported[name] == nil {
			reported[name] = map[*procSpan]bool{}
		}
		reported[name][span] = true
		start := Position{Line: v.Line - 1, Character: v.Column - 1}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    Range{Start: start, End: Position{Line: start.Line, Character: start.Character + len([]rune(v.Name))}},
			Message:  fmt.Sprintf("Variable '%s' is read on line %d, and nothing in this procedure gives it a value", v.Name, read.line),
			Code:     CodeVariableNeverSet,
		})
	}
	return diagnostics
}
