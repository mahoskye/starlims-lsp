package providers

import (
	"strconv"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// receiverKey names the variable a name stands for at a 1-based line and
// column (column == 0 falls back to line-level procedure lookup). Two uses
// with the same key are the same variable.
type receiverKey func(name string, line, column int) string

// fileWideKey treats a name as one variable throughout the file.
func fileWideKey(name string, _, _ int) string { return strings.ToLower(name) }

// Receivers holds what is known about the objects a file's variables hold.
type Receivers struct {
	key      receiverKey
	types    map[string]string
	shapes   map[string]UDObjectShape
	assigned map[string]bool
}

// InferReceivers infers the built-in type (buildTypedReceivers) and the
// UDObject shape (buildShapes) of every variable, each
// procedure's own variables apart from the like-named ones elsewhere.
func InferReceivers(tokens []lexer.Token, procedures []parser.ProcedureInfo, variables []parser.VariableInfo, endpointFile bool) *Receivers {
	procedures = NonInlineProcedures(tokens, procedures)
	variables = nonInlineVariables(tokens, variables)
	tokens = nonInlineTokens(tokens)
	key := scopedKey(tokens, procedures, variables)
	return &Receivers{
		key:      key,
		types:    buildTypedReceivers(tokens, endpointFile, key),
		shapes:   buildShapes(tokens, procedures, key),
		assigned: buildAssignedReceivers(tokens, key),
	}
}

// TypeAt returns the built-in class or returns object the variable name
// holds at a line, or "".
func (r *Receivers) TypeAt(name string, line int) string {
	return r.TypeAtPosition(name, line, 0)
}

// TypeAtPosition is TypeAt with column precision for same-line procedures.
func (r *Receivers) TypeAtPosition(name string, line, column int) string {
	return r.types[r.key(name, line, column)]
}

// ShapeAt returns the UDObject shape of the variable name at a line.
func (r *Receivers) ShapeAt(name string, line int) (UDObjectShape, bool) {
	return r.ShapeAtPosition(name, line, 0)
}

// ShapeAtPosition is ShapeAt with column precision for same-line procedures.
func (r *Receivers) ShapeAtPosition(name string, line, column int) (UDObjectShape, bool) {
	shape, ok := r.shapes[r.key(name, line, column)]
	return shape, ok
}

// AssignedAtPosition reports whether the variable name has a direct `name :=`
// assignment in scope at the 1-based (line, column) position (as opposed to a
// property augmentation `name:prop :=`).
func (r *Receivers) AssignedAtPosition(name string, line, column int) bool {
	return r.assigned[r.key(name, line, column)]
}

// buildAssignedReceivers records every receiver key assigned directly via
// `name := ...` at statement start (ignoring member assignments `name:p :=`).
func buildAssignedReceivers(tokens []lexer.Token, key receiverKey) map[string]bool {
	assigned := make(map[string]bool)
	for i, t := range tokens {
		if t.Type != lexer.TokenIdentifier || !atStatementStart(tokens, i) {
			continue
		}
		if op := nextSignificantTokenIndex(tokens, i+1); op >= 0 && tokens[op].Type == lexer.TokenOperator && tokens[op].Text == ":=" {
			assigned[key(t.Text, t.Line, t.Column)] = true
		}
	}
	return assigned
}

// scopedKey tells variables apart as VisibleVariablesAtPosition does: a name a
// procedure declares is its own, any other name declared at script level or
// :PUBLIC is file-wide. A name declared nowhere in reach belongs to the
// procedure that assigns it. Uses token spans so procedures sharing one line
// stay isolated.
func scopedKey(tokens []lexer.Token, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) receiverKey {
	if len(procedures) == 0 {
		return fileWideKey
	}
	spans := buildProcSpans(tokens, procedures)
	// Fallback procedure index by line for callers that pass column == 0.
	last := 0
	for _, p := range procedures {
		last = max(last, p.EndLine)
	}
	for _, sp := range spans {
		last = max(last, sp.endLine)
	}
	procAt := make([]int, last+1)
	for i := range procAt {
		procAt[i] = -1
	}
	if len(spans) > 0 {
		for i := len(spans) - 1; i >= 0; i-- {
			for l := max(spans[i].startLine, 0); l <= spans[i].endLine && l < len(procAt); l++ {
				procAt[l] = i
			}
		}
	} else {
		for i := len(procedures) - 1; i >= 0; i-- {
			for l := max(procedures[i].StartLine, 0); l <= procedures[i].EndLine && l < len(procAt); l++ {
				procAt[l] = i
			}
		}
	}
	at := func(line, col int) int {
		if col > 0 && len(spans) > 0 {
			for i := range spans {
				if procSpanContains(spans[i], line, col) {
					return i
				}
			}
			return -1
		}
		if line < 0 || line >= len(procAt) {
			return -1
		}
		return procAt[line]
	}

	ownKey := func(proc int, name string) string { return name + "\x00" + strconv.Itoa(proc) }
	own, fileWide := map[string]bool{}, map[string]bool{}
	for _, v := range variables {
		name, proc := strings.ToLower(v.Name), at(v.Line, v.Column)
		if proc < 0 || v.Scope == parser.ScopePublic {
			fileWide[name] = true
		} else {
			own[ownKey(proc, name)] = true
		}
	}
	for i, t := range tokens {
		if t.Type != lexer.TokenIdentifier {
			continue
		}
		proc, name := at(t.Line, t.Column), strings.ToLower(t.Text)
		if proc < 0 || fileWide[name] || own[ownKey(proc, name)] || !atStatementStart(tokens, i) {
			continue
		}
		if op := nextSignificantTokenIndex(tokens, i+1); op >= 0 && tokens[op].Type == lexer.TokenOperator && tokens[op].Text == ":=" {
			own[ownKey(proc, name)] = true
		}
	}

	return func(name string, line, col int) string {
		lower := strings.ToLower(name)
		if proc := at(line, col); proc >= 0 {
			if k := ownKey(proc, lower); own[k] {
				return k
			}
		}
		return lower
	}
}
