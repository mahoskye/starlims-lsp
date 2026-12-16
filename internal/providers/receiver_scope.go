package providers

import (
	"strconv"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// receiverKey names the variable a name stands for at a 1-based line. Two
// uses with the same key are the same variable.
type receiverKey func(name string, line int) string

// fileWideKey treats a name as one variable throughout the file.
func fileWideKey(name string, _ int) string { return strings.ToLower(name) }

// Receivers holds what is known about the objects a file's variables hold.
type Receivers struct {
	key    receiverKey
	types  map[string]string
	shapes map[string]UDObjectShape
}

// InferReceivers infers the built-in type (BuildTypedReceivers) and the
// UDObject shape (BuildUDObjectShapesWithProcedures) of every variable, each
// procedure's own variables apart from the like-named ones elsewhere.
func InferReceivers(tokens []lexer.Token, procedures []parser.ProcedureInfo, variables []parser.VariableInfo, endpointFile bool) *Receivers {
	key := scopedKey(tokens, procedures, variables)
	return &Receivers{
		key:    key,
		types:  buildTypedReceivers(tokens, endpointFile, key),
		shapes: buildShapes(tokens, procedures, key),
	}
}

// TypeAt returns the built-in class or returns object the variable name
// holds at a line, or "".
func (r *Receivers) TypeAt(name string, line int) string { return r.types[r.key(name, line)] }

// ShapeAt returns the UDObject shape of the variable name at a line.
func (r *Receivers) ShapeAt(name string, line int) (UDObjectShape, bool) {
	shape, ok := r.shapes[r.key(name, line)]
	return shape, ok
}

// scopedKey tells variables apart as VisibleVariables does: a name a
// procedure declares is its own, any other name declared at script level or
// :PUBLIC is file-wide. A name declared nowhere in reach belongs to the
// procedure that assigns it.
func scopedKey(tokens []lexer.Token, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) receiverKey {
	if len(procedures) == 0 {
		return fileWideKey
	}
	// The procedure at each line: an index into procedures, -1 for none.
	last := 0
	for _, p := range procedures {
		last = max(last, p.EndLine)
	}
	procAt := make([]int, last+1)
	for i := range procAt {
		procAt[i] = -1
	}
	for i := len(procedures) - 1; i >= 0; i-- {
		for l := max(procedures[i].StartLine, 0); l <= procedures[i].EndLine; l++ {
			procAt[l] = i
		}
	}
	at := func(line int) int {
		if line < 0 || line >= len(procAt) {
			return -1
		}
		return procAt[line]
	}

	ownKey := func(proc int, name string) string { return name + "\x00" + strconv.Itoa(proc) }
	own, fileWide := map[string]bool{}, map[string]bool{}
	for _, v := range variables {
		name, proc := strings.ToLower(v.Name), at(v.Line)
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
		proc, name := at(t.Line), strings.ToLower(t.Text)
		if proc < 0 || fileWide[name] || own[ownKey(proc, name)] || !atStatementStart(tokens, i) {
			continue
		}
		if op := nextSignificantTokenIndex(tokens, i+1); op >= 0 && tokens[op].Type == lexer.TokenOperator && tokens[op].Text == ":=" {
			own[ownKey(proc, name)] = true
		}
	}

	return func(name string, line int) string {
		lower := strings.ToLower(name)
		if proc := at(line); proc >= 0 {
			if k := ownKey(proc, lower); own[k] {
				return k
			}
		}
		return lower
	}
}
