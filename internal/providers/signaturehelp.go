package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
)

// SignatureHelp represents signature help information.
type SignatureHelp struct {
	Signatures      []SignatureInformation
	ActiveSignature int
	ActiveParameter int
}

// SignatureInformation represents a function signature.
type SignatureInformation struct {
	Label         string
	Documentation string
	Parameters    []ParameterInformation
}

// ParameterInformation represents a parameter in a signature.
type ParameterInformation struct {
	Label         string
	Documentation string
}

// functionSignatureHelp renders signature help for a built-in function from
// its reference-generated signature. A function with several call forms
// (CreateUdObject) gets one signature per form; the active one is the first
// form with a parameter at the active index.
func functionSignatureHelp(sig constants.FunctionSignature, activeParam int) *SignatureHelp {
	docInfo := buildFunctionDoc(sig)

	if len(docInfo.Forms) <= 1 {
		return &SignatureHelp{
			Signatures: []SignatureInformation{
				{
					Label:         docInfo.Label,
					Documentation: docInfo.Documentation,
					Parameters:    docInfo.Parameters,
				},
			},
			ActiveSignature: 0,
			ActiveParameter: activeParam,
		}
	}

	infos := make([]SignatureInformation, 0, len(docInfo.Forms))
	active := len(docInfo.Forms) - 1
	for i, f := range docInfo.Forms {
		label := f.Label
		if sig.ReturnType != "" {
			label += " → " + sig.ReturnType
		}
		infos = append(infos, SignatureInformation{
			Label:         label,
			Documentation: docInfo.Documentation,
			Parameters:    f.Parameters,
		})
		if active == len(docInfo.Forms)-1 && activeParam < len(f.Parameters) {
			active = i
		}
	}
	return &SignatureHelp{
		Signatures:      infos,
		ActiveSignature: active,
		ActiveParameter: activeParam,
	}
}

// buildConstructorSignatureHelp returns signature help describing all
// constructor forms of a built-in SSL class. Each constructor appears as a
// separate SignatureInformation; the active signature is the first one whose
// arity matches the active parameter index.
func buildConstructorSignatureHelp(className string, activeParam int) *SignatureHelp {
	det, ok := constants.GeneratedClassDetails[strings.ToLower(className)]
	if !ok || len(det.Constructors) == 0 {
		return nil
	}

	infos := make([]SignatureInformation, 0, len(det.Constructors))
	activeSig := 0
	bestMatchOk := false

	for i, c := range det.Constructors {
		params := make([]ParameterInformation, 0, len(c.Parameters))
		for _, p := range c.Parameters {
			params = append(params, ParameterInformation{
				Label:         p.Name,
				Documentation: p.Description,
			})
		}
		doc := c.Description
		if doc == "" {
			doc = fmt.Sprintf("`%s` constructor.", className)
		}
		infos = append(infos, SignatureInformation{
			Label:         c.Signature,
			Documentation: doc,
			Parameters:    params,
		})
		// Pick the first signature that has enough parameters for the active
		// param index. Falls back to the first signature if none match.
		if !bestMatchOk && activeParam < len(params) {
			activeSig = i
			bestMatchOk = true
		}
	}

	return &SignatureHelp{
		Signatures:      infos,
		ActiveSignature: activeSig,
		ActiveParameter: activeParam,
	}
}

// tokenEndLineCol returns the 1-based line and column just past token.
func tokenEndLineCol(token lexer.Token) (int, int) {
	if nl := strings.LastIndexByte(token.Text, '\n'); nl >= 0 {
		return token.Line + strings.Count(token.Text, "\n"), len([]rune(token.Text[nl+1:])) + 1
	}
	return token.Line, token.Column + token.RuneLen()
}

// GetSignatureHelpFromTokens returns signature help for built-in SSL
// functions. A procedure of the file is called through DoProc or
// ExecFunction, never directly, so it has none.
func GetSignatureHelpFromTokens(tokens []lexer.Token, line, column int) *SignatureHelp {
	if InlineBodyAt(tokens)(Position{Line: line - 1, Character: column - 1}) {
		return nil
	}

	// Find the call context from tokens: a function call `Foo(...)` or a
	// built-in class instantiation `Email{...}` (issue #40).
	call := callContextAt(tokens, line, column)
	if call.name == "" {
		return nil
	}

	if call.constructor {
		return buildConstructorSignatureHelp(call.name, call.activeParam)
	}

	// First, try to find in built-in functions
	if sig, ok := constants.GetFunctionSignature(call.name); ok {
		return functionSignatureHelp(sig, call.activeParam)
	}

	return nil
}

// callContext is the innermost call around a cursor.
type callContext struct {
	// name is the function called, or the built-in class made; "" when
	// there is no call, or it is one no signature is known for.
	name string
	// activeParam is the argument the cursor is in, counted by commas.
	activeParam int
	// constructor is set for a built-in class instantiation (`Email{...}`).
	constructor bool
	// enclosed is set when the cursor is inside a call's parentheses or a
	// class's braces, whether or not the callee has a signature.
	enclosed bool
}

// callContextAt finds the innermost call around a 1-based line and column.
//
// The lexer keeps a code block (`{|params| body}`) as one token, so a call
// inside one is invisible in tokens: in `AEval(aRows, {|x| SubStr(x, 1)})`
// the cursor in `SubStr` answered for `AEval`. The body of every block
// around the cursor is therefore read first, the innermost block first
// (codeBlocksAt, the reading the diagnostics and hover use), and the code
// outside only when the cursor is in no call there. A block's parameter
// list is not part of its body: its commas separate no arguments, and a
// cursor in it is in the code around the block.
func callContextAt(tokens []lexer.Token, line, column int) callContext {
	blocks := codeBlocksAt(tokens, line, column)
	for i := len(blocks) - 1; i >= 0; i-- {
		if call := findFunctionContextFromTokens(blocks[i].body(), line, column); call.enclosed {
			return call
		}
	}
	return findFunctionContextFromTokens(tokens, line, column)
}

// findFunctionContextFromTokens finds the enclosing call context using
// tokens: the callee name, the active (comma-counted) parameter index, and
// whether the context is a built-in class instantiation (`Email{...}`)
// rather than a function call.
func findFunctionContextFromTokens(tokens []lexer.Token, line, column int) callContext {
	// Find the token index at the current position. The token's extent is
	// counted in runes, like the column: a byte count overshoots a string
	// holding non-ASCII text, and the comma after it was then missed
	// (issue #379). A cursor before every token (in the parameter list of
	// a code block, when tokens are its body) has none: nothing here is
	// around it.
	currentIdx := len(tokens) - 1
	for i, token := range tokens {
		endLine, endCol := tokenEndLineCol(token)
		afterStart := line > token.Line || (line == token.Line && column >= token.Column)
		beforeOrAtEnd := line < endLine || (line == endLine && column <= endCol)
		if afterStart && beforeOrAtEnd {
			currentIdx = i
			break
		}
		if token.Line > line || (token.Line == line && token.Column > column) {
			currentIdx = i - 1
			break
		}
	}

	// Scan backwards to find the enclosing call context
	parenDepth := 0
	braceDepth := 0
	bracketDepth := 0
	commaCount := 0

	for i := currentIdx; i >= 0; i-- {
		token := tokens[i]
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}

		if token.Type == lexer.TokenPunctuation {
			switch token.Text {
			case ";":
				// The statement before the cursor's ended here: a call it
				// left open is no call around the cursor.
				return callContext{}
			case ")":
				parenDepth++
			case "]":
				bracketDepth++
			case "[":
				if bracketDepth == 0 {
					// The cursor is inside this subscript: the commas
					// counted so far separate its indexes, not the
					// arguments of the call around it.
					commaCount = 0
					continue
				}
				bracketDepth--
			case "(":
				if parenDepth == 0 && braceDepth == 0 && bracketDepth == 0 {
					// The opening parenthesis around the cursor: what
					// stands before it says what it opens.
					switch name, kind := calleeBefore(tokens, i); kind {
					case calleeFunction:
						return callContext{name: name, activeParam: commaCount, enclosed: true}
					case calleeMember:
						// A member call is the innermost call, and no
						// signature is known for it.
						return callContext{enclosed: true}
					}
					// Parentheses that group an expression are no call:
					// the search goes on in the code around them.
					commaCount = 0
					continue
				}
				parenDepth--
			case "}":
				braceDepth++
			case "{":
				if braceDepth == 0 && parenDepth == 0 && bracketDepth == 0 {
					// Unmatched '{': a built-in class instantiation if the
					// preceding significant token names a built-in class (not a
					// `:Member` after a receiver); otherwise an array literal —
					// the commas counted so far belong to the literal, not an
					// enclosing call.
					for j := i - 1; j >= 0; j-- {
						prev := tokens[j]
						if prev.Type == lexer.TokenWhitespace || prev.Type == lexer.TokenComment {
							continue
						}
						if prev.Type == lexer.TokenIdentifier && !followsMemberColon(tokens, j) && constants.IsSSLClass(prev.Text) {
							if !IsDotGluedName(tokens, j) {
								return callContext{name: prev.Text, activeParam: commaCount, constructor: true, enclosed: true}
							}
						}
						break
					}
					commaCount = 0
					continue
				}
				braceDepth--
			case ",":
				// A comma in a subscript (`aRows[nI, 1]`) separates
				// indexes, as one in a nested call separates its arguments.
				if parenDepth == 0 && braceDepth == 0 && bracketDepth == 0 {
					commaCount++
				}
			}
		}
	}

	return callContext{}
}

// What an opening parenthesis follows.
const (
	// calleeNone: nothing that can be called. The parentheses group an
	// expression (`(nA + nB) * 2`, `:IF (bDone)`).
	calleeNone = iota
	// calleeFunction: a name on its own, called as a function.
	calleeFunction
	// calleeMember: a name after a member colon (`sName:Replace(`).
	calleeMember
)

// calleeBefore says what the opening parenthesis at index open follows,
// and the function's name when it is one.
//
// A member call is not the built-in function of its name: `sName:Replace(`
// calls whatever the object in sName has under that name, and the server
// holds no parameter list for any member. The name was looked up among the
// functions all the same, and `Replace(sSource, ...)` was shown for it.
func calleeBefore(tokens []lexer.Token, open int) (string, int) {
	at := previousSignificantTokenIndex(tokens, open-1)
	if at < 0 {
		return "", calleeNone
	}
	switch callee := tokens[at]; callee.Type {
	case lexer.TokenIdentifier:
		if IsDotGluedName(tokens, at) {
			return "", calleeMember
		}
		if colon := previousSignificantTokenIndex(tokens, at-1); colon >= 0 &&
			tokens[colon].Type == lexer.TokenPunctuation && tokens[colon].Text == ":" {
			return "", calleeMember
		}
		return callee.Text, calleeFunction
	case lexer.TokenKeyword:
		// Directly after a string or a `}` the lexer reads the colon and
		// the member name as one token, shaped like a keyword
		// (`"abc":Replace(`, `Email{}:Send(`). So it does a word after a
		// colon that is no keyword of the language.
		if at > 0 {
			before := tokens[at-1]
			if before.Type == lexer.TokenString || (before.Type == lexer.TokenPunctuation && before.Text == "}") {
				return "", calleeMember
			}
		}
		if !constants.IsKeyword(strings.ToUpper(strings.TrimPrefix(callee.Text, ":"))) {
			return "", calleeMember
		}
	}
	return "", calleeNone
}
