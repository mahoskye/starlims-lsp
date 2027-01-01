// Package providers implements LSP feature providers.
// This file implements inlay hints for function parameter names.
package providers

import (
	"regexp"
	"strings"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// InlayHintKind defines the kind of inlay hint.
type InlayHintKind int

const (
	// InlayHintKindType is for type annotations.
	InlayHintKindType InlayHintKind = 1
	// InlayHintKindParameter is for parameter hints.
	InlayHintKindParameter InlayHintKind = 2
)

// InlayHintOptions configures inlay hint behavior.
type InlayHintOptions struct {
	// Enabled enables or disables inlay hints.
	Enabled bool
	// MinParameterCount is the minimum number of parameters a function must have
	// before hints are shown. Default is 2.
	MinParameterCount int
	// DispatcherParameters shows the names of DoProc's and ExecFunction's
	// own two parameters. Default is true.
	DispatcherParameters bool
}

// DefaultInlayHintOptions returns the default inlay hint options.
func DefaultInlayHintOptions() InlayHintOptions {
	return InlayHintOptions{
		Enabled:              true,
		MinParameterCount:    2,
		DispatcherParameters: true,
	}
}

// InlayHint represents an inlay hint to display.
type InlayHint struct {
	// Line is the 1-based line number.
	Line int
	// Character is the 1-based character position.
	Character int
	// Label is the hint text (parameter name).
	Label string
	// Kind is the hint kind.
	Kind InlayHintKind
}

// FunctionCall represents a detected function call with its arguments.
type FunctionCall struct {
	// Name is the function name.
	Name string
	// NameLine is the line of the function name (1-based).
	NameLine int
	// NameColumn is the column of the function name (1-based).
	NameColumn int
	// Arguments is the list of argument positions, one per parameter slot.
	Arguments []ArgumentPosition
	// OpenParenColumn is the column of the opening parenthesis.
	OpenParenColumn int
}

// ArgumentPosition represents the position of an argument.
type ArgumentPosition struct {
	// Line is the 1-based line number where the argument starts.
	Line int
	// Column is the 1-based column where the argument starts.
	Column int
	// TokenIndex is the index of the argument's first token in the token
	// stream the call was parsed from, -1 for a skipped argument.
	TokenIndex int
}

// skippedArgument holds the place of an argument left out between commas
// (`RunSQL(sSQL,, aValues)`), so those after it keep their position.
var skippedArgument = ArgumentPosition{TokenIndex: -1}

func (a ArgumentPosition) skipped() bool { return a.TokenIndex < 0 }

// doProcPattern matches DoProc or ExecFunction calls to extract the procedure name.
var inlayDoProcPattern = regexp.MustCompile(`(?i)^(DoProc|ExecFunction)$`)

// HintTargets is what the procedures a document calls are looked up in, for
// the names of their parameters.
type HintTargets struct {
	// Procedures are the document's own.
	Procedures []parser.ProcedureInfo
	// Elsewhere returns the parameters of the one procedure, or the one
	// script, that a dotted target names in the workspace, and nil when
	// there is no such one. Nil where there is no workspace.
	Elsewhere func(target string) []string
}

// GetInlayHints returns inlay hints for the specified range.
// The startLine and endLine are 1-based and inclusive.
func GetInlayHints(tokens []lexer.Token, targets HintTargets, startLine, endLine int, opts InlayHintOptions) []InlayHint {
	if !opts.Enabled || len(tokens) == 0 {
		return nil
	}

	inlineBody := InlineBodyAt(tokens)
	// Find all function calls in the range. Member calls are skipped: the
	// callee belongs to the receiver (a .NET passthrough, a class method),
	// not to the like-named built-in (D10, issue #255).
	hints := hintsForCalls(tokens, parser.IdentifierRoles(tokens), targets, startLine, endLine, inlineBody, opts)
	return append(hints, codeBlockHintsDepth(tokens, targets, startLine, endLine, inlineBody, opts, 0)...)
}

func hintsForCalls(tokens []lexer.Token, roles []parser.IdentifierRole, targets HintTargets, startLine, endLine int, inInline func(Position) bool, opts InlayHintOptions) []InlayHint {
	var hints []InlayHint
	for _, call := range findFunctionCallsFiltered(tokens, roles, startLine, endLine, inInline) {
		for _, h := range generateHintsForCall(tokens, call, targets, opts) {
			if h.Line >= startLine && h.Line <= endLine {
				hints = append(hints, h)
			}
		}
	}
	return hints
}

func codeBlockHintsDepth(tokens []lexer.Token, targets HintTargets, startLine, endLine int, inInline func(Position) bool, opts InlayHintOptions, depth int) []InlayHint {
	if depth >= maxNestedCodeBlockDepth {
		return nil
	}
	var hints []InlayHint
	for _, tok := range tokens {
		if tok.Type != lexer.TokenCodeBlock || (inInline != nil && inInline(tokenToRange(tok).Start)) || tok.Line > endLine || tok.Line+strings.Count(tok.Text, "\n") < startLine {
			continue
		}
		if block := readCodeBlock(tok); block != nil {
			hints = append(hints, hintsForCalls(block.body(), nil, targets, startLine, endLine, nil, opts)...)
			hints = append(hints, codeBlockHintsDepth(block.body(), targets, startLine, endLine, nil, opts, depth+1)...)
		}
	}
	return hints
}

// findFunctionCalls scans tokens to find function calls that may emit hints
// within the specified range.
func findFunctionCalls(tokens []lexer.Token, roles []parser.IdentifierRole, startLine, endLine int) []FunctionCall {
	return findFunctionCallsFiltered(tokens, roles, startLine, endLine, InlineBodyAt(tokens))
}

// findFunctionCallsFiltered scans tokens to find function calls that may emit
// hints within [startLine, endLine]. Calls starting before startLine are still
// parsed so multi-line calls with arguments inside the range receive hints;
// emitted hints are filtered to [startLine, endLine] by the caller.
func findFunctionCallsFiltered(tokens []lexer.Token, roles []parser.IdentifierRole, startLine, endLine int, inInline func(Position) bool) []FunctionCall {
	var calls []FunctionCall

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		// Calls starting past the requested range cannot place any argument
		// inside it, and :BEGININLINECODE bodies are stored text, not code.
		if token.Line > endLine {
			break
		}
		if inInline != nil && inInline(tokenToRange(token).Start) {
			continue
		}

		// Look for identifier followed by (
		if token.Type != lexer.TokenIdentifier {
			continue
		}

		// The member name of a `:` access or dot-glued tail is never a built-in call.
		if (i < len(roles) && roles[i] == parser.RoleMember) || followsMemberColon(tokens, i) || IsDotGluedName(tokens, i) {
			continue
		}

		// Find the next non-whitespace token
		nextIdx := i + 1
		for nextIdx < len(tokens) && tokens[nextIdx].Type == lexer.TokenWhitespace {
			nextIdx++
		}

		if nextIdx >= len(tokens) {
			continue
		}

		nextToken := tokens[nextIdx]
		if nextToken.Type != lexer.TokenPunctuation || nextToken.Text != "(" {
			continue
		}

		// Found a function call - extract arguments
		call := FunctionCall{
			Name:            token.Text,
			NameLine:        token.Line,
			NameColumn:      token.Column,
			OpenParenColumn: nextToken.Column,
		}

		// Parse arguments starting after the opening paren
		args := parseArguments(tokens, nextIdx+1)
		call.Arguments = args
		calls = append(calls, call)
	}

	return calls
}

// followsMemberColon reports whether the identifier at i directly follows a
// `:` member-access colon (the fallback when the expression tree leaves the
// position unclassified).
func followsMemberColon(tokens []lexer.Token, i int) bool {
	prev := i - 1
	for prev >= 0 && (tokens[prev].Type == lexer.TokenWhitespace || tokens[prev].Type == lexer.TokenComment) {
		prev--
	}
	return prev >= 0 && tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":"
}

// parseArguments extracts argument positions from tokens starting after the
// opening parenthesis. A skipped argument is listed too; an empty list is no
// argument at all.
func parseArguments(tokens []lexer.Token, startIdx int) []ArgumentPosition {
	var args []ArgumentPosition
	parenDepth := 1
	bracketDepth := 0
	braceDepth := 0
	argStart := -1

	for i := startIdx; i < len(tokens) && parenDepth > 0; i++ {
		token := tokens[i]

		// Skip whitespace and comments
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}

		// Track nesting
		if token.Type == lexer.TokenEOF {
			break
		}
		switch token.Type {
		case lexer.TokenPunctuation:
			switch token.Text {
			case ";":
				// Unclosed call terminated by statement separator while typing:
				// flush the in-progress argument and do not scan past `;`.
				if parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					if argStart >= 0 {
						argToken := tokens[argStart]
						args = append(args, ArgumentPosition{
							Line:       argToken.Line,
							Column:     argToken.Column,
							TokenIndex: argStart,
						})
					}
					return args
				}
			case "(":
				// If this is the start of a new argument (nested call), record position
				if argStart < 0 && parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					argStart = i
				}
				parenDepth++
			case ")":
				parenDepth--
				if parenDepth == 0 {
					// End of function call - record final argument if exists
					if argStart >= 0 {
						argToken := tokens[argStart]
						args = append(args, ArgumentPosition{
							Line:       argToken.Line,
							Column:     argToken.Column,
							TokenIndex: argStart,
						})
					} else if len(args) > 0 {
						args = append(args, skippedArgument)
					}
					return args
				}
			case "[":
				// If this is the start of a new argument, record position
				if argStart < 0 && parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					argStart = i
				}
				bracketDepth++
			case "]":
				bracketDepth--
			case "{":
				// If this is the start of a new argument (array literal), record position
				if argStart < 0 && parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					argStart = i
				}
				braceDepth++
			case "}":
				braceDepth--
			case ",":
				// Only count commas at the top level of this function call
				if parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					// Record the current argument
					if argStart >= 0 {
						argToken := tokens[argStart]
						args = append(args, ArgumentPosition{
							Line:       argToken.Line,
							Column:     argToken.Column,
							TokenIndex: argStart,
						})
					} else {
						args = append(args, skippedArgument)
					}
					argStart = -1
				}
			default:
				// Other punctuation (operators, etc.) could start an argument
				if argStart < 0 && parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
					argStart = i
				}
			}
		default:
			// Start of a new argument (identifier, number, string, etc.)
			if argStart < 0 && parenDepth == 1 && bracketDepth == 0 && braceDepth == 0 {
				argStart = i
			}
		}
	}

	if argStart >= 0 {
		argToken := tokens[argStart]
		args = append(args, ArgumentPosition{
			Line:       argToken.Line,
			Column:     argToken.Column,
			TokenIndex: argStart,
		})
	}
	return args
}

// generateHintsForCall creates hints for a single function call.
func generateHintsForCall(tokens []lexer.Token, call FunctionCall, targets HintTargets, opts InlayHintOptions) []InlayHint {
	var hints []InlayHint

	// Check if it's DoProc/ExecFunction
	if inlayDoProcPattern.MatchString(call.Name) {
		return generateDoProcHints(tokens, call, targets, opts)
	}

	// Check built-in function signatures
	sig, ok := constants.GetFunctionSignature(call.Name)
	if !ok {
		return nil
	}

	names := hintParameterNames(sig, len(call.Arguments))

	// Check minimum parameter threshold
	if len(names) < opts.MinParameterCount {
		return nil
	}

	// Generate hints for each argument
	for i, arg := range call.Arguments {
		if i >= len(names) {
			break
		}
		if arg.skipped() {
			continue
		}
		hints = append(hints, InlayHint{
			Line:      arg.Line,
			Character: arg.Column,
			Label:     names[i],
			Kind:      InlayHintKindParameter,
		})
	}

	return hints
}

// hintParameterNames returns the positional parameter names to hint for a
// call with argCount arguments. A function with alternative call forms
// (CreateUdObject) is hinted only when exactly one form can take that many
// arguments; otherwise the form is ambiguous and no hint is better than a
// wrong one.
func hintParameterNames(sig constants.FunctionSignature, argCount int) []string {
	if len(sig.Forms) == 0 {
		names := make([]string, 0, len(sig.Parameters))
		for _, p := range sig.Parameters {
			names = append(names, p.Name)
		}
		return names
	}
	var match []string
	matches := 0
	for _, f := range sig.Forms {
		if argCount <= len(f.Parameters) && argCount > 0 {
			match = f.Parameters
			matches++
		}
	}
	if matches != 1 {
		return nil
	}
	return match
}

// generateDoProcHints creates hints for DoProc/ExecFunction calls.
func generateDoProcHints(tokens []lexer.Token, call FunctionCall, targets HintTargets, opts InlayHintOptions) []InlayHint {
	var hints []InlayHint

	// The outer hints are the dispatcher's own published parameter names:
	// DoProc(sProcedureName, [aArguments]), ExecFunction(sName, [aParameters]).
	var doProcParams []string
	if sig, ok := constants.GetFunctionSignature(call.Name); ok {
		for _, p := range sig.Parameters {
			doProcParams = append(doProcParams, p.Name)
		}
	}

	// Add hints for DoProc's own parameters
	for i, arg := range call.Arguments {
		if i >= len(doProcParams) || !opts.DispatcherParameters {
			break
		}
		if arg.skipped() {
			continue
		}
		hints = append(hints, InlayHint{
			Line:      arg.Line,
			Character: arg.Column,
			Label:     doProcParams[i],
			Kind:      InlayHintKindParameter,
		})
	}

	// The elements of the second argument are the target's parameters.
	if len(call.Arguments) >= 2 {
		if target := extractProcedureNameFromFirstArg(tokens, call); target != "" {
			hints = append(hints, generateArrayParamHints(tokens, call, targetParameters(call.Name, target, targets), opts)...)
		}
	}

	return hints
}

// targetParameters returns the parameter names of what a DoProc or
// ExecFunction call names, nil when that is not known: for DoProc a
// procedure of the document, and for either a dotted target in the
// workspace. A one-part ExecFunction name is a script's.
func targetParameters(function, target string, targets HintTargets) []string {
	if strings.EqualFold(function, "DoProc") {
		for _, proc := range targets.Procedures {
			if strings.EqualFold(proc.Name, target) {
				return proc.Parameters
			}
		}
	}
	if targets.Elsewhere == nil || !strings.Contains(target, ".") {
		return nil
	}
	return targets.Elsewhere(target)
}

// extractProcedureNameFromFirstArg extracts the target procedure name from a
// DoProc/ExecFunction call whose first argument is one string literal alone,
// as every reader of call targets takes it (targetLiteral). Dynamic names
// (variables, concatenations) return "": hints are only offered when the
// target is statically known (issue #46).
func extractProcedureNameFromFirstArg(tokens []lexer.Token, call FunctionCall) string {
	idx := call.Arguments[0].TokenIndex
	if idx < 0 || idx >= len(tokens) {
		return ""
	}
	name, _ := targetLiteral(tokens, idx)
	return name
}

// generateArrayParamHints hints the elements of a DoProc/ExecFunction
// argument array with the resolved procedure's parameter names:
// DoProc("Calc", {100, 25.50}) shows nQty: and nPrice: inside the braces.
func generateArrayParamHints(tokens []lexer.Token, call FunctionCall, parameters []string, opts InlayHintOptions) []InlayHint {
	if len(parameters) < opts.MinParameterCount {
		return nil
	}

	start := call.Arguments[1].TokenIndex
	if start < 0 || start >= len(tokens) ||
		tokens[start].Type != lexer.TokenPunctuation || tokens[start].Text != "{" {
		return nil
	}

	var hints []InlayHint
	depth := 0 // nesting inside the current element
	elem := 0
	expectElement := true

	for i := start + 1; i < len(tokens); i++ {
		token := tokens[i]
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}

		if token.Type == lexer.TokenEOF {
			return hints
		}
		if depth == 0 && token.Type == lexer.TokenPunctuation {
			if token.Text == "}" || token.Text == ";" {
				return hints
			}
			if token.Text == "," {
				elem++
				expectElement = true
				continue
			}
		}

		if expectElement {
			expectElement = false
			if elem < len(parameters) {
				hints = append(hints, InlayHint{
					Line:      token.Line,
					Character: token.Column,
					Label:     parameters[elem],
					Kind:      InlayHintKindParameter,
				})
			}
		}

		if token.Type == lexer.TokenPunctuation {
			switch token.Text {
			case "{", "(", "[":
				depth++
			case "}", ")", "]":
				depth--
			}
		}
	}

	return hints
}
