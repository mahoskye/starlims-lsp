package providers

// Diagnostics driven by the expression AST's call-site index (issue #184).
// These two rules shipped on token scanning and Hungarian guesswork and
// recorded #184 as their upgrade path: with the tree they see the real
// callee, the real receiver, and real argument boundaries, so the guards
// they needed against un-analyzable source become genuine judgments.

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// exprRange converts an expression's token span to a source range. An
// out-of-range span (never produced by the parser, but cheap to survive)
// collapses to the nearest valid token.
func exprRange(tokens []lexer.Token, e *parser.Expr) (Range, bool) {
	if e == nil || len(tokens) == 0 {
		return Range{}, false
	}
	start, end := e.Start, e.End
	if start < 0 || start >= len(tokens) || end < start {
		return Range{}, false
	}
	if end >= len(tokens) {
		end = len(tokens) - 1
	}
	return Range{
		Start: tokenToRange(tokens[start]).Start,
		End:   tokenToRange(tokens[end]).End,
	}, true
}

// spanRange brackets a run of sibling expressions, first through last.
func spanRange(tokens []lexer.Token, exprs []*parser.Expr) (Range, bool) {
	if len(exprs) == 0 {
		return Range{}, false
	}
	first, ok := exprRange(tokens, exprs[0])
	if !ok {
		return Range{}, false
	}
	last, ok := exprRange(tokens, exprs[len(exprs)-1])
	if !ok {
		return first, true
	}
	first.End = last.End
	return first, true
}

// checkFormatArgNotArray flags `<string>:Format(...)` calls whose
// replacement values are not passed as a single array
// (diag.format_arg_not_array, issue #194): Format takes ONE array holding
// every replacement value, even for a single placeholder.
//
// Both sides are now typed rather than name-matched (#184): the receiver
// must infer to a string, and the second argument must infer to a
// definite non-array type. Anything the inference cannot pin down stays
// silent.
func checkFormatArgNotArray(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	for _, call := range calls {
		if !call.Qualified() || !strings.EqualFold(call.Name, "Format") {
			continue
		}
		// Hungarian names are read as type evidence here on purpose: for
		// `sFmt` the convention *is* the declared contract, and it is what
		// distinguishes a string variable from `String:Format` (the .NET
		// class, legitimately variadic) and from `oDoc:Format`.
		if inferExprTypeNamed(call.Receiver) != typeString {
			continue
		}
		args := call.EffectiveArgs()
		if len(args) < 2 {
			continue
		}
		rng, ok := exprRange(tokens, args[1])
		if !ok {
			continue
		}
		// More than two arguments is wrong regardless of their types —
		// Format takes exactly a template plus one array.
		if len(args) == 2 {
			switch inferExprTypeNamed(args[1]) {
			case typeArray, typeNIL, typeUnknown:
				continue
			}
		}
		subject := "Format"
		if name := receiverDisplayName(call.Receiver); name != "" {
			subject = name + ":Format"
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    rng,
			Message: fmt.Sprintf("%s takes ONE array holding every replacement value - wrap the values in braces: %s(template, {...})",
				subject, subject),
			Code: CodeFormatArgNotArray,
		})
	}

	return diagnostics
}

// checkDoProcArgsNotArrayLiteral flags a `DoProc(...)` call whose second
// argument is not the array the call needs
// (diag.doproc_args_not_array_literal, issue #372).
//
// A one-part string-literal name is bound when the script compiles, and
// that form takes its arguments only as `{...}`. An array held in a
// variable or built by an expression stops the script from compiling, in
// parentheses or not, and so does an empty slot where the array belongs
// (`DoProc("Name",)`, `DoProc("Name",, x)`). An array literal in
// parentheses compiles.
//
// A name that is not a literal is resolved at run time and takes any
// array, so only one shape fails for it: a comma with no array after it
// (`DoProc(sName,)`), which raises when the call runs.
//
// A dotted literal name is left alone: how it is bound depends on how the
// server compiles, and these shapes were not run for it (D17). Inside a
// class a one-part literal target is already doproc_in_class, and the
// other forms were not run there; a name in a variable is resolved at run
// time there too, and `DoProc(sName,)` raises as in a script.
func checkDoProcArgsNotArrayLiteral(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	classLine := 0
	for _, token := range tokens {
		if token.Type == lexer.TokenKeyword && strings.EqualFold(token.Text, ":CLASS") {
			classLine = token.Line
			break
		}
	}

	report := func(rng Range, message string) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    rng,
			Message:  message,
			Code:     CodeDoProcArgsNotArrayLiteral,
		})
	}

	for _, call := range calls {
		if call.Qualified() || !strings.EqualFold(call.Name, "DoProc") || len(call.Args) < 2 {
			continue
		}
		if call.Call == nil || call.Call.Start < 0 || call.Call.Start >= len(tokens) {
			continue
		}
		if IsDotGluedName(tokens, call.Call.Start) {
			continue
		}
		// Parentheses change nothing on the target either: the SSL runner
		// refuses `DoProc(("Helper"), a)` as it does `DoProc("Helper", a)`.
		target, args := stripGroups(call.Args[0]), call.Args[1]

		isString := target.Kind == parser.ExprLiteral && target.Start == target.End &&
			target.Start >= 0 && target.Start < len(tokens) && tokens[target.Start].Type == lexer.TokenString
		if !isString {
			// A name resolved at run time. Only `DoProc(x,)` is known to fail.
			named := target.Kind != parser.ExprLiteral && target.Kind != parser.ExprUnknown && target.Kind != parser.ExprSkipped
			if named && args.Kind == parser.ExprSkipped && len(call.Args) == 2 {
				if rng, ok := skippedSlotCommaRange(tokens, args); ok {
					report(rng, "DoProc(...,) has a comma and no argument array after it, which raises an error when the call runs: "+
						"drop the comma, or pass the array.")
				}
			}
			continue
		}
		name := tokens[target.Start]
		if strings.Contains(name.Text, ".") || classLine > 0 && tokens[call.Call.Start].Line >= classLine {
			continue
		}

		if args.Kind == parser.ExprSkipped {
			rng, ok := skippedSlotCommaRange(tokens, args)
			if !ok {
				continue
			}
			if len(call.Args) == 2 {
				report(rng, fmt.Sprintf("DoProc(%s,) has a comma and no argument array after it, which is a compile-time error with a literal procedure name: "+
					"write DoProc(%s) or DoProc(%s, {...}).", name.Text, name.Text, name.Text))
			} else {
				report(rng, fmt.Sprintf("DoProc(%s,, ...) has no argument array in its second position, which is a compile-time error with a literal procedure name: "+
					"write DoProc(%s) or DoProc(%s, {...}).", name.Text, name.Text, name.Text))
			}
			continue
		}

		// Parentheses change nothing: `({1, 2})` is still an array literal,
		// `(aArgs)` is still a variable.
		switch stripGroups(args).Kind {
		case parser.ExprArrayLiteral, parser.ExprUnknown, parser.ExprGroup:
			continue
		}
		rng, ok := exprRange(tokens, args)
		if !ok {
			continue
		}
		report(rng, fmt.Sprintf("DoProc with a literal procedure name takes its arguments as an array literal: write DoProc(%s, {...}). "+
			"An array held in a variable or built by an expression is a compile-time error here.", name.Text))
	}

	return diagnostics
}

// skippedSlotCommaRange returns the range of the comma that opens a
// skipped argument slot (`f(a,)`, `f(a,, c)`). The slot has no token of
// its own: its node sits on what follows it, the closing parenthesis or
// the next comma, so the opening comma is the significant token before
// that.
func skippedSlotCommaRange(tokens []lexer.Token, skipped *parser.Expr) (Range, bool) {
	if skipped == nil || skipped.Start <= 0 || skipped.Start > len(tokens) {
		return Range{}, false
	}
	for i := skipped.Start - 1; i >= 0; i-- {
		switch tokens[i].Type {
		case lexer.TokenWhitespace, lexer.TokenComment:
			continue
		}
		if tokens[i].Type == lexer.TokenPunctuation && tokens[i].Text == "," {
			return tokenToRange(tokens[i]), true
		}
		return Range{}, false
	}
	return Range{}, false
}

// receiverDisplayName names a receiver for a message when it has a name of
// its own — a bare variable or a member access. Composite receivers
// (calls, subscripts, literals) return "" and the message drops the
// prefix.
func receiverDisplayName(e *parser.Expr) string {
	if e == nil {
		return ""
	}
	switch e.Kind {
	case parser.ExprIdentifier, parser.ExprMember:
		return e.Name
	}
	return ""
}

// builtinMaxArity maps lowercase builtin names to the maximum argument
// count their published signature accepts: the parameter rows, or the
// longest call form. Functions that are variadic, or whose signature is
// cut short, are NOT in the map — unknown arity must never flag.
var builtinMaxArity = buildBuiltinMaxArity()

func buildBuiltinMaxArity() map[string]int {
	arity := make(map[string]int, len(constants.SSLFunctionSignatures))
	for lower, sig := range constants.SSLFunctionSignatures {
		if sig.Variadic || sig.ArityUnknown {
			continue
		}
		// A function with alternative call forms accepts at most its
		// longest form, not the union of every form's parameters.
		n := len(sig.Parameters)
		if len(sig.Forms) > 0 {
			n = 0
			for _, f := range sig.Forms {
				n = max(n, len(f.Parameters))
			}
		}
		arity[lower] = n
	}
	return arity
}

// exactArity are the builtins whose argument count the compiler checks.
var exactArity = map[string]int{"iif": 3}

// checkBuiltinExcessArguments flags builtin calls that pass more arguments
// than the builtin's published signature accepts
// (diag.builtin_excess_arguments, issue #200): the SSL compiler silently
// drops surplus arguments at compile time — they are never evaluated and
// produce no warning (runtime-confirmed, issue #210) — so
// `Left(sText, 10, nExtra)` compiles cleanly and behaves as
// `Left(sText, 10)`. The range spans the surplus arguments.
func checkBuiltinExcessArguments(tokens []lexer.Token, calls []parser.CallSite) []Diagnostic {
	var diagnostics []Diagnostic

	for _, call := range calls {
		// A qualified call is the receiver's method, not the builtin
		// (`oDoc:Left(...)` is the object's Left).
		if call.Qualified() {
			continue
		}
		if call.Call != nil && IsDotGluedName(tokens, call.Call.Start) {
			continue
		}
		lower := strings.ToLower(call.Name)
		maxArgs, known := builtinMaxArity[lower]
		if !known {
			continue
		}
		args := call.EffectiveArgs()
		if want := exactArity[lower]; want > 0 {
			// The compiler counts IIf's arguments, skipped slots too, and
			// refuses any other count ("Invalid number of arguments for
			// function IIF." in the SSL runner): nothing is dropped.
			if all := call.Args; len(all) > want {
				args = all
				if anchor, ok := exprRange(tokens, call.Call.Children[0]); ok {
					diagnostics = append(diagnostics, Diagnostic{
						Severity: SeverityError,
						Range:    anchor,
						Message: fmt.Sprintf("'%s' takes exactly %d arguments and is given %d - the compiler refuses the call",
							constants.SSLFunctionSignatures[lower].Name, want, len(args)),
						Code: CodeBuiltinExcessArguments,
					})
				}
			}
			continue
		}
		// Trailing skipped slots pass nothing: `DoProc("P", {1},,)` is
		// exactly `DoProc("P", {1})` and trailing_skip_commas reports it,
		// so only real surplus arguments count (issue #328).
		for len(args) > 0 && args[len(args)-1].Kind == parser.ExprSkipped {
			args = args[:len(args)-1]
		}
		if len(args) <= maxArgs {
			continue
		}
		surplus := args[maxArgs:]
		// Anchor on the surplus arguments; when the first surplus slot is
		// a skipped argument there is no expression to point at, so the
		// call name carries the range instead.
		anchor, ok := spanRange(tokens, surplus)
		if !ok || surplus[0].Kind == parser.ExprSkipped {
			anchor, ok = exprRange(tokens, call.Call.Children[0])
			if !ok {
				continue
			}
		}
		plural := "s"
		if len(surplus) == 1 {
			plural = ""
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    anchor,
			Message: fmt.Sprintf("'%s' accepts at most %d argument(s) - the compiler silently drops the surplus %d argument%s (never evaluated)",
				constants.SSLFunctionSignatures[lower].Name, maxArgs, len(surplus), plural),
			Code: CodeBuiltinExcessArguments,
		})
	}

	return diagnostics
}
