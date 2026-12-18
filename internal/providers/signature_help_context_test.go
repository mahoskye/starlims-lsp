package providers

import (
	"fmt"
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// signatureAt asks for signature help where `§` stands in marked, and
// answers "Name/activeParameter", or "" for no signature. The name is the
// active signature's label up to its `(` or `{`.
func signatureAt(t *testing.T, marked string) string {
	t.Helper()
	at := strings.Index(marked, "§")
	if at < 0 {
		t.Fatalf("no cursor mark in %q", marked)
	}
	before := marked[:at]
	line := strings.Count(before, "\n") + 1
	column := len([]rune(before[strings.LastIndex(before, "\n")+1:])) + 1
	text := strings.Replace(marked, "§", "", 1)
	help := GetSignatureHelpFromTokens(lexer.NewLexer(text).Tokenize(), line, column)
	if help == nil {
		return ""
	}
	label := help.Signatures[help.ActiveSignature].Label
	return fmt.Sprintf("%s/%d", label[:strings.IndexAny(label, "({")], help.ActiveParameter)
}

// The lexer keeps `{|params| body}` as one token, so signature help saw
// nothing inside it: in a block passed to a call it answered for that
// call, and in a block assigned to a variable it answered nothing.
// [spec feature.signature_help/A13]
func TestGetSignatureHelp_InsideACodeBlock(t *testing.T) {
	for _, tc := range []struct{ marked, want string }{
		// A call in the body is the innermost call.
		{"AEval(aRows, {|x| SubStr(x[1, 2], §3)});", "SubStr/1"},
		{"AEval(aRows, {|x| SubStr(§x[1, 2], 3)});", "SubStr/0"},
		{"AEval(aRows, {|x| SubStr(x, 1§)});", "SubStr/1"},
		{"fn := {|x| SubStr(x, §1)};", "SubStr/1"},
		{"AEval(aRows, {|x| \"a, b\" + SubStr(\"c,d\", §1)});", "SubStr/1"},
		// The commas of the block's own parameter list separate no
		// arguments, of the call in the body or of the call around it.
		{"fn := {|x, y| SubStr(x, §1)};", "SubStr/1"},
		{"AEval(aRows, {|x, y, z| SubStr(§x, 1)});", "SubStr/0"},
		{"AEval(aRows, {|x, §y| SubStr(x, 1)});", "AEval/1"},
		{"fn := {|x, §y| SubStr(x, 1)};", ""},
		// In the body and in no call there: the call around the block.
		{"AEval(aRows, {|x, y| x §+ y});", "AEval/1"},
		{"AEval(aRows, {|x| {x, §1}});", "AEval/1"},
		{"fn := {|x, y| x §+ y};", ""},
		// After the call in the body closes, and after the block does.
		{"AEval(aRows, {|x| SubStr(x, 1)§});", "AEval/1"},
		{"AEval(aRows, {|x| SubStr(x, 1)}§);", "AEval/1"},
		{"AEval(aRows, §{|x| SubStr(x, 1)});", "AEval/1"},
		// A block inside a block.
		{"AEval(aRows, {|x| AScan(x, {|y| Left(y, §2)})});", "Left/1"},
		{"AEval(aRows, {|x| AScan(x, {|y| y §= 1})});", "AScan/1"},
		{"AEval(aRows, {|x| AScan(x, {|y, §z| y = 1})});", "AScan/1"},
		{"AEval(aRows, {|x| AScan(§x, {|y| y = 1})});", "AScan/0"},
		// A block over several lines.
		{"AEval(aRows, {|x|\n\tSubStr(x,\n\t\t§1)\n});", "SubStr/1"},
		{"AEval(aRows, {|x|\n\tx §+ 1\n});", "AEval/1"},
		{"AEval(aRows, {|x|\r\n\tSubStr(x,\r\n\t\t§1)\r\n});", "SubStr/1"},
		// A character outside the Basic Multilingual Plane before the call.
		{"AEval(aRows, {|x| \"😀, \" + SubStr(x, §1)});", "SubStr/1"},
		// A block being typed, which holds the rest of the file.
		{"AEval(aRows, {|x| SubStr(x, §", "SubStr/1"},
		{"AEval(aRows, {|x| SubStr(x, §\nsText := Left(sText, 1);\n", "SubStr/1"},
		// A built-in class made in the body.
		{"fn := {|x| Email{§}};", "Email/0"},
		// A call nothing is known of is still the innermost call.
		{"AEval(aRows, {|x| Unknown(x, §1)});", ""},
		{"AEval(aRows, {|x| x:Left(§1)});", ""},
	} {
		if got := signatureAt(t, tc.marked); got != tc.want {
			t.Errorf("%q: got %q, want %q", tc.marked, got, tc.want)
		}
	}
}

// `sName:Replace("a", ` answered with the built-in function Replace: the
// name after a member colon was looked up among the functions.
// [spec feature.signature_help/A14]
func TestGetSignatureHelp_MemberCallIsNotTheFunctionOfItsName(t *testing.T) {
	for _, tc := range []struct{ marked, want string }{
		{"sName:Replace(\"a\", §", ""},
		{"sName:Replace(§", ""},
		{"Me:Left(§", ""},
		{"oX: Left(§", ""},
		{"oX\n\t:Left(sText, §", ""},
		{"aRows[1]:Left(§", ""},
		{"Trim(sText):Left(§", ""},
		{"x := \"abc\":Left(§", ""},
		{"x := Email{}:Left(§", ""},
		// The member call is the innermost call: the call around it is
		// not shown in its place.
		{"x := Left(sName:Replace(\"a\", §), 2);", ""},
		{"x := Left(\"abc\":Replace(\"a\", §), 2);", ""},
		// A member name on a continuation line after a string.
		{"x := Left(\"abc\"\n\t:Replace(\"a\", §), 2);", ""},
		// Once it closes, the call around it is.
		{"x := Left(sName:Replace(\"a\", \"b\")§, 2);", "Left/0"},
		{"x := Left(sName:Replace(\"a\", \"b\"), §2);", "Left/1"},
		// A member that is not called, and the function itself.
		{"x := Left(oX:Name, §", "Left/1"},
		{"x := Replace(sName, §", "Replace/1"},
	} {
		if got := signatureAt(t, tc.marked); got != tc.want {
			t.Errorf("%q: got %q, want %q", tc.marked, got, tc.want)
		}
	}
}

// Parentheses that group an expression are no call: the call around them
// is the innermost one. `SubStr((nA + nB), 2)` answered nothing inside
// the inner parentheses.
// [spec feature.signature_help/A15]
func TestGetSignatureHelp_GroupingParenthesesAreNoCall(t *testing.T) {
	for _, tc := range []struct{ marked, want string }{
		{"x := SubStr((nA + §nB), 2);", "SubStr/0"},
		{"x := SubStr(sText, (nA + §nB) * 2, 1);", "SubStr/1"},
		{"x := SubStr(sText, ((nA + §nB)), 1);", "SubStr/1"},
		{"AEval(aRows, {|x| (SubStr(x, 1) + §\"a\")});", "AEval/1"},
		{":IF (nA > §1);", ""},
		{":IF(Len(§sText) > 1);", "Len/0"},
		{"x := (§", ""},
	} {
		if got := signatureAt(t, tc.marked); got != tc.want {
			t.Errorf("%q: got %q, want %q", tc.marked, got, tc.want)
		}
	}
}
