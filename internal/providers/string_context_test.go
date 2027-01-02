package providers

import (
	"fmt"
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// contextsOf describes the context of every string of src, in order: where
// it is, and the operator with the text of the whole expression.
func contextsOf(src string, isDataSource bool) string {
	lines := strings.Split(src, "\n")
	var out []string
	for _, token := range GetLexicalTokens(src, lexer.NewLexer(src).Tokenize(), isDataSource) {
		c := token.Context
		if c == nil {
			if token.Kind == LexicalString {
				out = append(out, "none")
			}
			continue
		}
		at := c.In
		if c.Call != nil {
			at += fmt.Sprintf(" %s#%d", c.Call.Name, c.Call.Argument)
			if c.Call.Class {
				at += " class"
			}
		}
		if c.Assignment != nil {
			at += " " + c.Assignment.Target + " " + c.Assignment.Operator
		}
		if c.Array {
			at += " array"
		}
		if (c.Operator == "") != (c.Expression == nil) {
			at += " OPERATOR AND EXPRESSION DISAGREE"
		}
		if c.Expression != nil {
			line := []rune(lines[c.Expression.Start.Line])
			at += fmt.Sprintf(" %s <%s>", c.Operator, string(line[c.Expression.Start.Character:c.Expression.End.Character]))
		}
		if token.Kind != LexicalString {
			at += " NOT A STRING"
		}
		out = append(out, at)
	}
	return strings.Join(out, " | ")
}

func TestStringContext(t *testing.T) {
	// [spec feature.lexical_tokens/A15]
	for src, want := range map[string]string{
		`aR := SQLExecute("S");`:               "argument SQLExecute#1",
		`SQLExecute("S" + sW);`:                `argument SQLExecute#1 + <"S" + sW>`,
		`SQLExecute("S" + sW + " O");`:         `argument SQLExecute#1 + <"S" + sW + " O"> | argument SQLExecute#1 + <"S" + sW + " O">`,
		`SQLExecute(("S" + sW) - sO);`:         `argument SQLExecute#1 + <("S" + sW) - sO>`,
		`SQLExecute((("S")));`:                 "argument SQLExecute#1",
		`RunSQL(sQ,, {"a", {"b" + sX}});`:      `argument RunSQL#3 array | argument RunSQL#3 array + <"b" + sX>`,
		`oDs /* x; */ : Open("S");`:            "none",
		`oDs : Open(1, 'S');`:                  "argument oDs:Open#2",
		`oM := Email{"a"};`:                    "argument Email#1 class",
		`sQ := "S";`:                           "assignment sQ :=",
		`sQ += "S";`:                           "assignment sQ +=",
		`oR:aX[1] := "S" + sW;`:                `assignment oR:aX[1] := + <"S" + sW>`,
		`aR := {"S"};`:                         "assignment aR := array",
		`sA := sB := "S";`:                     "assignment sB :=",
		`:IF Empty(sQ := "S");`:                "assignment sQ :=",
		`:PARAMETERS sQ; :DEFAULT sQ, "S";`:    "assignment sQ :DEFAULT",
		`:RETURN "S";`:                         "return",
		`:RETURN {"S"};`:                       "return array",
		`:IF sQ == "S" .AND. bX;`:              `other == <sQ == "S" .AND. bX>`,
		`:IF .NOT. "S";`:                       `other .NOT. <.NOT. "S">`,
		`sQ := ("S"):Trim();`:                  "receiver",
		`sQ := {"S", "T"}[n];`:                 "receiver array | receiver array",
		`nA := oMap["S"];`:                     "subscript",
		`"S";`:                                 "other",
		`😀 := 1; x := "S";`:                    "assignment x :=",
		`SQLExecute(IIF(bX, "S", "T") + "U");`: `argument IIF#2 | argument IIF#3 | argument SQLExecute#1 + <IIF(bX, "S", "T") + "U">`,
	} {
		if got := contextsOf(src, false); got != want {
			t.Errorf("%s\n got %s\nwant %s", src, got, want)
		}
	}
}

func TestStringContext_NotKnown(t *testing.T) {
	// [spec feature.lexical_tokens/A16]
	for src, want := range map[string]string{
		`SQLExecute("S" +);`:             "none",
		`SQLExecute("S" "T");`:           "none | none",
		`SQLExecute("S"`:                 "none",
		`:INCLUDE "Shared.Names";`:       "none",
		`:DECLARE sA := "S";`:            "none",
		`/* "S";`:                        "",
		`fnA := {|x| Left("S", x)};`:     "",
		":REGION A;\n\"S\"\n:ENDREGION;": "",
	} {
		if got := contextsOf(src, false); got != want {
			t.Errorf("%s: got %q, want %q", src, got, want)
		}
	}
	if got := contextsOf(":PARAMETERS sA := \"S\";\nSELECT 'x' FROM T WHERE A = @sA\n", true); got != "none" {
		t.Errorf("a SQL data source: %q", got)
	}
}
