package providers

import (
	"reflect"
	"testing"

	"starlims-lsp/internal/lexer"
)

// White space and line breaks may stand on either side of a member call's
// colon: the SSL runner built from the compiler's source runs `Me: Twice(4)`
// and `Me :Twice(4)` as method calls, and refuses `Me: Missing(1)` in a
// class as it refuses `Me:Missing(1)`. The site is the same call, for the
// call graph, navigation and the rules that read it.
// [spec feature.call_graph/A24]
func TestExtractClassSites_SpaceAroundTheColon(t *testing.T) {
	for _, call := range []string{"Me: Days(1)", "Me :Days(1)", "Me : Days(1)", "Me:\n\tDays(1)", "Me\n\t:Days(1)", "Me /* why; :Days(1)"} {
		text := ":CLASS A;\n:PROCEDURE Go;\n:RETURN " + call + ";\n:ENDPROC;\n"
		var got []string
		for _, s := range ExtractClassSites(lexer.NewLexer(text).Tokenize()) {
			if s.Kind == ClassMethod {
				got = append(got, s.Receiver+":"+s.Method)
			}
		}
		if want := []string{"Me:Days"}; !reflect.DeepEqual(got, want) {
			t.Errorf("%q: %v, want %v", call, got, want)
		}
	}
	// A variable whose class the procedure settles, and a field.
	const script = ":PROCEDURE Go;\n:DECLARE oRule, n;\noRule := CreateUdObject(\"Rules.DueRule\");\nn := oRule : Chek(1) + oRule\n\t:nDays;\n:RETURN n;\n:ENDPROC;\n"
	var got []string
	for _, s := range ExtractClassMemberSites(lexer.NewLexer(script).Tokenize()) {
		if s.Kind == ClassMethod || s.Kind == ClassField {
			got = append(got, s.Class+" "+s.Receiver+":"+s.Method)
		}
	}
	if want := []string{"Rules.DueRule oRule:Chek", "Rules.DueRule oRule:nDays"}; !reflect.DeepEqual(got, want) {
		t.Errorf("settled receiver: %v, want %v", got, want)
	}
	// What is not a member: a keyword on the next line after a value, and
	// a colon with nothing named after it.
	for _, text := range []string{":PROCEDURE Go;\n:DECLARE a;\n:IF a\n:ENDIF;\n:ENDPROC;\n", ":PROCEDURE Go;\n:RETURN Me: ;\n:ENDPROC;\n"} {
		for _, s := range ExtractClassMemberSites(lexer.NewLexer(text).Tokenize()) {
			if s.Kind == ClassMethod || s.Kind == ClassField {
				t.Errorf("%q: site %+v, want none", text, s)
			}
		}
	}
}
