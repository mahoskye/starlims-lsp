package server

import (
	"reflect"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"

	"starlims-lsp/internal/providers"
)

// positionOf returns the position of the nth (from 1) occurrence of text.
func positionOf(t *testing.T, document, text string, nth int) protocol.Position {
	t.Helper()
	offset := 0
	for ; nth > 0; nth-- {
		i := strings.Index(document[offset:], text)
		if i < 0 {
			t.Fatalf("%q not found often enough", text)
		}
		offset += i + 1
	}
	before := document[:offset-1]
	line := strings.Count(before, "\n")
	column := len([]rune(before[strings.LastIndexByte(before, '\n')+1:]))
	return protocol.Position{Line: uint32(line), Character: uint32(column)}
}

func hoverText(t *testing.T, s *SSLServer, pos protocol.Position) string {
	t.Helper()
	hover, err := s.handleHover(nil, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: testURI}, Position: pos,
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	if hover == nil {
		return ""
	}
	return hover.Contents.(protocol.MarkupContent).Value
}

// A variable hovers as the declaration in force where the cursor is.
// [spec feature.hover/A28]
func TestHandleHover_VariableScope(t *testing.T) {
	doc := `:DECLARE sShared;
:PROCEDURE First;
:PARAMETERS sV;
:DECLARE nOnlyFirst;
nOnlyFirst := sV;
:ENDPROC;
:PROCEDURE Second;
:DECLARE sV;
sV := sShared;
nOnlyFirst := 1;
:ENDPROC;
`
	s := newTestServerWithDocument(doc)
	for _, c := range []struct {
		word string
		nth  int
		want []string
	}{
		{"sV", 2, []string{"parameter variable", "Line 3"}},
		{"sV", 4, []string{"local variable", "Line 8"}},
		{"sShared", 2, []string{"Line 1"}},
	} {
		got := hoverText(t, s, positionOf(t, doc, c.word, c.nth))
		for _, want := range c.want {
			if !strings.Contains(got, want) {
				t.Errorf("%s #%d: want %q in %q", c.word, c.nth, want, got)
			}
		}
	}
	if got := hoverText(t, s, positionOf(t, doc, "nOnlyFirst", 3)); got != "" {
		t.Errorf("another procedure's local must not show, got %q", got)
	}
}

const receiverScopeDoc = `:PUBLIC oShared;
:PROCEDURE SendIt;
:DECLARE oM;
oM := Email{};
oM:Subject := "a";
oShared := Email{};
:ENDPROC;
:PROCEDURE Build;
:DECLARE oM;
oM := CreateUdObject({{"Subject", 1}, {"Total", 2}});
x := oM:Subject;
y := oShared:Subject;
DoProc("Use", {oM});
:ENDPROC;
:PROCEDURE Use;
:PARAMETERS oArg;
x := oArg:Total;
:ENDPROC;
:PROCEDURE Other;
:PARAMETERS oM;
x := oM:Total;
:ENDPROC;
`

// The receiver of a member is the procedure's own variable, not a like-named
// one in another procedure.
// [spec feature.hover/A29]
func TestHandleHover_ReceiverScope(t *testing.T) {
	s := newTestServerWithDocument(receiverScopeDoc)
	at := func(text string, nth, offset int) string {
		pos := positionOf(t, receiverScopeDoc, text, nth)
		pos.Character += uint32(offset)
		return hoverText(t, s, pos)
	}
	for name, c := range map[string]struct{ got, want string }{
		"class instance":     {at("oM:Subject", 1, 3), "Email property"},
		"object of its own":  {at("oM:Subject", 2, 3), "UDObject property (number)"},
		"public variable":    {at("oShared:Subject", 1, 8), "Email property"},
		"passed to callee":   {at("oArg:Total", 1, 5), "UDObject property (number)"},
		"unknown, elsewhere": {at("oM:Total", 1, 3), ""},
	} {
		if c.want == "" && c.got != "" || !strings.Contains(c.got, c.want) {
			t.Errorf("%s: want %q, got %q", name, c.want, c.got)
		}
	}
}

// [spec feature.completion/A20]
func TestContextAwareCompletions_ReceiverScope(t *testing.T) {
	s := newTestServerWithDocument(receiverScopeDoc)
	cache := s.documents.ParseDocument(testURI, s.documentVersion[testURI])
	labels := func(text string, nth int) []string {
		pos := positionOf(t, receiverScopeDoc, text, nth)
		var out []string
		for _, item := range s.contextAwareCompletions(testURI, cache, int(pos.Line)+1, int(pos.Character)+len("oM:")+1, false) {
			out = append(out, item.Label)
		}
		return out
	}
	if got := labels("oM:Subject", 2); !reflect.DeepEqual(got, []string{"Subject", "Total"}) {
		t.Errorf("want the object's own properties, got %v", got)
	}
	if got := labels("oM:Total", 1); len(got) != 0 {
		t.Errorf("want nothing for a receiver known only elsewhere, got %v", got)
	}
	if got := labels("oM:Subject", 1); len(got) < 5 {
		t.Errorf("want the Email members, got %v", got)
	}
}

// A code block's content hovers like other code, its parameters first.
// [spec feature.hover/A30]
func TestHandleHover_InsideCodeBlock(t *testing.T) {
	doc := `:PROCEDURE P;
:DECLARE nV, nK, oM, fnA, fnB;
oM := Email{};
fnA := {|nK| nK * nV + Len("nV é") + Len(oM:Subject) + oM:nV};
fnB := {|aX| AEval(aX, {|nK| nK +
	nV + aX})};
:ENDPROC;
`
	s := newTestServerWithDocument(doc)
	at := func(text string, nth, offset int) string {
		pos := positionOf(t, doc, text, nth)
		pos.Character += uint32(offset)
		return hoverText(t, s, pos)
	}
	for name, c := range map[string]struct{ got, want string }{
		"parameter in the header": {at("|nK|", 1, 1), "code block parameter"},
		"parameter in the body":   {at("nK * nV", 1, 0), "code block parameter"},
		"outer variable":          {at("nK * nV", 1, 5), "local variable"},
		"function":                {at("Len(oM", 1, 0), "Len("},
		"member after non-ASCII":  {at("oM:Subject", 1, 3), "Email property"},
		"string":                  {at(`"nV`, 1, 1), ""},
		"unknown member":          {at("oM:nV", 1, 3), ""},
		"nested parameter":        {at("nK +\n", 1, 0), "code block parameter"},
		"nested outer variable":   {at("nV + aX", 1, 0), "local variable"},
		"enclosing parameter":     {at("nV + aX", 1, 5), "code block parameter"},
		"after the block":         {at("};\n:ENDPROC", 1, 1), ""},
	} {
		if c.want == "" && c.got != "" || !strings.Contains(c.got, c.want) {
			t.Errorf("%s: want %q, got %q", name, c.want, c.got)
		}
	}
	if got := at("nK +\n", 1, 0); !strings.Contains(got, "Line 5, Column 26") {
		t.Errorf("the nested parameter's declaration is misplaced: %q", got)
	}
}

func TestCodeBlockAt_OutsideBlocks(t *testing.T) {
	doc := "fnA := {|x| x};\ny := {1, 2};\n"
	s := newTestServerWithDocument(doc)
	tokens := s.documents.ParseDocument(testURI, s.documentVersion[testURI]).Tokens
	for _, c := range []struct {
		line, column int
		inside       bool
	}{{1, 7, false}, {1, 8, false}, {1, 9, true}, {1, 14, true}, {1, 15, false}, {2, 8, false}, {3, 1, false}} {
		if got := providers.CodeBlockAt(tokens, c.line, c.column) != nil; got != c.inside {
			t.Errorf("%d:%d: inside = %v, want %v", c.line, c.column, got, c.inside)
		}
	}
}
