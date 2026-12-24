package server

import (
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// A 1-part DoProc of a procedure an included script has: definition,
// hover, references and the call graph follow it by rename's rule
// (catalog/features/definition.md A6, references.md A11).

const (
	incLibPath  = "Server Scripts/Rules/Lib.srvscr"
	incMidPath  = "Server Scripts/Rules/Mid.srvscr"
	incUsePath  = "Server Scripts/Rules/Use.srvscr"
	incDeepPath = "Server Scripts/Rules/Deep.srvscr"
	incOwnPath  = "Server Scripts/Rules/Own.srvscr"
	incOutPath  = "Server Scripts/Rules/Outside.srvscr"

	incLib  = "/* Description: The most days a rule allows.;\n:PROCEDURE MaxDays;\n\t:RETURN 30;\n:ENDPROC;\n"
	incMid  = ":INCLUDE Rules.Lib;\n"
	incUse  = ":INCLUDE Rules.Lib;\n\n:PROCEDURE Check;\n\t:RETURN DoProc(\"MaxDays\") + DoProc(\"Missing\");\n:ENDPROC;\n"
	incDeep = ":INCLUDE Rules.Mid;\n\n:PROCEDURE Check;\n\t:RETURN DoProc('maxdays') + ExecFunction(\"MaxDays\");\n:ENDPROC;\n"
	incOwn  = ":INCLUDE Rules.Lib;\n\n:PROCEDURE Check;\n\t:RETURN DoProc(\"MaxDays\");\n:ENDPROC;\n\n:PROCEDURE MaxDays;\n\t:RETURN 1;\n:ENDPROC;\n"
	incOut  = ":PROCEDURE Check;\n\t:RETURN DoProc(\"MaxDays\");\n:ENDPROC;\n"
)

func includeWorkspace(t *testing.T) *classWorkspace {
	return newClassWorkspace(t, map[string]string{
		incLibPath: incLib, incMidPath: incMid, incUsePath: incUse, incDeepPath: incDeep, incOwnPath: incOwn, incOutPath: incOut,
	})
}

// [spec feature.definition/A6] [spec feature.definition/A32]
func TestIncludedCall_Definition(t *testing.T) {
	for _, open := range []bool{false, true} {
		w := includeWorkspace(t)
		if open {
			w.openAll()
		}
		def := w.span(incLibPath, ":PROCEDURE MaxDays", "MaxDays")
		w.wantLocations("a direct include", w.definition(incUsePath, "\"MaxDays", 3), def)
		w.wantLocations("an include of an include", w.definition(incDeepPath, "'maxdays", 3), def)
		w.wantLocations("a procedure of its own comes first", w.definition(incOwnPath, "\"MaxDays", 3),
			w.span(incOwnPath, ":PROCEDURE MaxDays", "MaxDays"))
		w.wantLocations("no include", w.definition(incOutPath, "\"MaxDays", 3))
		w.wantLocations("a name no script has", w.definition(incUsePath, "\"Missing", 3))
		w.wantLocations("a one-part ExecFunction names a script", w.definition(incDeepPath, "ExecFunction(\"MaxDays", 16))
	}
}

// [spec feature.definition/A32] [spec feature.references/A35] An include
// that may be either of two files is followed to neither, as rename
// writes through neither.
func TestIncludedCall_AnAmbiguousIncludeIsNotFollowed(t *testing.T) {
	use := ":INCLUDE Lib;\n:RETURN DoProc(\"MaxDays\");\n"
	w := newClassWorkspace(t, map[string]string{"A/Lib.ssl": incLib, "B/Lib.ssl": incLib, "C/Use.ssl": use})
	w.wantLocations("definition", w.definition("C/Use.ssl", "\"MaxDays", 3))
	w.wantLocations("references", w.references("A/Lib.ssl", ":PROCEDURE MaxDays", 12, true), w.span("A/Lib.ssl", ":PROCEDURE MaxDays", "MaxDays"))
}

// [spec feature.hover/A36]
func TestIncludedCall_Hover(t *testing.T) {
	w := includeWorkspace(t)
	for _, c := range []struct{ rel, needle string }{{incUsePath, "\"MaxDays"}, {incDeepPath, "'maxdays"}} {
		if md := w.hover(c.rel, c.needle, 3); !strings.Contains(md, "MaxDays") || !strings.Contains(md, "Rules.Lib") {
			t.Errorf("%s: want the procedure and its script, got %q", c.rel, md)
		}
	}
	if md := w.hover(incOutPath, "\"MaxDays", 3); md != "" {
		t.Errorf("no include: want nothing, got %q", md)
	}
	if md := w.hover(incOwnPath, "\"MaxDays", 3); strings.Contains(md, "Rules.Lib") {
		t.Errorf("a procedure of its own comes first, got %q", md)
	}
}

// [spec feature.references/A11] [spec feature.references/A35] The same
// list from the header and from either call, and the calls rename edits.
func TestIncludedCall_References(t *testing.T) {
	for _, open := range []bool{false, true} {
		w := includeWorkspace(t)
		if open {
			w.openAll()
		}
		def := w.span(incLibPath, ":PROCEDURE MaxDays", "MaxDays")
		calls := []protocol.Location{w.span(incUsePath, "\"MaxDays", "MaxDays"), w.span(incDeepPath, "'maxdays", "maxdays")}
		for _, from := range []struct {
			rel, needle string
			offset      int
		}{{incLibPath, ":PROCEDURE MaxDays", 12}, {incUsePath, "\"MaxDays", 3}, {incDeepPath, "'maxdays", 3}} {
			w.wantLocations("from "+from.rel, w.references(from.rel, from.needle, from.offset, true), append(calls, def)...)
			w.wantLocations("from "+from.rel+", no declaration", w.references(from.rel, from.needle, from.offset, false), calls...)
		}
		w.wantLocations("a procedure of its own", w.references(incOwnPath, "\"MaxDays", 3, false), w.span(incOwnPath, "\"MaxDays", "MaxDays"))

		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: w.place(incLibPath, ":PROCEDURE MaxDays", 12), NewName: "Limit"})
		if err != nil || edit == nil {
			t.Fatalf("rename: %+v, %v", edit, err)
		}
		var edited []protocol.Location
		for uri, edits := range edit.Changes {
			for _, e := range edits {
				edited = append(edited, protocol.Location{URI: uri, Range: e.Range})
			}
		}
		w.wantLocations("what rename edits", edited, append(calls, def)...)
	}
}

// [spec feature.call_graph/A3] [spec feature.call_graph/A26]
func TestIncludedCall_CallGraph(t *testing.T) {
	w := includeWorkspace(t)
	g, err := w.s.handleCallGraph(&CallGraphParams{})
	if err != nil {
		t.Fatal(err)
	}
	got := map[string]CallGraphEdge{}
	for _, e := range g.Edges {
		if e.Kind == EdgeDoProc {
			got[e.From+" "+e.Target] = e
		}
	}
	lib := procedureID(w.uri[incLibPath], "MaxDays")
	for _, c := range []struct {
		from, target, to string
		resolved         bool
	}{
		{incUsePath, "MaxDays", lib, true},
		{incDeepPath, "maxdays", lib, true},
		{incOwnPath, "MaxDays", procedureID(w.uri[incOwnPath], "MaxDays"), true},
		{incOutPath, "MaxDays", unresolvedIDPrefix + procedureID(w.uri[incOutPath], "MaxDays"), false},
		{incUsePath, "Missing", unresolvedIDPrefix + procedureID(w.uri[incUsePath], "Missing"), false},
	} {
		if e := got[procedureID(w.uri[c.from], "Check")+" "+c.target]; e.To != c.to || e.Resolved != c.resolved || e.Ambiguous {
			t.Errorf("%s calls %s: got %+v, want an edge to %s", c.from, c.target, e, c.to)
		}
	}
}

// [spec feature.semantic_tokens/A19]
func TestIncludedCall_SemanticTokens(t *testing.T) {
	w := includeWorkspace(t)
	w.openAll()
	uri := w.uri[incUsePath]
	params := protocol.SemanticTokensParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}}
	data := semanticData(t, semanticRequest(t, w.s, string(protocol.MethodTextDocumentSemanticTokensFull), params))
	// `:RETURN DoProc("MaxDays") + DoProc("Missing");` on line 3 after a tab.
	const maxDays, missing = 17, 37
	function := decodeLegendType(t, "function")
	var line, start protocol.UInteger
	var got []protocol.UInteger
	for i := 0; i+4 < len(data); i += 5 {
		if data[i] > 0 {
			start = 0
		}
		line, start = line+data[i], start+data[i+1]
		if line == 3 && (start == maxDays || start == missing) && data[i+3] == function {
			got = append(got, start)
		}
	}
	if len(got) != 1 || got[0] != maxDays {
		t.Errorf("function tokens on the two names start at %v, want only %d", got, maxDays)
	}
}

// [spec feature.definition/A32] [spec feature.references/A35] A class
// file's procedures are methods: no DoProc of a script that includes it is
// followed there, nor listed, as rename edits none.
func TestIncludedCall_NotIntoAClassFile(t *testing.T) {
	w := newClassWorkspace(t, map[string]string{incLibPath: ":CLASS Lib;\n" + incLib, incUsePath: incUse})
	w.wantLocations("definition", w.definition(incUsePath, "\"MaxDays", 3))
	w.wantLocations("references", w.references(incLibPath, ":PROCEDURE MaxDays", 12, true), w.span(incLibPath, ":PROCEDURE MaxDays", "MaxDays"))
}
