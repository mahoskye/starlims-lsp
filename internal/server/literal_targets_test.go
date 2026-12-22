package server

import (
	"slices"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// What a call names is one string literal alone, of any of the three kinds
// of string: the tests here ask every reader of call targets the same two
// questions, a target built from pieces and a target in brackets.

const literalHelpers = `:PROCEDURE Add;
:PARAMETERS nA, nB;
:RETURN nA + nB;
:ENDPROC;

:PROCEDURE AddUp;
:PARAMETERS nA, nB;
:RETURN nA + nB + 1;
:ENDPROC;
`

const literalCaller = `:PARAMETERS sName;
:DECLARE nR, sSuffix;
sSuffix := "Up";
nR := ExecFunction("LIMS.Helpers." + sName, {1, 2});
nR := ExecFunction("LIMS.Helpers.Add" + sSuffix, {1, 2});
nR := DoProc("Local" + sSuffix, {1, 2});
nR := RunDS("LIMS.Get" + sName);
nR := ExecFunction([LIMS.Helpers.AddUp], {1, 2});
nR := DoProc([LocalUp], {1, 2});
nR := RunDS([LIMS.GetOrders]);
:RETURN nR;

:PROCEDURE Local;
:PARAMETERS nA, nB;
:RETURN nA;
:ENDPROC;

:PROCEDURE LocalUp;
:PARAMETERS nA, nB;
:RETURN nB;
:ENDPROC;
`

// literalWorkspace indexes the two scripts and a data source, and opens the
// caller.
func literalWorkspace(t *testing.T) (s *SSLServer, caller, helpers, ds string) {
	t.Helper()
	wi, dir := newResolverIndex(t)
	caller = writeAndIndex(t, wi, dir, "Server Scripts/LIMS/Caller.srvscr", literalCaller)
	helpers = writeAndIndex(t, wi, dir, "Server Scripts/LIMS/Helpers.srvscr", literalHelpers)
	ds = writeAndIndex(t, wi, dir, "Data Sources/LIMS/GetOrders.ds", "SELECT * FROM orders\n")
	s = NewSSLServer()
	s.workspaceIndex = wi
	openDocument(s, caller, literalCaller)
	return s, caller, helpers, ds
}

func TestCallGraph_TargetBuiltFromPiecesIsNoCall(t *testing.T) {
	// [spec feature.call_graph/A22]
	s, _, helpers, _ := literalWorkspace(t)
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	for _, piece := range []string{"LIMS.Helpers.", "LIMS.Helpers.Add", "Local", "LIMS.Get"} {
		if e := edgeTo(g.Edges, piece); e != nil {
			t.Errorf("the piece %q of a concatenation is drawn as a call: %+v", piece, *e)
		}
	}
	for _, n := range g.Nodes {
		if n.Kind == GraphUnresolved {
			t.Errorf("a concatenation is drawn as a call to a missing target: %+v", n)
		}
	}
	// Nothing calls Add: the only text that holds its name is a piece.
	for _, e := range g.Edges {
		if e.To == procedureID(helpers, "Add") {
			t.Errorf("an edge to Add from a concatenation: %+v", e)
		}
	}
}

func TestCallGraph_BracketStringIsATarget(t *testing.T) {
	// [spec feature.call_graph/A23]
	s, caller, helpers, ds := literalWorkspace(t)
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	for _, want := range []CallGraphEdge{
		{From: caller, To: procedureID(helpers, "AddUp"), Kind: "ExecFunction", Target: "LIMS.Helpers.AddUp", Resolved: true},
		{From: caller, To: procedureID(caller, "LocalUp"), Kind: "DoProc", Target: "LocalUp", Resolved: true},
		{From: caller, To: ds, Kind: "RunDS", Target: "LIMS.GetOrders", Resolved: true},
	} {
		e := edgeTo(g.Edges, want.Target)
		if e == nil {
			t.Errorf("no edge for [%s]", want.Target)
			continue
		}
		got := *e
		got.Location = protocol.Location{}
		if got != want {
			t.Errorf("edge [%s] = %+v, want %+v", want.Target, got, want)
		}
	}
	// The call site is the name, brackets excluded.
	if e := edgeTo(g.Edges, "LocalUp"); e != nil && e.Location.Range != (protocol.Range{
		Start: protocol.Position{Line: 8, Character: 14},
		End:   protocol.Position{Line: 8, Character: 21},
	}) {
		t.Errorf("DoProc([LocalUp]) location = %+v", e.Location)
	}
}

func TestDefinition_FollowsABracketTargetAndNoPiece(t *testing.T) {
	// [spec feature.cross_file_resolution/A30]
	s, caller, helpers, ds := literalWorkspace(t)
	define := func(needle string, into uint32) []protocol.Location {
		t.Helper()
		pos := positionOf(t, literalCaller, needle, 1)
		pos.Character += into
		got, err := s.handleDefinition(nil, &protocol.DefinitionParams{TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: caller}, Position: pos,
		}})
		if err != nil {
			t.Fatal(err)
		}
		switch v := got.(type) {
		case protocol.Location:
			return []protocol.Location{v}
		case []protocol.Location:
			return v
		}
		return nil
	}
	for needle, want := range map[string]struct {
		uri  string
		line uint32
	}{
		"[LIMS.Helpers.AddUp]": {helpers, 5},
		"[LocalUp]":            {caller, 17},
		"[LIMS.GetOrders]":     {ds, 0},
	} {
		// Just inside the opening bracket and just inside the closing one.
		for _, into := range []uint32{1, uint32(len(needle) - 1)} {
			locs := define(needle, into)
			if len(locs) != 1 || locs[0].URI != want.uri || locs[0].Range.Start.Line != want.line {
				t.Errorf("definition at %s+%d = %+v, want %s line %d", needle, into, locs, want.uri, want.line)
			}
		}
	}
	for _, needle := range []string{`"LIMS.Helpers." +`, `"LIMS.Helpers.Add" +`, `"Local" +`, `"LIMS.Get" +`} {
		if locs := define(needle, 3); len(locs) != 0 {
			t.Errorf("definition inside the piece %s = %+v, want none", needle, locs)
		}
	}
}

func TestReferences_ListABracketTargetAndNoPiece(t *testing.T) {
	// [spec feature.cross_file_resolution/A30]
	s, caller, helpers, _ := literalWorkspace(t)
	openDocument(s, helpers, literalHelpers)
	lines := func(uri, text, procedure string) []uint32 {
		t.Helper()
		pos := positionOf(t, text, ":PROCEDURE "+procedure+";", 1)
		pos.Character += uint32(len(":PROCEDURE "))
		locs, err := s.handleReferences(nil, &protocol.ReferenceParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: pos},
		})
		if err != nil {
			t.Fatal(err)
		}
		var out []uint32
		for _, loc := range locs {
			if loc.URI == caller {
				out = append(out, loc.Range.Start.Line)
			}
		}
		slices.Sort(out)
		return out
	}
	// The calls are on lines 7 and 8 of the caller; the declaration of
	// LocalUp, which stands in the caller too, was not asked for.
	if got := lines(helpers, literalHelpers, "AddUp"); !slices.Equal(got, []uint32{7}) {
		t.Errorf("references of AddUp in the caller = %v, want the bracket call on line 7", got)
	}
	if got := lines(caller, literalCaller, "LocalUp"); !slices.Equal(got, []uint32{8}) {
		t.Errorf("references of LocalUp = %v, want the bracket call on line 8", got)
	}
	if got := lines(helpers, literalHelpers, "Add"); len(got) != 0 {
		t.Errorf("references of Add in the caller = %v, want none: its name stands there as a piece only", got)
	}
	if got := lines(caller, literalCaller, "Local"); len(got) != 0 {
		t.Errorf("references of Local = %v, want none: its name stands there as a piece only", got)
	}
}

func TestRename_EditsABracketTargetAndNoPiece(t *testing.T) {
	// [spec feature.cross_file_resolution/A30]
	rename := func(t *testing.T, inHelpers bool, procedure string) (callerAfter string) {
		t.Helper()
		s, caller, helpers, _ := literalWorkspace(t)
		openDocument(s, helpers, literalHelpers)
		uri, text := caller, literalCaller
		if inHelpers {
			uri, text = helpers, literalHelpers
		}
		pos := positionOf(t, text, ":PROCEDURE "+procedure+";", 1)
		pos.Character += uint32(len(":PROCEDURE "))
		edit, err := s.handleRename(nil, renameParamsAt(uri, pos.Line, pos.Character, "Renamed"))
		if err != nil || edit == nil {
			t.Fatalf("rename of %s: %v, %v", procedure, edit, err)
		}
		return applyProtocolEdits(literalCaller, edit.Changes[protocol.DocumentUri(caller)])
	}

	// A piece of a name is not the name: the caller's text stays as it was,
	// and the call still reaches AddUp and LocalUp.
	if got := rename(t, true, "Add"); got != literalCaller {
		t.Errorf("renaming Add edited the caller:\n%s", got)
	}
	if got := rename(t, false, "Local"); got != strings.Replace(literalCaller, ":PROCEDURE Local;", ":PROCEDURE Renamed;", 1) {
		t.Errorf("renaming Local edited more than its declaration:\n%s", got)
	}

	// A bracket target is renamed with its procedure, brackets kept.
	if got := rename(t, true, "AddUp"); !strings.Contains(got, "ExecFunction([LIMS.Helpers.Renamed], {1, 2})") {
		t.Errorf("renaming AddUp left the bracket call:\n%s", got)
	}
	if got := rename(t, false, "LocalUp"); !strings.Contains(got, "DoProc([Renamed], {1, 2})") || !strings.Contains(got, ":PROCEDURE Renamed;") {
		t.Errorf("renaming LocalUp left the bracket call or the declaration:\n%s", got)
	}
}

func TestInlayHints_BracketTargetNamesTheParameters(t *testing.T) {
	// [spec feature.inlay_hints/A15]
	s, caller, _, _ := literalWorkspace(t)
	labels := func(line uint32) []string {
		var out []string
		for _, h := range inlayHintsFor(t, s, caller, line, line) {
			out = append(out, h.Label)
		}
		return out
	}
	if got := labels(8); !slices.Equal(got, []string{"sProcedureName:", "aArguments:", "nA:", "nB:"}) {
		t.Errorf("hints for DoProc([LocalUp], {1, 2}) = %v", got)
	}
	// A name built from pieces names no procedure, as before.
	if got := labels(5); !slices.Equal(got, []string{"sProcedureName:", "aArguments:"}) {
		t.Errorf("hints for DoProc(\"Local\" + sSuffix, {1, 2}) = %v", got)
	}
}
