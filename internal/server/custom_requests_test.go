package server

import (
	"encoding/json"
	"slices"
	"strings"
	"testing"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// callCustom sends a custom request through the wrapper handler, the way
// a client's JSON reaches it, and decodes the result into out.
func callCustom(t *testing.T, s *SSLServer, method string, params any, out any) {
	t.Helper()
	inner := &s.handler
	inner.SetInitialized(true)
	raw, err := json.Marshal(params)
	if err != nil {
		t.Fatal(err)
	}
	r, validMethod, validParams, err := NewWrapperHandler(inner, s).Handle(&glsp.Context{Method: method, Params: raw})
	if err != nil || !validMethod || !validParams {
		t.Fatalf("%s: (%v, %v, %v)", method, validMethod, validParams, err)
	}
	encoded, err := json.Marshal(r)
	if err != nil {
		t.Fatal(err)
	}
	if err := json.Unmarshal(encoded, out); err != nil {
		t.Fatalf("%s: decoding %s: %v", method, encoded, err)
	}
}

func TestInitialize_AdvertisesCustomRequests(t *testing.T) {
	// [spec feature.syntax_tree/A11] [spec feature.call_graph/A7]
	// [spec feature.lexical_tokens/A2] [spec feature.workspace_diagnostics/A8]
	s := NewSSLServer()
	res, err := s.handleInitialize(nil, &protocol.InitializeParams{})
	if err != nil {
		t.Fatal(err)
	}
	raw, _ := json.Marshal(res)
	var decoded struct {
		Capabilities struct {
			Experimental struct {
				SSL map[string]int `json:"ssl"`
			} `json:"experimental"`
		} `json:"capabilities"`
	}
	if err := json.Unmarshal(raw, &decoded); err != nil {
		t.Fatal(err)
	}
	got := decoded.Capabilities.Experimental.SSL
	if got["syntaxTree"] != 1 || got["callGraph"] != 1 || got["lexicalTokens"] != 1 || got["workspaceDiagnostics"] != 1 {
		t.Errorf("experimental.ssl = %v, want syntaxTree, callGraph, lexicalTokens and workspaceDiagnostics at version 1", got)
	}
}

func TestSyntaxTreeRequest(t *testing.T) {
	// [spec feature.syntax_tree/A10]
	s := newTestServerWithDocument(":PROCEDURE Greet;\n\tsMsg := \"😀\"; /* hi;\n:ENDPROC;\n")
	s.documentVersion[testURI] = 7

	var tree SyntaxTreeResult
	callCustom(t, s, MethodSyntaxTree, SyntaxTreeParams{TextDocument: TextDocumentIdentifier{URI: testURI}}, &tree)
	if tree.URI != testURI || tree.Version != 7 || len(tree.Nodes) != 1 {
		t.Fatalf("got uri %q version %d, %d nodes; want %q, 7, 1", tree.URI, tree.Version, len(tree.Nodes), testURI)
	}
	proc := tree.Nodes[0]
	if proc.Kind != "procedure" || proc.Name != "Greet" || proc.HeaderRange == nil || proc.CloserRange == nil {
		t.Fatalf("procedure node = %+v", proc)
	}
	if len(proc.Children) != 2 {
		t.Fatalf("procedure children = %+v, want the statement and the comment", proc.Children)
	}
	// The emoji is one rune but two UTF-16 units: the comment after it
	// starts at UTF-16 offset 15, not at its rune column 14.
	if c := proc.Children[1]; c.Kind != "comment" || c.Range.Start.Character != 15 {
		t.Errorf("comment = %+v, want it at UTF-16 character 15", c)
	}

	var missing *SyntaxTreeResult
	callCustom(t, s, MethodSyntaxTree, SyntaxTreeParams{TextDocument: TextDocumentIdentifier{URI: "file:///not/open.ssl"}}, &missing)
	if missing != nil {
		t.Errorf("unopened document: got %+v, want null", missing)
	}
}

func TestLexicalTokensRequest_StringContext(t *testing.T) {
	// [spec feature.lexical_tokens/A15]
	s := newTestServerWithDocument("sG := \"😀\"; SQLExecute({\"😀\" + sW});\n")
	var got LexicalTokensResult
	callCustom(t, s, MethodLexicalTokens, LexicalTokensParams{TextDocument: TextDocumentIdentifier{URI: testURI}}, &got)
	raw, err := json.Marshal(got.Tokens)
	if err != nil {
		t.Fatal(err)
	}
	want := `[{"kind":"string","range":{"start":{"line":0,"character":6},"end":{"line":0,"character":10}},` +
		`"context":{"in":"assignment","assignment":{"target":"sG","operator":":="}}},` +
		`{"kind":"string","range":{"start":{"line":0,"character":24},"end":{"line":0,"character":28}},` +
		`"context":{"in":"argument","call":{"name":"SQLExecute","argument":1},"operator":"+",` +
		`"expression":{"start":{"line":0,"character":24},"end":{"line":0,"character":33}},"array":true}}]`
	if string(raw) != want {
		t.Errorf(" got %s\nwant %s", raw, want)
	}
}

func TestLexicalTokensRequest(t *testing.T) {
	// [spec feature.lexical_tokens/A1]
	s := newTestServerWithDocument(":PROCEDURE Greet;\n\tsMsg := \"😀\"; /* hi;\n:ENDPROC;\n")
	s.documentVersion[testURI] = 7

	var got LexicalTokensResult
	callCustom(t, s, MethodLexicalTokens, LexicalTokensParams{TextDocument: TextDocumentIdentifier{URI: testURI}}, &got)
	if got.URI != testURI || got.Version != 7 {
		t.Fatalf("got uri %q version %d; want %q, 7", got.URI, got.Version, testURI)
	}
	type span struct {
		kind                          string
		startLine, startChar, endChar int
	}
	// The emoji is one rune but two UTF-16 units: the string ends at
	// UTF-16 character 13 and the comment after it starts at 15.
	want := []span{
		{"keyword", 0, 0, 10},
		{"string", 1, 9, 13},
		{"comment", 1, 15, 21},
		{"keyword", 2, 0, 8},
	}
	if len(got.Tokens) != len(want) {
		t.Fatalf("tokens = %+v, want %d of them", got.Tokens, len(want))
	}
	for i, w := range want {
		tk := got.Tokens[i]
		if tk.Kind != w.kind || int(tk.Range.Start.Line) != w.startLine || int(tk.Range.End.Line) != w.startLine ||
			int(tk.Range.Start.Character) != w.startChar || int(tk.Range.End.Character) != w.endChar {
			t.Errorf("token %d = %+v, want %+v", i, tk, w)
		}
	}

	var missing *LexicalTokensResult
	callCustom(t, s, MethodLexicalTokens, LexicalTokensParams{TextDocument: TextDocumentIdentifier{URI: "file:///not/open.ssl"}}, &missing)
	if missing != nil {
		t.Errorf("unopened document: got %+v, want null", missing)
	}

	// A document with nothing to report answers an empty list, not null.
	s.documents.SetDocument(testURI, "nCount := 1;\n", 8)
	s.documentVersion[testURI] = 8
	r, _, _, err := NewWrapperHandler(&s.handler, s).Handle(&glsp.Context{
		Method: MethodLexicalTokens,
		Params: json.RawMessage(`{"textDocument":{"uri":"` + testURI + `"}}`),
	})
	if err != nil {
		t.Fatal(err)
	}
	encoded, _ := json.Marshal(r)
	if want := `{"uri":"` + testURI + `","version":8,"tokens":[]}`; string(encoded) != want {
		t.Errorf("no tokens = %s, want %s", encoded, want)
	}
}

func TestLexicalTokensDataSourceByURI(t *testing.T) {
	// [spec feature.lexical_tokens/A10]
	s := NewSSLServer()
	uri := "file:///workspace/Data%20Sources/LIMS/GetOrders.ds"
	s.documents.SetDocument(uri, "SELECT ID, 'x' AS TAG FROM ORDERS /* all */\n", 1)
	s.documentVersion[uri] = 1

	var got LexicalTokensResult
	callCustom(t, s, MethodLexicalTokens, LexicalTokensParams{TextDocument: TextDocumentIdentifier{URI: uri}}, &got)
	if len(got.Tokens) != 0 {
		t.Errorf("SQL data source: got %+v, want no tokens", got.Tokens)
	}
}

const ordersScript = `:INCLUDE LIMS.Helpers;
/* region Entry;
:PROCEDURE Main;
	DoProc("Total");
	ExecFunction("LIMS.Helpers.Calc", {1});
	aRows := RunDS("LIMS.GetOrders");
	ExecFunction("LIMS.Missing");
	DoProc("Gone");
:ENDPROC;
/* endregion;
:PROCEDURE Total;
:ENDPROC;
`

const helpersScript = `:PROCEDURE Calc;
	:PARAMETERS n;
	:RETURN n;
:ENDPROC;
`

// newCallGraphServer indexes a small workspace: Orders calls into itself,
// into Helpers, into a data source, and at two targets that do not exist.
func newCallGraphServer(t *testing.T) (s *SSLServer, orders, helpers, ds string) {
	t.Helper()
	wi, dir := newResolverIndex(t)
	orders = writeAndIndex(t, wi, dir, "Server Scripts/LIMS/Orders.srvscr", ordersScript)
	helpers = writeAndIndex(t, wi, dir, "Server Scripts/LIMS/Helpers.srvscr", helpersScript)
	ds = writeAndIndex(t, wi, dir, "Data Sources/LIMS/GetOrders.ds", "SELECT * FROM orders\n")
	s = NewSSLServer()
	s.workspaceIndex = wi
	return s, orders, helpers, ds
}

func edgeTo(edges []CallGraphEdge, target string) *CallGraphEdge {
	for i := range edges {
		if edges[i].Target == target {
			return &edges[i]
		}
	}
	return nil
}

func nodeByID(nodes []CallGraphNode, id string) *CallGraphNode {
	for i := range nodes {
		if nodes[i].ID == id {
			return &nodes[i]
		}
	}
	return nil
}

func TestCallGraphNodes(t *testing.T) {
	// [spec feature.call_graph/A1]
	s, orders, helpers, ds := newCallGraphServer(t)
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	for id, want := range map[string]string{
		orders:                             "script",
		helpers:                            "script",
		ds:                                 "dataSource",
		procedureID(orders, "Main"):        "procedure",
		procedureID(orders, "Total"):       "procedure",
		procedureID(helpers, "Calc"):       "procedure",
		"unresolved:dispatch:lims.missing": "unresolved",
	} {
		n := nodeByID(g.Nodes, id)
		if n == nil || n.Kind != want {
			t.Errorf("node %s = %+v, want kind %s", id, n, want)
		}
	}
	if n := nodeByID(g.Nodes, orders); n.Name != "LIMS.Orders" {
		t.Errorf("script name = %q, want LIMS.Orders", n.Name)
	}
	main := nodeByID(g.Nodes, procedureID(orders, "Main"))
	if main.Container != orders || len(main.Regions) != 1 || main.Regions[0] != "Entry" {
		t.Errorf("Main = %+v, want container %s and region Entry", main, orders)
	}
	if loc := main.Location; loc == nil || loc.URI != orders || loc.Range.Start.Line != 2 || loc.Range.End.Line != 9 {
		t.Errorf("Main location = %+v, want lines 2 through 8", main.Location)
	}
	if total := nodeByID(g.Nodes, procedureID(orders, "Total")); len(total.Regions) != 0 {
		t.Errorf("Total regions = %v, want none", total.Regions)
	}
}

func TestCallGraphEdges(t *testing.T) {
	// [spec feature.call_graph/A2] [spec feature.call_graph/A3]
	s, orders, helpers, ds := newCallGraphServer(t)
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	main := procedureID(orders, "Main")
	for _, want := range []CallGraphEdge{
		{From: orders, To: helpers, Kind: "Include", Target: "LIMS.Helpers", Resolved: true},
		{From: main, To: procedureID(orders, "Total"), Kind: "DoProc", Target: "Total", Resolved: true},
		{From: main, To: procedureID(helpers, "Calc"), Kind: "ExecFunction", Target: "LIMS.Helpers.Calc", Resolved: true},
		{From: main, To: ds, Kind: "RunDS", Target: "LIMS.GetOrders", Resolved: true},
		{From: main, To: "unresolved:dispatch:lims.missing", Kind: "ExecFunction", Target: "LIMS.Missing"},
		{From: main, To: "unresolved:" + procedureID(orders, "Gone"), Kind: "DoProc", Target: "Gone"},
	} {
		e := edgeTo(g.Edges, want.Target)
		if e == nil {
			t.Errorf("no edge for %s", want.Target)
			continue
		}
		got := *e
		got.Location = protocol.Location{}
		if got != want {
			t.Errorf("edge %s = %+v, want %+v", want.Target, got, want)
		}
	}
	// The call site is the target string, quotes excluded.
	e := edgeTo(g.Edges, "Total")
	if e.Location.URI != orders || e.Location.Range != (protocol.Range{
		Start: protocol.Position{Line: 3, Character: 9},
		End:   protocol.Position{Line: 3, Character: 14},
	}) {
		t.Errorf("DoProc(\"Total\") location = %+v", e.Location)
	}
}

func TestCallGraphScope(t *testing.T) {
	// [spec feature.call_graph/A4] [spec feature.call_graph/A5]
	s, orders, helpers, ds := newCallGraphServer(t)
	zero, one := 0, 1

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: helpers},
		Procedure:    "calc",
		Depth:        &one,
		Direction:    "incoming",
	}, &g)
	if len(g.Edges) != 1 || g.Edges[0].Target != "LIMS.Helpers.Calc" {
		t.Errorf("callers of Calc: edges %+v, want only Main's call", g.Edges)
	}
	// Main came with its script; nothing Main calls did.
	if nodeByID(g.Nodes, procedureID(orders, "Main")) == nil || nodeByID(g.Nodes, orders) == nil || nodeByID(g.Nodes, ds) != nil {
		t.Errorf("callers of Calc: nodes %+v", g.Nodes)
	}

	callCustom(t, s, MethodCallGraph, CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: orders},
		Depth:        &zero,
	}, &g)
	for _, e := range g.Edges {
		if e.Target != "Total" {
			t.Errorf("depth 0 from Orders: unexpected edge %+v", e)
		}
	}
	if nodeByID(g.Nodes, helpers) != nil {
		t.Errorf("depth 0 from Orders reached Helpers")
	}

	callCustom(t, s, MethodCallGraph, CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: orders},
		Direction:    "outgoing",
	}, &g)
	if len(g.Edges) != 6 || nodeByID(g.Nodes, ds) == nil {
		t.Errorf("everything Orders calls: %d edges, nodes %+v", len(g.Edges), g.Nodes)
	}
}

func TestCallGraphOpenBufferWins(t *testing.T) {
	// [spec feature.call_graph/A6]
	s, orders, _, _ := newCallGraphServer(t)
	// The buffer drops every call but one and adds a procedure.
	s.documents.SetDocument(orders, ":PROCEDURE Main;\n\tDoProc(\"Added\");\n:ENDPROC;\n:PROCEDURE Added;\n:ENDPROC;\n", 2)
	s.documentVersion[orders] = 2

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: orders}, Direction: "outgoing"}, &g)
	if len(g.Edges) != 1 || g.Edges[0].To != procedureID(orders, "Added") || !g.Edges[0].Resolved {
		t.Errorf("edges from the open buffer = %+v", g.Edges)
	}
	if g.Edges[0].Location.Range.Start.Line != 1 {
		t.Errorf("call site from the buffer = %+v, want line 1", g.Edges[0].Location)
	}
}

// A procedure typed over in an open buffer and not saved: a call to the
// old name from another file is drawn unresolved, as definition answers
// null for it, and a call to the new name is resolved.
func TestCallGraphFollowsUnsavedProcedureNames(t *testing.T) {
	// [spec feature.call_graph/A21]
	s, orders, helpers, _ := newCallGraphServer(t)
	s.documents.SetDocument(helpers, ":PROCEDURE Compute;\n\t:PARAMETERS n;\n\t:RETURN n;\n:ENDPROC;\n", 2)
	s.documentVersion[helpers] = 2
	s.documents.SetDocument(orders, ":PROCEDURE Main;\n\tExecFunction(\"LIMS.Helpers.Calc\", {1});\n\tExecFunction(\"LIMS.Helpers.Compute\", {1});\n:ENDPROC;\n", 2)
	s.documentVersion[orders] = 2

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
	if n := nodeByID(g.Nodes, procedureID(helpers, "Calc")); n != nil {
		t.Errorf("the graph has a node for a procedure the buffer no longer has: %+v", n)
	}
	old := edgeTo(g.Edges, "LIMS.Helpers.Calc")
	if old == nil || old.Resolved {
		t.Errorf("the call to the old name should be unresolved, got %+v", old)
	} else if n := nodeByID(g.Nodes, old.To); n == nil || n.Kind != GraphUnresolved {
		t.Errorf("the call to the old name should point at an unresolved node, got %+v", n)
	}
	if e := edgeTo(g.Edges, "LIMS.Helpers.Compute"); e == nil || !e.Resolved || e.To != procedureID(helpers, "Compute") {
		t.Errorf("the call to the new name should resolve to the buffer's procedure, got %+v", e)
	}
}

func TestCallGraphRegionPath(t *testing.T) {
	// [spec feature.call_graph/A8]
	wi, dir := newResolverIndex(t)
	uri := writeAndIndex(t, wi, dir, "Server Scripts/LIMS/Nested.srvscr",
		"/* region Outer;\n/* region Inner;\n:PROCEDURE Deep;\n:ENDPROC;\n/* endregion;\n:PROCEDURE Shallow;\n:ENDPROC;\n/* endregion;\n")
	s := NewSSLServer()
	s.workspaceIndex = wi

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
	for name, want := range map[string][]string{"Deep": {"Outer", "Inner"}, "Shallow": {"Outer"}} {
		n := nodeByID(g.Nodes, procedureID(uri, name))
		if n == nil || !slices.Equal(n.Regions, want) {
			t.Errorf("%s = %+v, want regions %v", name, n, want)
		}
	}
}

func TestCallGraphUnresolvedDataSourceAndInclude(t *testing.T) {
	// [spec feature.call_graph/A9]
	wi, dir := newResolverIndex(t)
	src := ":INCLUDE LIMS.NoSuchLib;\naRows := RunDS(\"LIMS.NoSuchQuery\");\n"
	a := writeAndIndex(t, wi, dir, "Server Scripts/LIMS/A.srvscr", src)
	b := writeAndIndex(t, wi, dir, "Server Scripts/LIMS/B.srvscr", src)
	s := NewSSLServer()
	s.workspaceIndex = wi

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
	for _, c := range []struct{ id, kind, target string }{
		{"unresolved:include:lims.nosuchlib", "Include", "LIMS.NoSuchLib"},
		{"unresolved:dataSource:lims.nosuchquery", "RunDS", "LIMS.NoSuchQuery"},
	} {
		if n := nodeByID(g.Nodes, c.id); n == nil || n.Kind != GraphUnresolved || n.Name != c.target {
			t.Errorf("node %s = %+v, want unresolved %s", c.id, n, c.target)
		}
		from := map[string]bool{}
		for _, e := range g.Edges {
			if e.To == c.id {
				if e.Kind != c.kind || e.Resolved {
					t.Errorf("edge to %s = %+v, want unresolved %s", c.id, e, c.kind)
				}
				from[e.From] = true
			}
		}
		if !from[a] || !from[b] || len(from) != 2 {
			t.Errorf("edges to %s come from %v, want A and B", c.id, from)
		}
	}
}

func TestCallGraphIndexedFilePositionsInUTF16(t *testing.T) {
	// [spec feature.call_graph/A10]
	wi, dir := newResolverIndex(t)
	uri := writeAndIndex(t, wi, dir, "Server Scripts/LIMS/Emoji.srvscr", ":PROCEDURE Main;\n\tsMsg := \"😀\"; DoProc(\"Helper\");\n:ENDPROC;\n:PROCEDURE Helper;\n:ENDPROC;\n")
	s := NewSSLServer()
	s.workspaceIndex = wi // the file is indexed, not open

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
	e := edgeTo(g.Edges, "Helper")
	if e == nil || e.To != procedureID(uri, "Helper") {
		t.Fatalf("edge to Helper = %+v", e)
	}
	// The emoji is one rune but two UTF-16 units: "Helper" starts at rune
	// column 22, UTF-16 character 23.
	if want := (protocol.Range{Start: protocol.Position{Line: 1, Character: 23}, End: protocol.Position{Line: 1, Character: 29}}); e.Location.Range != want {
		t.Errorf("location = %+v, want %+v", e.Location.Range, want)
	}
}

func TestCallGraphAmbiguousTarget(t *testing.T) {
	// [spec feature.call_graph/A11]
	wi, dir := newResolverIndex(t)
	one := writeAndIndex(t, wi, dir, "site1/Server Scripts/LIMS/Dup.srvscr", ":RETURN 1;\n")
	two := writeAndIndex(t, wi, dir, "site2/Server Scripts/LIMS/Dup.srvscr", ":RETURN 2;\n")
	caller := writeAndIndex(t, wi, dir, "site1/Server Scripts/LIMS/Caller.srvscr", "ExecFunction(\"LIMS.Dup\");\n")
	s := NewSSLServer()
	s.workspaceIndex = wi

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
	to := map[string]bool{}
	for _, e := range g.Edges {
		if e.From != caller {
			continue
		}
		if !e.Resolved || !e.Ambiguous || e.Target != "LIMS.Dup" {
			t.Errorf("edge = %+v, want resolved and ambiguous", e)
		}
		to[e.To] = true
	}
	if !to[one] || !to[two] || len(to) != 2 {
		t.Errorf("edges from Caller go to %v, want both Dup scripts", to)
	}
}

func TestCallGraphEmptyScopeAndBadParams(t *testing.T) {
	// [spec feature.call_graph/A12] [spec feature.syntax_tree/A13]
	// [spec feature.lexical_tokens/A13]
	s, _, _, _ := newCallGraphServer(t)
	s.handler.SetInitialized(true)

	r, _, _, err := NewWrapperHandler(&s.handler, s).Handle(&glsp.Context{
		Method: MethodCallGraph,
		Params: json.RawMessage(`{"textDocument":{"uri":"file:///nowhere/Unknown.srvscr"}}`),
	})
	if err != nil {
		t.Fatal(err)
	}
	encoded, _ := json.Marshal(r)
	if want := `{"nodes":[],"edges":[],"indexing":false}`; string(encoded) != want {
		t.Errorf("unknown scope = %s, want %s", encoded, want)
	}

	for _, method := range []string{MethodCallGraph, MethodSyntaxTree, MethodLexicalTokens} {
		_, validMethod, validParams, err := NewWrapperHandler(&s.handler, s).Handle(&glsp.Context{Method: method, Params: json.RawMessage(`["not", "an", "object"]`)})
		if !validMethod || validParams || err == nil {
			t.Errorf("%s with an array for params: (%v, %v, %v), want a known method, invalid params and an error", method, validMethod, validParams, err)
		}
	}
}

// --- Class edges (issue #369) ---

const dueRuleClass = `:CLASS DueRule;
:DECLARE nDays;

:PROCEDURE DueDate;
	:RETURN Me:Counts();
:ENDPROC;

:PROCEDURE Counts;
	:RETURN Me:IsProperty("nDays");
:ENDPROC;
`

const rushRuleClass = `:CLASS RushRule;
:INHERIT Rules.DueRule;

:PROCEDURE Counts;
	:RETURN Base:Counts() .AND. Me:DueDate();
:ENDPROC;
`

const plannerScript = `:PROCEDURE Plan;
	:PARAMETERS oGiven;
	:DECLARE oRule, oGone, oEither;
	oRule := CreateUdObject("Rules.RushRule", {3});
	oGone := CreateUdObject("Rules.Gone");
	oEither := CreateUdObject("Rules.DueRule");
	oEither := DoProc("Pick");
	oGiven:DueDate();
	oEither:DueDate();
	oRule:AddProperty("sNote");
	:RETURN oRule:DueDate() + oRule:Counts();
:ENDPROC;

:PROCEDURE Pick;
:ENDPROC;
`

// newClassGraphServer indexes a class, a class that inherits it, and a
// script that creates objects of both and calls their methods.
func newClassGraphServer(t *testing.T) (s *SSLServer, due, rush, planner string) {
	t.Helper()
	wi, dir := newResolverIndex(t)
	due = writeAndIndex(t, wi, dir, "Server Scripts/Rules/DueRule.srvscr", dueRuleClass)
	rush = writeAndIndex(t, wi, dir, "Server Scripts/Rules/RushRule.srvscr", rushRuleClass)
	planner = writeAndIndex(t, wi, dir, "Server Scripts/Rules/Planner.srvscr", plannerScript)
	s = NewSSLServer()
	s.workspaceIndex = wi
	return s, due, rush, planner
}

// edgesOfKind returns the edges of one kind with their locations cleared.
func edgesOfKind(edges []CallGraphEdge, kind string) []CallGraphEdge {
	var out []CallGraphEdge
	for _, e := range edges {
		if e.Kind == kind {
			e.Location = protocol.Location{}
			out = append(out, e)
		}
	}
	return out
}

func TestCallGraphCreateAndInheritEdges(t *testing.T) {
	// [spec feature.call_graph/A13] [spec feature.call_graph/A14]
	s, due, rush, planner := newClassGraphServer(t)
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	plan := procedureID(planner, "Plan")
	wantCreates := []CallGraphEdge{
		{From: plan, To: rush, Kind: "CreateUdObject", Target: "Rules.RushRule", Resolved: true},
		{From: plan, To: "unresolved:class:rules.gone", Kind: "CreateUdObject", Target: "Rules.Gone"},
		{From: plan, To: due, Kind: "CreateUdObject", Target: "Rules.DueRule", Resolved: true},
	}
	if got := edgesOfKind(g.Edges, "CreateUdObject"); !slices.Equal(got, wantCreates) {
		t.Errorf("CreateUdObject edges = %+v, want %+v", got, wantCreates)
	}
	if n := nodeByID(g.Nodes, "unresolved:class:rules.gone"); n == nil || n.Kind != "unresolved" || n.Name != "Rules.Gone" {
		t.Errorf("the class that is not there = %+v", n)
	}
	// The call site is the class name, quotes excluded.
	e := edgeTo(g.Edges, "Rules.RushRule")
	if e.Location.URI != planner || e.Location.Range != (protocol.Range{
		Start: protocol.Position{Line: 3, Character: 26},
		End:   protocol.Position{Line: 3, Character: 40},
	}) {
		t.Errorf("CreateUdObject location = %+v", e.Location)
	}

	// The class file inherits its parent's file; the site is the parent's name.
	wantInherit := []CallGraphEdge{{From: rush, To: due, Kind: "Inherit", Target: "Rules.DueRule", Resolved: true}}
	if got := edgesOfKind(g.Edges, "Inherit"); !slices.Equal(got, wantInherit) {
		t.Errorf("Inherit edges = %+v, want %+v", got, wantInherit)
	}
	for _, e := range g.Edges {
		if e.Kind == "Inherit" && (e.Location.URI != rush || e.Location.Range != (protocol.Range{
			Start: protocol.Position{Line: 1, Character: 9},
			End:   protocol.Position{Line: 1, Character: 22},
		})) {
			t.Errorf("Inherit location = %+v", e.Location)
		}
	}
}

func TestCallGraphInheritUnresolvedAndOutsideAClass(t *testing.T) {
	// [spec feature.call_graph/A14]
	wi, dir := newResolverIndex(t)
	orphan := writeAndIndex(t, wi, dir, "Server Scripts/Rules/Orphan.srvscr", ":CLASS Orphan;\n:INHERIT Rules.Nobody;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Rules/Loose.srvscr", ":INHERIT Rules.Orphan;\n:PROCEDURE P;\n:ENDPROC;\n")
	s := NewSSLServer()
	s.workspaceIndex = wi
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	want := []CallGraphEdge{{From: orphan, To: "unresolved:class:rules.nobody", Kind: "Inherit", Target: "Rules.Nobody"}}
	if got := edgesOfKind(g.Edges, "Inherit"); !slices.Equal(got, want) {
		t.Errorf("Inherit edges = %+v, want %+v (none from a file that is not a class)", got, want)
	}
}

func TestCallGraphMethodEdges(t *testing.T) {
	// [spec feature.call_graph/A15] [spec feature.call_graph/A16] [spec feature.call_graph/A20]
	s, due, rush, planner := newClassGraphServer(t)
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	plan := procedureID(planner, "Plan")
	want := []CallGraphEdge{
		// Me: the class's own method.
		{From: procedureID(due, "DueDate"), To: procedureID(due, "Counts"), Kind: "Method", Target: "Me:Counts", Resolved: true},
		// A variable: the method its class inherits, then the one it overrides.
		{From: plan, To: procedureID(due, "DueDate"), Kind: "Method", Target: "oRule:DueDate", Resolved: true},
		{From: plan, To: procedureID(rush, "Counts"), Kind: "Method", Target: "oRule:Counts", Resolved: true},
		// Base: the parent's method. Me: a method only the parent declares.
		{From: procedureID(rush, "Counts"), To: procedureID(due, "Counts"), Kind: "Method", Target: "Base:Counts", Resolved: true},
		{From: procedureID(rush, "Counts"), To: procedureID(due, "DueDate"), Kind: "Method", Target: "Me:DueDate", Resolved: true},
	}
	// No edge for Me:IsProperty and oRule:AddProperty (no class declares
	// them), for oGiven (a parameter) or for oEither (not always created).
	if got := edgesOfKind(g.Edges, "Method"); !slices.Equal(got, want) {
		t.Errorf("Method edges = %+v, want %+v", got, want)
	}
	// The call site is receiver:Method.
	e := edgeTo(g.Edges, "oRule:DueDate")
	if e.Location.URI != planner || e.Location.Range != (protocol.Range{
		Start: protocol.Position{Line: 10, Character: 9},
		End:   protocol.Position{Line: 10, Character: 22},
	}) {
		t.Errorf("method call location = %+v", e.Location)
	}
	for _, n := range g.Nodes {
		if n.Kind == "unresolved" && n.Name != "Rules.Gone" {
			t.Errorf("unexpected unresolved node %+v", n)
		}
	}
}

func TestCallGraphClassEdgesInScope(t *testing.T) {
	// [spec feature.call_graph/A17]
	s, due, rush, planner := newClassGraphServer(t)
	one := 1
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: due}, Procedure: "DueDate", Depth: &one, Direction: "incoming",
	}, &g)

	var from []string
	for _, e := range g.Edges {
		if e.To == procedureID(due, "DueDate") {
			from = append(from, e.From)
		}
	}
	slices.Sort(from)
	want := []string{procedureID(planner, "Plan"), procedureID(rush, "Counts")}
	slices.Sort(want)
	if !slices.Equal(from, want) {
		t.Errorf("callers of DueDate = %v, want %v", from, want)
	}
	for _, id := range []string{due, rush, planner} {
		if nodeByID(g.Nodes, id) == nil {
			t.Errorf("missing the file node %s of a caller", id)
		}
	}
}

func TestCallGraphClassEdgesFromOpenBuffer(t *testing.T) {
	// [spec feature.call_graph/A18]
	s, due, rush, _ := newClassGraphServer(t)
	// The buffer no longer inherits, and calls a method that is still there.
	s.documents.SetDocument(rush, ":CLASS RushRule;\n:PROCEDURE Counts;\n\t:RETURN Me:Extra();\n:ENDPROC;\n:PROCEDURE Extra;\n:ENDPROC;\n", 2)
	s.documentVersion[rush] = 2

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: rush}, Direction: "outgoing"}, &g)
	if len(g.Edges) != 1 || g.Edges[0].Kind != "Method" || g.Edges[0].To != procedureID(rush, "Extra") || g.Edges[0].Location.Range.Start.Line != 2 {
		t.Errorf("edges from the open buffer = %+v", g.Edges)
	}
	if nodeByID(g.Nodes, due) != nil {
		t.Errorf("the buffer inherits nothing, yet %s is reached", due)
	}
}

func TestCallGraphInheritanceCycleEnds(t *testing.T) {
	// [spec feature.call_graph/A16]
	wi, dir := newResolverIndex(t)
	a := writeAndIndex(t, wi, dir, "Server Scripts/Rules/A.srvscr", ":CLASS A;\n:INHERIT Rules.B;\n:PROCEDURE Run;\n\tMe:Nowhere();\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Rules/B.srvscr", ":CLASS B;\n:INHERIT Rules.A;\n")
	s := NewSSLServer()
	s.workspaceIndex = wi
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: a}}, &g)
	if got := edgesOfKind(g.Edges, "Method"); len(got) != 0 {
		t.Errorf("Method edges = %+v, want none", got)
	}
	if got := edgesOfKind(g.Edges, "Inherit"); len(got) != 2 {
		t.Errorf("Inherit edges = %+v, want the two of the cycle", got)
	}
}

func TestCallGraphAmbiguousClass(t *testing.T) {
	// [spec feature.call_graph/A19]
	wi, dir := newResolverIndex(t)
	one := writeAndIndex(t, wi, dir, "one/Server Scripts/Rules/DueRule.srvscr", dueRuleClass)
	two := writeAndIndex(t, wi, dir, "two/Server Scripts/Rules/DueRule.srvscr", dueRuleClass)
	maker := writeAndIndex(t, wi, dir, "Server Scripts/Rules/Maker.srvscr", ":PROCEDURE Make;\n\to := CreateUdObject(\"Rules.DueRule\");\n\t:RETURN o:DueDate();\n:ENDPROC;\n")
	s := NewSSLServer()
	s.workspaceIndex = wi
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)

	from := procedureID(maker, "Make")
	wantCreates := []CallGraphEdge{
		{From: from, To: one, Kind: "CreateUdObject", Target: "Rules.DueRule", Resolved: true, Ambiguous: true},
		{From: from, To: two, Kind: "CreateUdObject", Target: "Rules.DueRule", Resolved: true, Ambiguous: true},
	}
	if got := edgesOfKind(g.Edges, "CreateUdObject"); !slices.Equal(got, wantCreates) {
		t.Errorf("CreateUdObject edges = %+v, want %+v", got, wantCreates)
	}
	var methods []CallGraphEdge
	for _, e := range edgesOfKind(g.Edges, "Method") {
		if e.From == from {
			methods = append(methods, e)
		}
	}
	wantMethods := []CallGraphEdge{
		{From: from, To: procedureID(one, "DueDate"), Kind: "Method", Target: "o:DueDate", Resolved: true, Ambiguous: true},
		{From: from, To: procedureID(two, "DueDate"), Kind: "Method", Target: "o:DueDate", Resolved: true, Ambiguous: true},
	}
	if !slices.Equal(methods, wantMethods) {
		t.Errorf("Method edges = %+v, want %+v", methods, wantMethods)
	}
}

// [spec feature.call_graph/A18] [spec feature.completion/A19]
// A class typed into a new file and not yet saved is a class: the file on
// disk is still empty, and only its buffer says :CLASS.
func TestUnsavedClassIsAClass(t *testing.T) {
	wi, dir := newResolverIndex(t)
	rule := writeAndIndex(t, wi, dir, "Server Scripts/Rules/NewRule.srvscr", "")
	const caller = ":PROCEDURE Make;\n\to := CreateUdObject(\"Rules.NewRule\");\n\t:RETURN o:Check(1);\n:ENDPROC;\n"
	maker := writeAndIndex(t, wi, dir, "Server Scripts/Rules/Maker.srvscr", caller)
	s := NewSSLServer()
	s.workspaceIndex = wi
	const typed = ":CLASS NewRule;\n:PROCEDURE Check;\n\t:PARAMETERS n;\n\t:RETURN n;\n:ENDPROC;\n"
	openDocument(s, rule, typed)
	openDocument(s, maker, caller)

	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: maker}, Direction: "outgoing"}, &g)
	if got := edgesOfKind(g.Edges, "Method"); len(got) != 1 || got[0].To != procedureID(rule, "Check") {
		t.Errorf("method edges = %+v, want one to the unsaved Check", got)
	}
	def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: placeOf(maker, caller, strings.Index(caller, "Check")+1)})
	if loc, ok := def.(protocol.Location); !ok || loc.URI != rule || loc.Range.Start.Line != 1 {
		t.Errorf("definition of o:Check = %+v, want the header in the buffer", def)
	}
	hover, _ := s.handleHover(nopContext, &protocol.HoverParams{TextDocumentPositionParams: placeOf(maker, caller, strings.Index(caller, "Check")+1)})
	if hover == nil {
		t.Error("no hover on o:Check")
	}
	wantLabels(t, "after o:", completeAfter(t, s, maker, "o:", true), "Check")
}
