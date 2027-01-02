package server

import (
	"encoding/json"
	"os"
	"path/filepath"
	"slices"
	"strings"
	"testing"
	"time"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

func TestMultiRootWorkspace_IndexNavigationRenameAndNestedDotRoot(t *testing.T) {
	base := t.TempDir()
	rootA := filepath.Join(base, "rootA")
	rootB := filepath.Join(base, "rootB")
	dotRoot := filepath.Join(rootA, ".worktree")
	dotDotDir := filepath.Join(rootA, "..backup")
	for _, d := range []string{
		filepath.Join(rootA, "Server Scripts", "Orders"),
		filepath.Join(rootB, "Server Scripts", "Shared"),
		filepath.Join(dotRoot, "Server Scripts", "Extra"),
		dotDotDir,
	} {
		if err := os.MkdirAll(d, 0o755); err != nil {
			t.Fatal(err)
		}
	}

	orderPath := filepath.Join(rootA, "Server Scripts", "Orders", "Calc.srvscr")
	commonPath := filepath.Join(rootB, "Server Scripts", "Shared", "Math.srvscr")
	nestedPath := filepath.Join(dotRoot, "Server Scripts", "Extra", "Nested.srvscr")
	hiddenPath := filepath.Join(dotDotDir, "Hidden.srvscr")

	orderText := ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Shared.Math.RoundVal\", {1});\n:ENDPROC;\n"
	commonText := ":PROCEDURE RoundVal;\n\t:PARAMETERS nX;\n\t:RETURN nX;\n:ENDPROC;\n"
	nestedText := ":PROCEDURE FromNestedDotRoot;\n:ENDPROC;\n"
	hiddenText := ":PROCEDURE HiddenDotDot;\n:ENDPROC;\n"
	for p, txt := range map[string]string{
		orderPath:  orderText,
		commonPath: commonText,
		nestedPath: nestedText,
		hiddenPath: hiddenText,
	} {
		if err := os.WriteFile(p, []byte(txt), 0o644); err != nil {
			t.Fatal(err)
		}
	}

	s := NewSSLServer()
	_, err := s.handleInitialize(nopContext, &protocol.InitializeParams{
		WorkspaceFolders: []protocol.WorkspaceFolder{
			{URI: pathToURI(rootA), Name: "rootA"},
			{URI: pathToURI(rootB), Name: "rootB"},
			{URI: pathToURI(dotRoot), Name: "dotRoot"},
			{URI: pathToURI(rootA), Name: "dupRootA"}, // duplicate ignored
			{URI: "", Name: "empty"},                  // empty ignored
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	if len(s.rootURIs) != 3 {
		t.Fatalf("expected 3 deduplicated rootURIs, got %d: %v", len(s.rootURIs), s.rootURIs)
	}

	wi := NewWorkspaceIndex(s.rootURIs)
	s.workspaceIndex = wi
	wi.StartBackgroundIndex()
	deadline := time.Now().Add(5 * time.Second)
	for wi.IsIndexing() && time.Now().Before(deadline) {
		time.Sleep(10 * time.Millisecond)
	}
	if wi.IsIndexing() {
		t.Fatal("multi-root workspace index did not finish in time")
	}

	// `..backup` inside rootA must be treated as a hidden dot-directory, while
	// `.worktree` (explicitly listed as root 3) must be indexable.
	if !wi.InHiddenDir(pathToURI(hiddenPath)) {
		t.Error("..backup inside rootA should be in hidden dir")
	}
	if wi.Indexable(pathToURI(hiddenPath)) {
		t.Error("..backup file should not be indexable")
	}
	if wi.InHiddenDir(pathToURI(nestedPath)) {
		t.Error("file directly inside explicit dot-dir root should not be hidden")
	}
	if !wi.Indexable(pathToURI(nestedPath)) {
		t.Error("file inside explicit dot-dir root should be indexable")
	}
	if rel := wi.RelativePath(pathToURI(nestedPath)); rel != "Server Scripts/Extra/Nested.srvscr" {
		t.Errorf("RelativePath(nested) = %q, want deepest root relative path", rel)
	}

	// Workspace symbols cover all three roots and exclude ..backup.
	syms, err := s.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: ""})
	if err != nil {
		t.Fatal(err)
	}
	got := map[string]bool{}
	for _, sym := range syms {
		got[sym.Name] = true
	}
	for _, want := range []string{"Run", "RoundVal", "FromNestedDotRoot"} {
		if !got[want] {
			t.Errorf("missing multi-root symbol %q in %+v", want, got)
		}
	}
	if got["HiddenDotDot"] {
		t.Error("..backup symbol leaked into workspace/symbol")
	}

	// Cross-root definition from rootA -> rootB.
	orderURI := pathToURI(orderPath)
	commonURI := pathToURI(commonPath)
	openDocument(s, orderURI, orderText)
	openDocument(s, commonURI, commonText)
	def, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: orderURI},
			Position:     protocol.Position{Line: 1, Character: uint32(strings.Index(strings.Split(orderText, "\n")[1], "RoundVal") + 2)},
		},
	})
	if err != nil {
		t.Fatal(err)
	}
	switch v := def.(type) {
	case protocol.Location:
		if v.URI != commonURI {
			t.Fatalf("cross-root definition = %+v, want %s", v, commonURI)
		}
	case []protocol.Location:
		if len(v) != 1 || v[0].URI != commonURI {
			t.Fatalf("cross-root definition = %+v, want %s", v, commonURI)
		}
	default:
		t.Fatalf("cross-root definition = %#v, want %s", def, commonURI)
	}
}

func TestCustomRequests_RejectNullAndMissingTextDocument(t *testing.T) {
	s := NewSSLServer()
	s.handler.SetInitialized(true)
	w := NewWrapperHandler(&s.handler, s)

	for _, method := range []string{MethodSyntaxTree, MethodLexicalTokens} {
		for _, payload := range []string{`null`, `{}`, `{"textDocument":{}}`, `{"textDocument":{"uri":""}}`} {
			_, validMethod, validParams, err := w.Handle(&glsp.Context{
				Method: method,
				Params: json.RawMessage(payload),
			})
			if !validMethod || validParams || err == nil {
				t.Errorf("%s(%s): got (%v, %v, %v), want invalid params error", method, payload, validMethod, validParams, err)
			}
		}
	}
}

func TestServerHardening_CompletionHoverInlaySymbolsCallGraphRename(t *testing.T) {
	// 1. Unopened URI completion returns nil.
	s := NewSSLServer()
	if res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: "file:///unopened.ssl"},
			Position:     protocol.Position{Line: 0, Character: 0},
		},
	}); err != nil || res != nil {
		t.Fatalf("unopened completion = (%v, %v), want (nil, nil)", res, err)
	}

	// 2. Mid-member after string/constructor, comment after Me:, next-line :PROCEDURE, o:DoProc("")
	clsURI := "file:///cls.ssl"
	clsText := ":CLASS Counter;\n:PROCEDURE Bump;\n:ENDPROC;\n:PROCEDURE Run;\n\t:DECLARE s;\n\ts := \"abc\":Subject;\n\tMe: /* note; Bu\n\to:DoProc(\"\");\n:ENDPROC;\n"
	openDocument(s, clsURI, clsText)
	// Inside "abc":Su|bject (line 5, col 14) -> empty
	if res, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: clsURI},
			Position:     protocol.Position{Line: 5, Character: 14},
		},
	}); len(res.([]protocol.CompletionItem)) != 0 {
		t.Fatalf(`"abc":Su|bject returned %d items, want 0`, len(res.([]protocol.CompletionItem)))
	}
	// Me: /* note; Bu| (line 6, col 16) -> offers Bump (class member, not 450 SSL items)
	meRes, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: clsURI},
			Position:     protocol.Position{Line: 6, Character: 16},
		},
	})
	meItems := meRes.([]protocol.CompletionItem)
	if len(meItems) == 0 || len(meItems) > 20 || meItems[0].Label != "Bump" {
		t.Fatalf("Me: /* note; Bu| got %d items (first=%+v), want class members including Bump", len(meItems), meItems)
	}
	// o:DoProc("|") -> empty (member call, not dispatch)
	if res, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: clsURI},
			Position:     protocol.Position{Line: 7, Character: 11},
		},
	}); len(res.([]protocol.CompletionItem)) != 0 {
		t.Fatalf("o:DoProc(\"\") offered %d dispatch items, want 0", len(res.([]protocol.CompletionItem)))
	}

	// Next-line :PROCEDURE\nSh|ow; -> empty
	nlURI := "file:///nl.ssl"
	openDocument(s, nlURI, ":PROCEDURE\nShow;\n:ENDPROC;\n")
	if res, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: nlURI},
			Position:     protocol.Position{Line: 1, Character: 2},
		},
	}); len(res.([]protocol.CompletionItem)) != 0 {
		t.Fatalf(":PROCEDURE\\nSh|ow; returned %d items, want 0", len(res.([]protocol.CompletionItem)))
	}

	// 3. SQL-mode data source: inlay hints & class navigation work in SSL :PARAMETERS
	// header defaults while SQL body and `--` comments emit nothing.
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	ruleURI := writeAndIndex(t, wi, dir, "Server Scripts/Rules/DueRule.srvscr", ":CLASS DueRule;\n:PROCEDURE Check;\n:RETURN 1;\n:ENDPROC;\n")
	dsText := ":DSN := LIMS;\n:PARAMETERS sCode := Left(\"ABC\", 2), oRule := CreateUdObject(\"Rules.DueRule\");\n-- CreateUdObject('Rules.DueRule') ExecFunction('Rules.DueRule.Check')\nSELECT Left(NAME, 2) FROM ORDERS WHERE CODE = @sCode\n"
	dsURI := writeAndIndex(t, wi, dir, "Data Sources/Q/Orders.ds", dsText)
	openDocument(s, dsURI, dsText)

	hints, err := s.handleInlayHint(nopContext, &InlayHintParams{
		TextDocument: TextDocumentIdentifier{URI: dsURI},
		Range:        InlayHintRange{Start: InlayHintPosition{Line: 0}, End: InlayHintPosition{Line: 4}},
	})
	if err != nil {
		t.Fatalf("SQL data source inlay hints error: %v", err)
	}
	sawHeaderHint := false
	for _, h := range hints {
		if h.Position.Line == 1 {
			sawHeaderHint = true
		} else {
			t.Fatalf("SQL data source leaked inlay hint outside SSL header: %+v", h)
		}
	}
	if !sawHeaderHint {
		t.Fatalf("SQL data source missed inlay hints on :PARAMETERS header default Left(\"ABC\", 2): %+v", hints)
	}
	// Class definition works on CreateUdObject("Rules.DueRule") in the SSL header...
	hdrDef, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: dsURI},
			Position:     protocol.Position{Line: 1, Character: 65},
		},
	})
	if err != nil || hdrDef == nil {
		t.Fatalf("SQL data source header CreateUdObject missed definition: %+v (err=%v)", hdrDef, err)
	}
	_ = ruleURI
	// ...and stays nil in the SQL `--` comment below the header.
	hov, err := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: dsURI},
			Position:     protocol.Position{Line: 2, Character: 22}, // inside 'Rules.DueRule'
		},
	})
	if err != nil || hov != nil {
		t.Fatalf("SQL data source -- comment leaked class hover: %+v", hov)
	}
	def, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: dsURI},
			Position:     protocol.Position{Line: 2, Character: 22},
		},
	})
	if err != nil || def != nil {
		t.Fatalf("SQL data source -- comment leaked class definition: %+v", def)
	}

	// 4. Real endpoint file (`/*\n * Endpoint: /api/orders\n;`): bare Request and
	// code-block Request hover as SSLRequest ambient, while code-block parameter,
	// member access oOther:Request, and :LABEL Request do not.
	epURI := "file:///ep_test.ssl"
	epText := "/*\n * Endpoint: /api/orders\n;\n:PROCEDURE Handle;\n\t:DECLARE oOther, fn, x;\n\tx := Request;\n\tfn := {|y| Request:QueryString};\n\tfn := {|Request| Request + 1};\n\tx := oOther:Request;\n:LABEL Request;\n:ENDPROC;\n"
	openDocument(s, epURI, epText)
	// Positive: bare Request (line 5, char 7) -> SSLRequest ambient
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: epURI},
			Position:     protocol.Position{Line: 5, Character: 7},
		},
	}); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Request") {
		t.Fatalf("bare Request in endpoint file did not hover as ambient: %+v", h)
	}
	// Positive: Request inside code block (line 6, char 14) -> SSLRequest ambient
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: epURI},
			Position:     protocol.Position{Line: 6, Character: 14},
		},
	}); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Request") {
		t.Fatalf("code-block Request in endpoint file did not hover as ambient: %+v", h)
	}
	// Shadowed by code-block parameter (line 7, char 19) -> parameter hover, NOT SSLRequest ambient
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: epURI},
			Position:     protocol.Position{Line: 7, Character: 19},
		},
	}); h != nil && strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
		t.Fatalf("code-block parameter Request falsely hovered as SSLRequest ambient: %+v", h)
	}
	// oOther:Request -> nil (not endpoint ambient)
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: epURI},
			Position:     protocol.Position{Line: 8, Character: 15},
		},
	}); h != nil {
		t.Fatalf("oOther:Request falsely hovered as endpoint ambient: %+v", h)
	}
	// :LABEL Request -> nil
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: epURI},
			Position:     protocol.Position{Line: 9, Character: 9},
		},
	}); h != nil {
		t.Fatalf(":LABEL Request falsely hovered as endpoint ambient: %+v", h)
	}

	// 5. SQL data-source rename checks IsValidNewName before DataSourceNameTaken.
	dsRenURI := "file:///ren.ds"
	dsRenText := ":PARAMETERS sId := \"\";\nSELECT @sId, @Me FROM T\n"
	openDocument(s, dsRenURI, dsRenText)
	_, renErr := s.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: dsRenURI},
			Position:     protocol.Position{Line: 0, Character: 13},
		},
		NewName: "Me",
	})
	if renErr == nil || !strings.Contains(renErr.Error(), "not a name rename gives") {
		t.Fatalf("SQL DS rename sId->Me error = %v, want 'not a name rename gives'", renErr)
	}

	// 6. Single-line SQL data source (`:PARAMETERS nLab := 1; SELECT @nLab`) must not
	// treat cursor inside its SSL header as SQL completion.
	oneLineDSURI := "file:///oneline.ds"
	openDocument(s, oneLineDSURI, ":PARAMETERS nLab := 1; SELECT @nLab FROM T\n")
	if hdrRes, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: oneLineDSURI},
			Position:     protocol.Position{Line: 0, Character: 14},
		},
	}); err != nil {
		t.Fatalf("single-line SQL DS header completion error: %v", err)
	} else if items, ok := hdrRes.([]protocol.CompletionItem); !ok || len(items) == 0 {
		t.Fatalf("single-line SQL DS header cursor returned no SSL completions (likely misclassified as SQL body): %+v", hdrRes)
	} else {
		for _, it := range items {
			if it.Label == "@nLab" {
				t.Fatalf("single-line SQL DS header cursor falsely offered SQL @nLab completion: %+v", items)
			}
		}
	}
	sqlRes, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: oneLineDSURI},
			Position:     protocol.Position{Line: 0, Character: 31},
		},
	})
	if err != nil {
		t.Fatalf("single-line SQL DS body completion error: %v", err)
	}
	foundSQLParam := false
	if items, ok := sqlRes.([]protocol.CompletionItem); ok {
		for _, it := range items {
			if it.Label == "nLab" {
				foundSQLParam = true
			}
		}
	}
	if !foundSQLParam {
		t.Fatalf("single-line SQL DS body cursor missed nLab SQL completion: %+v", sqlRes)
	}

	// 7. 1-part DoProc("Helper") inside a procedure that declares a local variable
	// also named Helper still finds cross-file references to the procedure.
	wi2, dir2 := newResolverIndex(t)
	s2 := NewSSLServer()
	s2.workspaceIndex = wi2
	modText := ":PROCEDURE Caller;\n\t:DECLARE Helper;\n\tHelper := 1;\n\tDoProc(\"Helper\");\n:ENDPROC;\n:PROCEDURE Helper;\n:ENDPROC;\n"
	modURI := writeAndIndex(t, wi2, dir2, "Server Scripts/Cat/Mod.srvscr", modText)
	writeAndIndex(t, wi2, dir2, "Server Scripts/Cat/Other.srvscr", "ExecFunction(\"Cat.Mod.Helper\");\n")
	openDocument(s2, modURI, modText)
	refs, err := s2.handleReferences(nopContext, &protocol.ReferenceParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: modURI},
			Position:     protocol.Position{Line: 3, Character: 10}, // inside DoProc("Helper")
		},
		Context: protocol.ReferenceContext{IncludeDeclaration: true},
	})
	if err != nil {
		t.Fatalf("handleReferences on shadowed DoProc: %v", err)
	}
	sawOther := false
	for _, loc := range refs {
		if strings.HasSuffix(loc.URI, "Other.srvscr") {
			sawOther = true
		}
	}
	if !sawOther {
		t.Fatalf("handleReferences on 1-part DoProc(\"Helper\") shadowed by local missed cross-file caller: %+v", refs)
	}
}

func TestServerHardening_WorkspaceSymbolsBOMInlineDeletedAndCallGraphCycles(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	wi.onChange = func() { s.inputsEpoch.Add(1) }
	s.workspaceIndex = wi

	// Closed BOM file with client keeping marks: workspace/symbol shifts line 0 like definition.
	bomPath := filepath.Join(dir, "Server Scripts", "Core", "BomTarget.srvscr")
	if err := os.MkdirAll(filepath.Dir(bomPath), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(bomPath, []byte("\ufeff:PROCEDURE BomTargetProc;\n:ENDPROC;\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	bomURI := pathToURI(bomPath)
	wi.IndexFile(bomURI)

	// Open a BOM caller so ClientKeepsMarks() is true.
	callerURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Caller.srvscr", "\ufeff:DECLARE x;\n")
	openDocument(s, callerURI, "\ufeff:DECLARE x;\n")

	syms, err := s.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "BomTargetProc"})
	if err != nil || len(syms) != 1 {
		t.Fatalf("workspace/symbol BomTargetProc = %+v (err=%v)", syms, err)
	}
	// With leading BOM kept by client, `:PROCEDURE ` is 11 chars + 1 BOM = 12.
	if syms[0].Location.Range.Start.Character != 12 {
		t.Fatalf("closed BOM workspace/symbol start char = %d, want 12", syms[0].Location.Range.Start.Character)
	}

	// Open file with :BEGININLINECODE procedure must not expose it in workspace/symbol.
	inlURI := "file:///inl.ssl"
	openDocument(s, inlURI, ":BEGININLINECODE B;\n:PROCEDURE FakeInlineProc;\n:ENDPROC;\n:ENDINLINECODE;\n")
	inlSyms, _ := s.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "FakeInlineProc"})
	if len(inlSyms) != 0 {
		t.Fatalf("open :BEGININLINECODE procedure leaked into workspace/symbol: %+v", inlSyms)
	}

	// File deleted on disk while open is removed from index when closed/re-indexed.
	tmpURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/TempDel.srvscr", ":PROCEDURE GoneSoon;\n:ENDPROC;\n")
	openDocument(s, tmpURI, ":PROCEDURE GoneSoon;\n:ENDPROC;\n")
	if err := os.Remove(uriToPath(tmpURI)); err != nil {
		t.Fatal(err)
	}
	s.documents.RemoveDocument(tmpURI)
	wi.IndexFile(tmpURI)
	delSyms, _ := s.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "GoneSoon"})
	if len(delSyms) != 0 {
		t.Fatalf("deleted file left stale symbol in index: %+v", delSyms)
	}

	// Cyclic class inheritance: Base:Foo() must not draw a self-edge.
	loopA := writeAndIndex(t, wi, dir, "Server Scripts/Rules/LoopA.srvscr", ":CLASS LoopA;\n:INHERIT Rules.LoopB;\n:PROCEDURE Foo;\n\tBase:Foo();\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Rules/LoopB.srvscr", ":CLASS LoopB;\n:INHERIT Rules.LoopA;\n")
	cg, err := s.handleCallGraph(&CallGraphParams{})
	if err != nil {
		t.Fatal(err)
	}
	for _, e := range cg.Edges {
		if e.Kind == EdgeMethod && e.From == procedureID(loopA, "Foo") && e.To == procedureID(loopA, "Foo") {
			t.Fatalf("Base:Foo() in cyclic class drew self-edge: %+v", e)
		}
	}

	// 1-part ExecFunction("MissingScript") in two files shares one workspace-wide unresolved node.
	writeAndIndex(t, wi, dir, "Server Scripts/Core/A1.srvscr", ":PROCEDURE P1;\n\tExecFunction(\"MissingOnePart\");\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Core/A2.srvscr", ":PROCEDURE P2;\n\tExecFunction(\"MissingOnePart\");\n:ENDPROC;\n")
	cg2, err := s.handleCallGraph(&CallGraphParams{})
	if err != nil {
		t.Fatal(err)
	}
	unresCount := 0
	for _, n := range cg2.Nodes {
		if n.Kind == GraphUnresolved && n.Name == "MissingOnePart" {
			unresCount++
		}
	}
	if unresCount != 1 {
		t.Fatalf("expected 1 shared workspace-wide unresolved node for 1-part ExecFunction, got %d", unresCount)
	}

	// Stale call-graph cache when workspaceIndex == nil across didClose + didOpen at same version.
	sNoIdx := NewSSLServer()
	u := "file:///standalone.ssl"
	_ = sNoIdx.handleDidOpen(nopContext, &protocol.DidOpenTextDocumentParams{
		TextDocument: protocol.TextDocumentItem{URI: u, Version: 1, Text: "DoProc(\"OldProc\");\n"},
	})
	g1, _ := sNoIdx.handleCallGraph(&CallGraphParams{})
	_ = sNoIdx.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: u},
	})
	_ = sNoIdx.handleDidOpen(nopContext, &protocol.DidOpenTextDocumentParams{
		TextDocument: protocol.TextDocumentItem{URI: u, Version: 1, Text: "DoProc(\"NewProc\");\n"},
	})
	g2, _ := sNoIdx.handleCallGraph(&CallGraphParams{})
	hasNew := false
	for _, n := range g2.Nodes {
		if n.Name == "NewProc" {
			hasNew = true
		}
	}
	if len(g1.Nodes) == 0 || !hasNew {
		t.Fatalf("callGraph cache stayed stale after didClose+didOpen at same version: %+v", g2.Nodes)
	}
}

func TestServerHardening_EmptyIncludedFileRenameAndHoverOverlayAndDSByProcName(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	wi.onChange = func() { s.inputsEpoch.Add(1) }
	s.workspaceIndex = wi

	// 1. 0-byte included file must not cause false variable-rename refusal.
	writeAndIndex(t, wi, dir, "Server Scripts/Core/EmptyInc.srvscr", "")
	mainText := ":INCLUDE Core.EmptyInc;\n:DECLARE nVal;\nnVal := 1;\nDoProc(\"Use\", {{|x| x + nVal}});\n:PROCEDURE Use;\n\t:PARAMETERS fn;\n\t:RETURN Eval(fn, 1);\n:ENDPROC;\n"
	mainURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/MainEmpty.srvscr", mainText)
	openDocument(s, mainURI, mainText)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainURI},
			Position:     protocol.Position{Line: 1, Character: 10},
		},
		NewName: "nCount",
	})
	if err != nil || edit == nil {
		t.Fatalf("0-byte included file falsely blocked variable rename: edit=%+v err=%v", edit, err)
	}

	// 2. SSL data source procedure must not break script workspace-unique fallback.
	scriptURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/MathOnly.srvscr", ":PROCEDURE TrulyUniqueProc;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Data Sources/Q/Report.ds", ":PARAMETERS nA := 1;\n:RETURN DoProc(\"TrulyUniqueProc\");\n:PROCEDURE TrulyUniqueProc;\n:RETURN 2;\n:ENDPROC;\n")
	res := wi.ResolveDispatchTarget("UnknownCat.UnknownScript.TrulyUniqueProc")
	if len(res) != 1 || res[0].URI != scriptURI {
		t.Fatalf("DS procedure broke script workspace-unique fallback: %+v", res)
	}

	// 3. Duplicate candidates from two scripts including the same helper collapse to one.
	sharedURI := writeAndIndex(t, wi, dir, "Server Scripts/Shared/Helper.srvscr", ":PROCEDURE SharedAdd;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Orders/Common.srvscr", ":INCLUDE Shared.Helper;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Lab/Common.srvscr", ":INCLUDE Shared.Helper;\n")
	dedupRes := wi.ResolveDispatchTarget("Common.SharedAdd")
	if len(dedupRes) != 1 || dedupRes[0].URI != sharedURI {
		t.Fatalf("duplicate include candidates not collapsed: %+v", dedupRes)
	}

	// 4. dispatchHoverMarkdown overlays unsaved open deletions (agrees with definition).
	hA := writeAndIndex(t, wi, dir, "Server Scripts/A/Helpers.srvscr", ":PROCEDURE LiveDel;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/B/Helpers.srvscr", ":PROCEDURE LiveDel;\n:RETURN 2;\n:ENDPROC;\n")
	openDocument(s, hA, "/* deleted LiveDel in buffer;\n")
	md := (liveResolver{s}).dispatchHoverMarkdown("Helpers.LiveDel")
	if !strings.Contains(md, "LiveDel") || strings.Contains(md, "other match") {
		t.Fatalf("dispatchHoverMarkdown failed to overlay deleted open proc: %q", md)
	}
}

func TestPass2ServerHardening_InlineCodeCallGraphParamsBareCRAndMultiBOM(t *testing.T) {
	// 1. ssl/callGraph rejects null params, invalid direction, and negative depth.
	s := NewSSLServer()
	s.handler.SetInitialized(true)
	w := NewWrapperHandler(&s.handler, s)
	for _, bad := range []string{"null", `{"direction":"sideways"}`, `{"depth":-1}`} {
		ctx := &glsp.Context{Method: MethodCallGraph, Params: json.RawMessage(bad)}
		if _, _, _, err := w.Handle(ctx); err == nil {
			t.Errorf("ssl/callGraph(%s) expected error, got nil", bad)
		}
	}

	// 2. Procedure rename must NOT edit ExecFunction or DoProc inside :BEGININLINECODE.
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	mathSrc := ":PROCEDURE Combine;\n\t:PARAMETERS nA, nB;\n\t:RETURN nA + nB;\n:ENDPROC;\n"
	mathURI := writeAndIndex(t, wi, dir, "Server Scripts/Shared/Math.srvscr", mathSrc)
	callerSrc := ":PROCEDURE Run;\n\t:DECLARE s;\n\ts := GetInlineCode(\"Block1\");\n:ENDPROC;\n:BEGININLINECODE Block1;\nExecFunction(\"Shared.Math.Combine\", {9, 9});\nDoProc(\"Run\");\n:ENDINLINECODE;\n"
	callerURI := writeAndIndex(t, wi, dir, "Server Scripts/Orders/Caller.srvscr", callerSrc)
	openDocument(s, mathURI, mathSrc)
	openDocument(s, callerURI, callerSrc)

	edit, err := s.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mathURI},
			Position:     protocol.Position{Line: 0, Character: 12},
		},
		NewName: "SumTwo",
	})
	if err != nil || edit == nil {
		t.Fatalf("rename Combine failed: edit=%+v err=%v", edit, err)
	}
	if len(edit.Changes[protocol.DocumentUri(callerURI)]) != 0 {
		t.Fatalf("procedure rename corrupted :BEGININLINECODE body in Caller.srvscr: %+v", edit.Changes[protocol.DocumentUri(callerURI)])
	}
	// Same-file rename of Run must not edit DoProc("Run") inside :BEGININLINECODE.
	runEdit, err := s.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: callerURI},
			Position:     protocol.Position{Line: 0, Character: 12},
		},
		NewName: "Run2",
	})
	if err != nil || runEdit == nil || len(runEdit.Changes[protocol.DocumentUri(callerURI)]) != 1 {
		t.Fatalf("same-file procedure rename edited :BEGININLINECODE DoProc: %+v (err=%v)", runEdit, err)
	}

	// 3. Hover and completion inside :BEGININLINECODE return nil / empty.
	inlURI := "file:///inl_hc.ssl"
	openDocument(s, inlURI, ":BEGININLINECODE Notes;\nLeft(\"a\", 1);\n:ENDINLINECODE;\n")
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: inlURI},
			Position:     protocol.Position{Line: 1, Character: 2},
		},
	}); h != nil {
		t.Fatalf("hover leaked inside :BEGININLINECODE: %+v", h)
	}
	if comp, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: inlURI},
			Position:     protocol.Position{Line: 1, Character: 2},
		},
	}); len(comp.([]protocol.CompletionItem)) != 0 {
		t.Fatalf("completion leaked inside :BEGININLINECODE: %d items", len(comp.([]protocol.CompletionItem)))
	}

	// 4. Bare-CR multi-line code actions preserve \r line endings, and bare-CR
	// unterminated string returns nil from formatting (leaves text untouched).
	crURI := "file:///cr_ca.ssl"
	openDocument(s, crURI, ":PROCEDURE P;\r\t:if .T.;\r\t\t:BEGINCASE;\r\t\t:CASE .T.;\r\t\t\tx := 1;\r\t\t:ENDCASE;\r\t:ENDIF;\r:ENDPROC;\r")
	caRes, err := s.handleCodeAction(nopContext, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: crURI},
		Range:        protocol.Range{Start: protocol.Position{Line: 1}, End: protocol.Position{Line: 4}},
		Context:      protocol.CodeActionContext{Only: []protocol.CodeActionKind{protocol.CodeActionKindQuickFix}},
	})
	if err != nil {
		t.Fatalf("bare-CR codeAction error: %v", err)
	}
	sawMultilineCR := false
	for _, a := range caRes.([]protocol.CodeAction) {
		if a.Edit == nil {
			continue
		}
		for _, ed := range a.Edit.Changes[protocol.DocumentUri(crURI)] {
			if strings.Contains(ed.NewText, "\n") {
				t.Fatalf("bare-CR code action %q inserted LF: %q", a.Title, ed.NewText)
			}
			if strings.Contains(ed.NewText, "\r") {
				sawMultilineCR = true
			}
		}
	}
	if !sawMultilineCR {
		t.Fatal("expected at least one multi-line bare-CR code action")
	}

	untermCRURI := "file:///unterm_cr.ssl"
	openDocument(s, untermCRURI, "x := 1;\rs := \"unterminated")
	if fmts, err := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: untermCRURI},
	}); err != nil || len(fmts) != 0 {
		t.Fatalf("bare-CR unterminated string formatting returned %+v (err=%v), want nil/empty", fmts, err)
	}

	// 5. Leading BOM + space + BOM preserves both BOMs on LSP formatting.
	bomURI := "file:///bom_gap.ssl"
	openDocument(s, bomURI, "\ufeff \ufeff:DECLARE x;\nx:=1;\n")
	bomEdits, err := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: bomURI},
	})
	if err != nil || len(bomEdits) != 1 || bomEdits[0].Range.Start.Character != 3 {
		t.Fatalf("LSP formatting on BOM+space+BOM shifted edit start past 3: %+v (err=%v)", bomEdits, err)
	}

	// 6. Leading BOM + newline + BOM preserves both BOMs on LSP formatting (and is idempotent).
	bomNLURI := "file:///bom_nl.ssl"
	bomNLText := "\ufeff\n\ufeff:DECLARE x;\nx:=1;\n"
	openDocument(s, bomNLURI, bomNLText)
	bomNLEdits, err := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: bomNLURI},
	})
	if err != nil || len(bomNLEdits) != 1 || !strings.HasPrefix(bomNLEdits[0].NewText, "\n\ufeff:DECLARE x;") {
		t.Fatalf("LSP formatting on BOM+newline+BOM lost second BOM: %+v (err=%v)", bomNLEdits, err)
	}
	openDocument(s, bomNLURI, "\ufeff"+bomNLEdits[0].NewText)
	if secondEdits, err := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: bomNLURI},
	}); err != nil || len(secondEdits) != 0 {
		t.Fatalf("LSP formatting on BOM+newline+BOM not idempotent: %+v (err=%v)", secondEdits, err)
	}

	// 7. Closed multi-BOM (\ufeff\ufeff) file cross-file rename & workspace/symbol align accurately
	// under both ClientKeepsMarks == false and ClientKeepsMarks == true.
	for _, keepsMarks := range []bool{false, true} {
		sBom := NewSSLServer()
		wiBom, dirBom := newResolverIndex(t)
		sBom.workspaceIndex = wiBom
		calleeSrc := ":PROCEDURE Target;\n\t:RETURN 1;\n:ENDPROC;\n"
		calleeURI := writeAndIndex(t, wiBom, dirBom, "Server Scripts/Shared/Callee.srvscr", calleeSrc)
		callerDisk := "\ufeff\ufeffx := ExecFunction(\"Shared.Callee.Target\");\n"
		callerPath := filepath.Join(dirBom, "Server Scripts", "Orders", "Bom2Caller.srvscr")
		if err := os.MkdirAll(filepath.Dir(callerPath), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(callerPath, []byte(callerDisk), 0o644); err != nil {
			t.Fatal(err)
		}
		bomCallerURI := pathToURI(callerPath)
		wiBom.IndexFile(bomCallerURI)
		if keepsMarks {
			openDocument(sBom, calleeURI, "\ufeff"+calleeSrc)
		} else {
			openDocument(sBom, calleeURI, calleeSrc)
		}
		targetCol := uint32(12)
		if keepsMarks {
			targetCol = 13
		}
		ren, err := sBom.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: calleeURI},
				Position:     protocol.Position{Line: 0, Character: targetCol},
			},
			NewName: "NewTarget",
		})
		if err != nil || ren == nil {
			t.Fatalf("keepsMarks=%v rename failed: ren=%+v err=%v", keepsMarks, ren, err)
		}
		edits := ren.Changes[protocol.DocumentUri(bomCallerURI)]
		if len(edits) != 1 {
			t.Fatalf("keepsMarks=%v expected 1 edit on Bom2Caller, got %+v", keepsMarks, edits)
		}
		clientView := strings.TrimPrefix(callerDisk, "\ufeff")
		if keepsMarks {
			clientView = callerDisk
		}
		runes := []rune(clientView)
		applied := string(runes[:edits[0].Range.Start.Character]) + edits[0].NewText + string(runes[edits[0].Range.End.Character:])
		wantSuffix := "x := ExecFunction(\"Shared.Callee.NewTarget\");\n"
		if !strings.HasSuffix(applied, wantSuffix) {
			t.Fatalf("keepsMarks=%v closed multi-BOM rename corrupted text: got %q", keepsMarks, applied)
		}
	}

	// 8. One-line :BEGININLINECODE procedures must NOT leak through closed/open :INCLUDE
	// duplicate_procedure, workspace/symbol, or ssl/callGraph.
	wiInl, dirInl := newResolverIndex(t)
	sInl := NewSSLServer()
	sInl.workspaceIndex = wiInl
	incSrc := ":BEGININLINECODE I1;:PROCEDURE HiddenOneLine;:ENDPROC;:ENDINLINECODE;\n:PROCEDURE RealClosed;\n\t:RETURN 1;\n:ENDPROC;\n"
	incURI := writeAndIndex(t, wiInl, dirInl, "Server Scripts/ClosedInline/OneLineInline.srvscr", incSrc)
	useSrc := ":INCLUDE ClosedInline.OneLineInline;\n:PROCEDURE HiddenOneLine;\n\t:RETURN 2;\n:ENDPROC;\n"
	useURI := writeAndIndex(t, wiInl, dirInl, "Server Scripts/ClosedInline/UseOneLine.srvscr", useSrc)
	// Check closed file in workspace/symbol
	wsSyms, _ := sInl.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "HiddenOneLine"})
	for _, sym := range wsSyms {
		if sym.Location.URI == incURI {
			t.Fatalf("closed one-line :BEGININLINECODE leaked into workspace/symbol: %+v", sym)
		}
	}
	// Check closed AND open included file for false duplicate_procedure in
	// UseOneLine, each on a server of its own: openDocument skips didOpen, so
	// on one server the second answer is the first one's, from the cache.
	for _, openInc := range []bool{false, true} {
		sInl := NewSSLServer()
		sInl.workspaceIndex = wiInl
		if openInc {
			openDocument(sInl, incURI, incSrc)
		}
		openDocument(sInl, useURI, useSrc)
		_, _, diags, _, _ := sInl.computeDiagnostics(useURI)
		for _, d := range diags {
			if d.Code == "duplicate_procedure" {
				t.Fatalf("openInc=%v: one-line :BEGININLINECODE leaked false duplicate_procedure through :INCLUDE: %+v", openInc, d)
			}
		}
	}

	// 9. Dotted same-file DoProc("A.B") hovers with A.B procedure doc.
	dotURI := "file:///dot_hover.ssl"
	openDocument(s, dotURI, ":PROCEDURE A.B;\n\t:PARAMETERS nX;\n\t:RETURN nX + 1;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:RETURN DoProc(\"A.B\", {5});\n:ENDPROC;\n")
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: dotURI},
			Position:     protocol.Position{Line: 5, Character: 18},
		},
	}); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "A.B") {
		t.Fatalf("hover on dotted same-file DoProc(\"A.B\") = %+v, want A.B doc", h)
	}

	// 10. Dotted same-file DoProc("A.B") resolves in ssl/callGraph.
	cgDot, err := s.handleCallGraph(&CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: dotURI},
	})
	if err != nil || cgDot == nil {
		t.Fatalf("callGraph on dotted same-file DoProc failed: %v", err)
	}
	sawDotEdge := false
	for _, e := range cgDot.Edges {
		if e.Target == "A.B" && e.Resolved && e.To == procedureID(dotURI, "A.B") {
			sawDotEdge = true
		}
	}
	if !sawDotEdge {
		t.Fatalf("callGraph did not resolve same-file dotted DoProc(\"A.B\"): %+v", cgDot.Edges)
	}

	// 11. Same-line :BEGININLINECODE :PROCEDURE Real; before real :PROCEDURE Real;
	// keeps Real in workspace/symbol, ssl/callGraph, and rename from header.
	sShadow := NewSSLServer()
	wiShadow, dirShadow := newResolverIndex(t)
	sShadow.workspaceIndex = wiShadow
	shadowSrc := ":BEGININLINECODE B1;:PROCEDURE Real;:ENDPROC;:ENDINLINECODE; :PROCEDURE Real;\n\t:RETURN 1;\n:ENDPROC;\n:PROCEDURE Caller;\n\t:RETURN DoProc(\"Real\");\n:ENDPROC;\n"
	shadowURI := writeAndIndex(t, wiShadow, dirShadow, "Server Scripts/Shadow/Mod.srvscr", shadowSrc)
	openDocument(sShadow, shadowURI, shadowSrc)
	shadowSyms, _ := sShadow.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "Real"})
	sawRealWS := false
	for _, sym := range shadowSyms {
		if sym.Location.URI == shadowURI && sym.Location.Range.Start.Character == 72 {
			sawRealWS = true
		}
	}
	if !sawRealWS {
		t.Fatalf("workspace/symbol missed real :PROCEDURE Real at col 72: %+v", shadowSyms)
	}
	shadowCG, err := sShadow.handleCallGraph(&CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: shadowURI},
	})
	if err != nil || shadowCG == nil {
		t.Fatalf("callGraph on shadow inline doc failed: %v", err)
	}
	sawRealCGEdge := false
	for _, e := range shadowCG.Edges {
		if e.Target == "Real" && e.Resolved && e.To == procedureID(shadowURI, "Real") {
			sawRealCGEdge = true
		}
	}
	if !sawRealCGEdge {
		t.Fatalf("callGraph missed real :PROCEDURE Real edge: %+v", shadowCG.Edges)
	}
	shadowRen, err := sShadow.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: shadowURI},
			Position:     protocol.Position{Line: 0, Character: 73},
		},
		NewName: "RenamedReal",
	})
	if err != nil || shadowRen == nil {
		t.Fatalf("rename on real :PROCEDURE Real after inline shadow failed: ren=%+v err=%v", shadowRen, err)
	}
	sawHeaderEdit, sawCallEdit := false, false
	for _, ed := range shadowRen.Changes[protocol.DocumentUri(shadowURI)] {
		if ed.Range.Start.Line == 0 && ed.Range.Start.Character == 72 && ed.NewText == "RenamedReal" {
			sawHeaderEdit = true
		}
		if ed.Range.Start.Line == 4 && ed.Range.Start.Character == 17 && ed.NewText == "RenamedReal" {
			sawCallEdit = true
		}
	}
	if !sawHeaderEdit || !sawCallEdit || len(shadowRen.Changes[protocol.DocumentUri(shadowURI)]) != 2 {
		t.Fatalf("rename on real :PROCEDURE Real should edit only real header + call (2 edits), got: %+v", shadowRen.Changes)
	}
	// Hover on DoProc("Real") and completion inside DoProc("") must exclude inline :PROCEDURE Real.
	shadowHovSrc := ":BEGININLINECODE I1;:PROCEDURE Real;:PARAMETERS pFake;:ENDPROC;:ENDINLINECODE;:PROCEDURE Real;:PARAMETERS pReal;:RETURN pReal;:ENDPROC;\n:PROCEDURE Caller;\n\tDoProc(\"Real\", {1});\n\tDoProc(\"\");\n:ENDPROC;\n"
	shadowHovURI := "file:///shadow_hov.ssl"
	openDocument(s, shadowHovURI, shadowHovSrc)
	if sh, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: shadowHovURI},
			Position:     protocol.Position{Line: 2, Character: 10},
		},
	}); sh == nil || !strings.Contains(sh.Contents.(protocol.MarkupContent).Value, "pReal") || strings.Contains(sh.Contents.(protocol.MarkupContent).Value, "pFake") {
		t.Fatalf("hover on DoProc(\"Real\") hijacked by inline :PROCEDURE Real: %+v", sh)
	}
	if sc, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: shadowHovURI},
			Position:     protocol.Position{Line: 3, Character: 9},
		},
	}); sc != nil {
		realCount := 0
		for _, item := range sc.([]protocol.CompletionItem) {
			if item.Label == "Real" {
				realCount++
			}
		}
		if realCount != 1 {
			t.Fatalf("DoProc(\"\") completion returned %d Real entries (want 1)", realCount)
		}
	}

	// 12. rangeFormatting preserves a second leading BOM separated by a newline
	// (and keeps space+BOM consistent with full formatting).
	for _, rng := range []protocol.Range{
		{Start: protocol.Position{Line: 0, Character: 0}, End: protocol.Position{Line: 2, Character: 5}},
		{Start: protocol.Position{Line: 1, Character: 0}, End: protocol.Position{Line: 2, Character: 5}},
	} {
		bomNLRangeURI := "file:///bom_nl_range.ssl"
		bomNLRangeText := "\ufeff\n\ufeff:DECLARE x;\nx:=1;\n"
		openDocument(s, bomNLRangeURI, bomNLRangeText)
		rEdits, err := s.handleRangeFormatting(nopContext, &protocol.DocumentRangeFormattingParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: bomNLRangeURI},
			Range:        rng,
		})
		if err != nil || len(rEdits) != 1 {
			t.Fatalf("rangeFormatting on BOM+newline+BOM (%+v) = %+v (err=%v)", rng, rEdits, err)
		}
		applied := applyProtocolEdits(bomNLRangeText, rEdits)
		if want := "\ufeff\n\ufeff:DECLARE x;\nx := 1;\n"; applied != want {
			t.Fatalf("rangeFormatting on BOM+newline+BOM (%+v) applied = %q, want %q", rng, applied, want)
		}
	}

	// 13. P2: Class members (Me: completion, definition, hover) must not leak fields/methods from :BEGININLINECODE.
	clsInlURI := "file:///ws/Server%20Scripts/Rules/Demo.srvscr"
	clsInlSrc := ":CLASS Demo;\n:DECLARE realField;\n:BEGININLINECODE I1;\n:DECLARE fakeField;\n:PROCEDURE FakeMeth;\n:ENDPROC;\n:ENDINLINECODE;\n:PROCEDURE Run;\n\tMe:\n\t:RETURN Me:fakeField;\n:ENDPROC;\n"
	openDocument(s, clsInlURI, clsInlSrc)
	if cc, _ := s.handleCompletion(nopContext, &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: clsInlURI},
			Position:     protocol.Position{Line: 8, Character: 4},
		},
	}); cc != nil {
		for _, item := range cc.([]protocol.CompletionItem) {
			if item.Label == "fakeField" || item.Label == "FakeMeth" {
				t.Fatalf("Me: completion leaked inline class member %q", item.Label)
			}
		}
	}
	if cdef, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: clsInlURI},
			Position:     protocol.Position{Line: 9, Character: 14},
		},
	}); cdef != nil {
		t.Fatalf("definition on Me:fakeField leaked into :BEGININLINECODE: %+v", cdef)
	}
	if chov, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: clsInlURI},
			Position:     protocol.Position{Line: 9, Character: 14},
		},
	}); chov != nil {
		t.Fatalf("hover on Me:fakeField leaked into :BEGININLINECODE: %+v", chov)
	}

	// 14. P2: :BEGININLINECODE declarations/reads in an :INCLUDE file must not block valid renames
	// or hide undeclared/unknown variables in the includer.
	sIncInl := NewSSLServer()
	sIncInl.settings.Diagnostics.CheckUndeclaredVars = true
	wiIncInl, dirIncInl := newResolverIndex(t)
	sIncInl.workspaceIndex = wiIncInl
	incBody := ":BEGININLINECODE B1;\n:DECLARE onlyInlInc;\n:PUBLIC gFakePub;\ny := 1;\n:ENDINLINECODE;\n:PROCEDURE Helper;\n\t:RETURN 1;\n:ENDPROC;\n"
	incFURI := writeAndIndex(t, wiIncInl, dirIncInl, "Server Scripts/Core/IncF.srvscr", incBody)
	mainBody := ":INCLUDE Core.IncF;\n:DECLARE y, gFakePub, z;\ny := 1;\ngFakePub := 2;\nz := onlyInlInc;\n"
	mainIncURI := writeAndIndex(t, wiIncInl, dirIncInl, "Server Scripts/Core/MainF.srvscr", mainBody)
	openDocument(sIncInl, mainIncURI, mainBody)
	if renY, err := sIncInl.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainIncURI},
			Position:     protocol.Position{Line: 1, Character: 9},
		},
		NewName: "yNew",
	}); err != nil || renY == nil {
		t.Fatalf("rename of y falsely blocked by :BEGININLINECODE in :INCLUDE file: ren=%+v err=%v", renY, err)
	}
	for _, openInc := range []bool{false, true} {
		if openInc {
			openDocument(sIncInl, incFURI, incBody)
		}
		_, _, diagsInc, _, _ := sIncInl.computeDiagnostics(mainIncURI)
		sawUndecInc := false
		for _, d := range diagsInc {
			if d.Code == "undeclared_variable" && strings.Contains(d.Message, "onlyInlInc") {
				sawUndecInc = true
			}
		}
		if !sawUndecInc {
			t.Fatalf("openInc=%v: onlyInlInc from :BEGININLINECODE in :INCLUDE file hid undeclared_variable: %+v", openInc, diagsInc)
		}
	}
}

func TestMaintainerCorrections_DottedPrecedenceSingleLineEndpointAndLiveClassA49(t *testing.T) {
	// 1. Dotted DoProc("A.B") / DoProc("D.E") precedence: cross-file wins consistently
	// across definition, hover, callGraph, references, documentHighlight, prepareRename, and rename.
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi

	writeAndIndex(t, wi, dir, "Server Scripts/A/B.srvscr", ":PARAMETERS sRemote;\n:RETURN sRemote;\n")
	mainSrc := ":PROCEDURE A.B;\n\t:PARAMETERS nLocal;\n\t:RETURN nLocal;\n:ENDPROC;\n:PROCEDURE Run;\n\tDoProc(\"A.B\", {1});\n:ENDPROC;\n"
	mainURI := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", mainSrc)
	openDocument(s, mainURI, mainSrc)

	// On DoProc("A.B"): cross-file script entry point wins, so references, highlight, and prepareRename
	// do not jump to same-file :PROCEDURE A.B;.
	if refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainURI},
			Position:     protocol.Position{Line: 5, Character: 10},
		},
		Context: protocol.ReferenceContext{IncludeDeclaration: true},
	}); len(refs) != 0 {
		t.Fatalf("references on cross-file entry DoProc(\"A.B\") leaked same-file proc: %+v", refs)
	}
	if hls, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainURI},
			Position:     protocol.Position{Line: 5, Character: 10},
		},
	}); len(hls) != 0 {
		t.Fatalf("documentHighlight on cross-file entry DoProc(\"A.B\") leaked same-file proc: %+v", hls)
	}
	if pr, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainURI},
			Position:     protocol.Position{Line: 5, Character: 11},
		},
	}); pr != nil {
		t.Fatalf("prepareRename on cross-file entry DoProc(\"A.B\") = %+v, want nil", pr)
	}

	// Cross-file procedure D.E vs same-file :PROCEDURE D.E;: prepareRename & rename on DoProc("D.E")
	// operate on cross-file D.srvscr's E, while header :PROCEDURE D.E; still refuses rename.
	dURI := writeAndIndex(t, wi, dir, "Server Scripts/C/D.srvscr", ":PROCEDURE E;\n\t:RETURN 1;\n:ENDPROC;\n")
	main2Src := ":PROCEDURE D.E;\n\t:RETURN 2;\n:ENDPROC;\n:PROCEDURE Run;\n\tDoProc(\"D.E\");\n\tExecFunction(\"D.E\");\n:ENDPROC;\n"
	main2URI := writeAndIndex(t, wi, dir, "Server Scripts/C/Main2.srvscr", main2Src)
	openDocument(s, main2URI, main2Src)

	prDE, err := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: main2URI},
			Position:     protocol.Position{Line: 4, Character: 11},
		},
	})
	if err != nil || prDE == nil {
		t.Fatalf("prepareRename on cross-file proc DoProc(\"D.E\") = (%+v, %v), want placeholder E", prDE, err)
	}
	if rwp, ok := prDE.(protocol.RangeWithPlaceholder); !ok || rwp.Placeholder != "E" {
		t.Fatalf("prepareRename placeholder = %+v, want E", prDE)
	}
	renDE, err := s.handleRename(nopContext, &protocol.RenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: main2URI},
			Position:     protocol.Position{Line: 4, Character: 11},
		},
		NewName: "ENew",
	})
	if err != nil || renDE == nil || len(renDE.Changes[protocol.DocumentUri(dURI)]) != 1 || len(renDE.Changes[protocol.DocumentUri(main2URI)]) != 2 {
		t.Fatalf("rename on cross-file proc DoProc(\"D.E\") = (%+v, %v)", renDE, err)
	}
	if prHdr, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: main2URI},
			Position:     protocol.Position{Line: 0, Character: 12},
		},
	}); prHdr != nil {
		t.Fatalf("prepareRename on dotted header :PROCEDURE D.E; = %+v, want nil", prHdr)
	}
	// Header-originated references and documentHighlight on shadowed `:PROCEDURE A.B;`
	// must not claim `DoProc("A.B")` when that call resolves cross-file.
	if hdrRefs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainURI},
			Position:     protocol.Position{Line: 0, Character: 12},
		},
		Context: protocol.ReferenceContext{IncludeDeclaration: true},
	}); len(hdrRefs) != 1 || hdrRefs[0].Range.Start.Line != 0 {
		t.Fatalf("header references on shadowed :PROCEDURE A.B; claimed cross-file DoProc: %+v", hdrRefs)
	}
	if hdrHls, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: mainURI},
			Position:     protocol.Position{Line: 0, Character: 12},
		},
	}); len(hdrHls) != 1 || hdrHls[0].Range.Start.Line != 0 {
		t.Fatalf("header documentHighlight on shadowed :PROCEDURE A.B; claimed cross-file DoProc: %+v", hdrHls)
	}

	// 2. Single-line `/* Endpoint: /api/orders;` (with or without leading UTF-8 BOM)
	// activates endpoint mode while prose does not.
	if !isEndpointFile("file:///x.ssl", "/* Endpoint: /api/orders;\n:DECLARE x;\n", nil) {
		t.Fatal("single-line `/* Endpoint: /api/orders;` did not activate endpoint mode")
	}
	if isEndpointFile("file:///x.ssl", "/* Note about Endpoint: /api/orders;\n:DECLARE x;\n", nil) {
		t.Fatal("prose mentioning Endpoint: falsely activated endpoint mode")
	}
	bomEpURI := "file:///bom_ep.ssl"
	openDocument(s, bomEpURI, "\ufeff/* Endpoint: /api/orders;\n:DECLARE x;\nx := Request;\n")
	if h, _ := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: bomEpURI},
			Position:     protocol.Position{Line: 2, Character: 6},
		},
	}); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
		t.Fatalf("BOM + single-line `/* Endpoint:` failed to hover Request: %+v", h)
	}

	// 3. A49: Unsaved open script (empty on disk) turned into :CLASS immediately emits
	// execfunction_class_target on open callers, and reverts when :CLASS is removed.
	sCls := NewSSLServer()
	wiCls, dirCls := newResolverIndex(t)
	sCls.workspaceIndex = wiCls
	targetURI := writeAndIndex(t, wiCls, dirCls, "Server Scripts/LiveCls/Target.srvscr", "")
	callerSrc := ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"LiveCls.Target.Work\");\n:ENDPROC;\n"
	callerURI := writeAndIndex(t, wiCls, dirCls, "Server Scripts/LiveCls/Caller.srvscr", callerSrc)
	openDocument(sCls, targetURI, "")
	openDocument(sCls, callerURI, callerSrc)

	hasClassDiag := func(uri string) bool {
		_, _, diags, _, _ := sCls.computeDiagnostics(uri)
		for _, d := range diags {
			if d.Code == "execfunction_class_target" {
				return true
			}
		}
		return false
	}
	if hasClassDiag(callerURI) {
		t.Fatal("empty file should not trigger execfunction_class_target before :CLASS is typed")
	}
	openDocument(sCls, targetURI, ":CLASS Target;\n:PROCEDURE Work;\n\t:RETURN 1;\n:ENDPROC;\n")
	if !hasClassDiag(callerURI) {
		t.Fatal("unsaved :CLASS typed into open file did not emit execfunction_class_target on caller (A49)")
	}
	openDocument(sCls, targetURI, ":PROCEDURE Work;\n\t:RETURN 1;\n:ENDPROC;\n")
	if hasClassDiag(callerURI) {
		t.Fatal("removing :CLASS in open buffer did not withdraw execfunction_class_target on caller (A49)")
	}
}

// [spec feature.cross_file_resolution/A34]
func TestDecisionPass_DynamicWorkspaceFolders(t *testing.T) {
	dir1 := t.TempDir()
	dir2 := t.TempDir()
	outer := t.TempDir()
	inner := filepath.Join(outer, "sub")

	writeFile := func(root, rel, content string) string {
		p := filepath.Join(root, rel)
		if err := os.MkdirAll(filepath.Dir(p), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(p, []byte(content), 0o644); err != nil {
			t.Fatal(err)
		}
		return pathToURI(p)
	}
	u1 := writeFile(dir1, "Server Scripts/CatA/Alpha.srvscr", ":PROCEDURE AlphaProc;\n\t:RETURN 1;\n:ENDPROC;\n")
	u2 := writeFile(dir2, "Server Scripts/CatB/Beta.srvscr", ":PROCEDURE BetaProc;\n\t:RETURN 2;\n:ENDPROC;\n")
	uOuter := writeFile(outer, "Server Scripts/CatO/Outer.srvscr", ":PROCEDURE OuterProc;\n\t:RETURN 3;\n:ENDPROC;\n")
	uInner := writeFile(inner, "Server Scripts/CatI/Inner.srvscr", ":PROCEDURE InnerProc;\n\t:RETURN 4;\n:ENDPROC;\n")

	// Start server with NO initial workspace roots.
	s := NewSSLServer()
	resAny, err := s.handleInitialize(nil, &protocol.InitializeParams{})
	if err != nil {
		t.Fatal(err)
	}
	initRes, ok := resAny.(ExtendedInitializeResult)
	if !ok || initRes.Capabilities.Workspace == nil || initRes.Capabilities.Workspace.WorkspaceFolders == nil {
		t.Fatalf("missing workspaceFolders capability: %+v", resAny)
	}
	wf := initRes.Capabilities.Workspace.WorkspaceFolders
	if wf.Supported == nil || !*wf.Supported || wf.ChangeNotifications == nil || wf.ChangeNotifications.Value != true {
		t.Fatalf("unexpected workspaceFolders capability: %+v", wf)
	}
	if err := s.handleInitialized(&glsp.Context{Notify: func(string, any) {}}, &protocol.InitializedParams{}); err != nil {
		t.Fatal(err)
	}
	if s.workspaceIndex != nil {
		t.Fatal("expected nil workspaceIndex before any root is added")
	}

	// Open a file inside dir1 BEFORE adding dir1 so we verify newly-rooted open files enter the index.
	openDocument(s, u1, ":PROCEDURE AlphaProc;\n\t:RETURN 1;\n:ENDPROC;\n")

	// Add dir1 (with trailing slash) and dir2 dynamically.
	if err := s.handleDidChangeWorkspaceFolders(nil, &protocol.DidChangeWorkspaceFoldersParams{
		Event: protocol.WorkspaceFoldersChangeEvent{
			Added: []protocol.WorkspaceFolder{
				{URI: pathToURI(dir1) + "/", Name: "d1"},
				{URI: pathToURI(dir2), Name: "d2"},
			},
		},
	}); err != nil {
		t.Fatal(err)
	}
	s.workspaceIndex.pending.Wait()

	if res := s.workspaceIndex.ResolveDispatchTarget("CatA.Alpha.AlphaProc"); len(res) != 1 || res[0].URI != u1 {
		t.Fatalf("added dir1 not resolved: %+v", res)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("CatB.Beta.BetaProc"); len(res) != 1 || res[0].URI != u2 {
		t.Fatalf("added dir2 not resolved: %+v", res)
	}

	// Remove dir1 (without trailing slash — must still match the added root with slash!).
	if err := s.handleDidChangeWorkspaceFolders(nil, &protocol.DidChangeWorkspaceFoldersParams{
		Event: protocol.WorkspaceFoldersChangeEvent{
			Removed: []protocol.WorkspaceFolder{{URI: pathToURI(dir1), Name: "d1"}},
		},
	}); err != nil {
		t.Fatal(err)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("CatA.Alpha.AlphaProc"); len(res) != 0 {
		t.Fatalf("removed dir1 still resolved: %+v", res)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("CatB.Beta.BetaProc"); len(res) != 1 || res[0].URI != u2 {
		t.Fatalf("remaining dir2 lost after removing dir1: %+v", res)
	}

	// Nested roots: add outer + inner, then remove outer -> inner stays, outer-only is purged.
	if err := s.handleDidChangeWorkspaceFolders(nil, &protocol.DidChangeWorkspaceFoldersParams{
		Event: protocol.WorkspaceFoldersChangeEvent{
			Added: []protocol.WorkspaceFolder{
				{URI: pathToURI(outer), Name: "outer"},
				{URI: pathToURI(inner), Name: "inner"},
			},
		},
	}); err != nil {
		t.Fatal(err)
	}
	s.workspaceIndex.pending.Wait()
	if res := s.workspaceIndex.ResolveDispatchTarget("CatO.Outer.OuterProc"); len(res) != 1 || res[0].URI != uOuter {
		t.Fatalf("outer not resolved: %+v", res)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("CatI.Inner.InnerProc"); len(res) != 1 || res[0].URI != uInner {
		t.Fatalf("inner not resolved: %+v", res)
	}

	if err := s.handleDidChangeWorkspaceFolders(nil, &protocol.DidChangeWorkspaceFoldersParams{
		Event: protocol.WorkspaceFoldersChangeEvent{
			Removed: []protocol.WorkspaceFolder{{URI: pathToURI(outer), Name: "outer"}},
		},
	}); err != nil {
		t.Fatal(err)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("CatO.Outer.OuterProc"); len(res) != 0 {
		t.Fatalf("outer-only file still resolved after removing outer: %+v", res)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("CatI.Inner.InnerProc"); len(res) != 1 || res[0].URI != uInner {
		t.Fatalf("inner file lost after removing outer while inner remains a root: %+v", res)
	}

	// Shutdown must return cleanly without blocking on doneCh.
	if err := s.handleShutdown(nil); err != nil {
		t.Fatalf("shutdown failed: %v", err)
	}
}

// [spec feature.call_graph/A25]
func TestDecisionPass_CallGraphDocumentFileEdges(t *testing.T) {
	wi, dir := newResolverIndex(t)
	aURI := writeAndIndex(t, wi, dir, "Server Scripts/Cat/A.srvscr",
		":PROCEDURE Main;\n\tExecFunction(\"Cat.B.P1\");\n\tExecFunction(\"Cat.C.P2\");\n:ENDPROC;\n")
	bURI := writeAndIndex(t, wi, dir, "Server Scripts/Cat/B.srvscr",
		":INCLUDE Cat.C;\n:PROCEDURE P1;\n\t:RETURN 1;\n:ENDPROC;\n")
	cURI := writeAndIndex(t, wi, dir, "Server Scripts/Cat/C.srvscr",
		":PROCEDURE P2;\n\t:RETURN 2;\n:ENDPROC;\n")

	s := NewSSLServer()
	s.workspaceIndex = wi

	// Document-scoped call graph for A returns file nodes B and C AND the Include edge B -> C.
	var docGraph CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: aURI},
	}, &docGraph)
	if nodeByID(docGraph.Nodes, bURI) == nil || nodeByID(docGraph.Nodes, cURI) == nil {
		t.Fatalf("expected file nodes B and C in document graph: %+v", docGraph.Nodes)
	}
	hasIncludeBC := false
	for _, e := range docGraph.Edges {
		if e.From == bURI && e.To == cURI && e.Kind == EdgeInclude {
			hasIncludeBC = true
		}
	}
	if !hasIncludeBC {
		t.Fatalf("document-scoped call graph omitted Include edge B -> C between returned file nodes: %+v", docGraph.Edges)
	}

	// Procedure-scoped incoming depth-1 on C#P2 keeps container file nodes as metadata only
	// and does not pull in unrelated file-level Include edges (preserving A4).
	one := 1
	var procGraph CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{
		TextDocument: &TextDocumentIdentifier{URI: cURI},
		Procedure:    "P2",
		Depth:        &one,
		Direction:    "incoming",
	}, &procGraph)
	for _, e := range procGraph.Edges {
		if e.Kind == EdgeInclude {
			t.Fatalf("procedure-scoped graph unexpectedly pulled in file-level Include edge: %+v", procGraph.Edges)
		}
	}
}

// [spec feature.completion/A9]
func TestDecisionPass_DispatchCompletionParentFolderAndLiveBuffer(t *testing.T) {
	wi, dir := newResolverIndex(t)
	writeAndIndex(t, wi, dir, "Orders/Util.ssl", ":PROCEDURE OrderProc;\n\t:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Lab/Util.ssl", ":PROCEDURE LabProc;\n\t:RETURN 2;\n:ENDPROC;\n")
	helpersURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Helpers.srvscr",
		":PROCEDURE OldProc;\n\t:RETURN 1;\n:ENDPROC;\n")

	s := NewSSLServer()
	s.workspaceIndex = wi

	callerURI := pathToURI(filepath.Join(dir, "Caller.ssl"))
	completePos := func(uri string, line, char uint32) []protocol.CompletionItem {
		t.Helper()
		res, err := s.handleCompletion(nil, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: line, Character: char},
			},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d:%d): %v", line, char, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion returned %T, want []protocol.CompletionItem", res)
		}
		return items
	}
	// 1. Flat layout: "Orders.Util." narrows to Orders/Util.ssl only (matching A33).
	openDocument(s, callerURI, ":DECLARE x;\nx := ExecFunction(\"Orders.Util.\");\n")
	items := completePos(callerURI, 1, 31)
	var labels []string
	for _, it := range items {
		labels = append(labels, it.Label)
	}
	if !slices.Contains(labels, "OrderProc") || slices.Contains(labels, "LabProc") {
		t.Fatalf("Orders.Util. completion = %v, want only OrderProc", labels)
	}

	// 2. Open buffer renames OldProc -> NewProc without saving (and SyncLiveProcedures ran).
	openDocument(s, helpersURI, ":PROCEDURE NewProc;\n\t:RETURN 2;\n:ENDPROC;\n")
	s.syncLiveProcedures()

	openDocument(s, callerURI, ":DECLARE x;\nx := ExecFunction(\"Core.Helpers.\");\n")
	liveItems := completePos(callerURI, 1, 32)
	var liveLabels []string
	for _, it := range liveItems {
		liveLabels = append(liveLabels, it.Label)
	}
	if !slices.Contains(liveLabels, "NewProc") || slices.Contains(liveLabels, "OldProc") {
		t.Fatalf("Core.Helpers. live completion = %v, want only NewProc (no stale disk OldProc)", liveLabels)
	}

	// Script-level completion after "Core." must report 1 procedure (not 2).
	openDocument(s, callerURI, ":DECLARE x;\nx := ExecFunction(\"Core.\");\n")
	catItems := completePos(callerURI, 1, 24)
	foundHelpers := false
	for _, it := range catItems {
		if it.Label == "Helpers" {
			foundHelpers = true
			if it.Detail == nil || !strings.Contains(*it.Detail, "1 procedure") {
				t.Fatalf("Core. Helpers detail = %v, want 1 procedure", it.Detail)
			}
		}
	}
	if !foundHelpers {
		t.Fatalf("Helpers script missing from Core. completion: %+v", catItems)
	}

	// Entry-point hover on "Core.Helpers" must also report 1 procedure.
	openDocument(s, callerURI, ":DECLARE x;\nx := ExecFunction(\"Core.Helpers\");\n")
	hov, err := s.handleHover(nil, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(callerURI)},
			Position:     protocol.Position{Line: 1, Character: 24},
		},
	})
	if err != nil || hov == nil {
		t.Fatalf("entry hover failed: %v %v", hov, err)
	}
	mc, ok := hov.Contents.(protocol.MarkupContent)
	if !ok || !strings.Contains(mc.Value, "1 procedure") {
		t.Fatalf("entry hover = %#v, want 1 procedure", hov.Contents)
	}
}

// [spec feature.code_actions/A13] [spec diag.execfunction_missing_quotes] [spec diag.execfunction_class_target]
func TestDecisionPass_ExecFunctionClassTargetQuoteFixWithheld(t *testing.T) {
	root := t.TempDir()
	classPath := filepath.Join(root, "Server Scripts", "Rules", "MyCls.srvscr")
	if err := os.MkdirAll(filepath.Dir(classPath), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(classPath, []byte(":CLASS MyCls;\n:PROCEDURE Run;\n:ENDPROC;\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	callerPath := filepath.Join(root, "Server Scripts", "Rules", "Caller.srvscr")
	if err := os.WriteFile(callerPath, []byte("ExecFunction(Rules.MyCls);\n"), 0o644); err != nil {
		t.Fatal(err)
	}

	s := NewSSLServer()
	s.workspaceIndex = NewWorkspaceIndex([]string{root})
	if err := s.workspaceIndex.IndexFile(pathToURI(classPath)); err != nil {
		t.Fatal(err)
	}

	callerURI := pathToURI(callerPath)
	getQuoteActions := func(src string) []protocol.CodeAction {
		openDocument(s, callerURI, src)
		res, err := s.handleCodeAction(nil, &protocol.CodeActionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(callerURI)},
			Range:        protocol.Range{End: protocol.Position{Line: 5}},
		})
		if err != nil {
			t.Fatalf("handleCodeAction(%q): %v", src, err)
		}
		actions, _ := res.([]protocol.CodeAction)
		var out []protocol.CodeAction
		for _, a := range actions {
			if strings.HasPrefix(a.Title, "Quote namespace path") || (a.Kind != nil && string(*a.Kind) == "source.fixAll") {
				out = append(out, a)
			}
		}
		return out
	}

	// ExecFunction targeting a workspace :CLASS file must withhold quoting quick fix and Fix All
	// so applying code actions never introduces execfunction_class_target (A13).
	for _, src := range []string{
		"ExecFunction(Rules.MyCls);\n",
		"ExecFunction(Rules.MyCls.Run);\n",
	} {
		if got := getQuoteActions(src); len(got) != 0 {
			t.Errorf("%q against workspace :CLASS offered quoting/FixAll action: %+v", src, got)
		}
	}

	// CreateUdObject targeting the same workspace :CLASS still offers the quoting quick fix cleanly.
	if got := getQuoteActions("CreateUdObject(Rules.MyCls);\n"); len(got) == 0 {
		t.Errorf("CreateUdObject(Rules.MyCls) should still offer quoting quick fix")
	}
}

// [spec feature.hover] [spec feature.rename]
func TestDecisionPass_Round17CodeBlockDottedVarHoverScope(t *testing.T) {
	s := NewSSLServer()
	// P2-3: Hovering a procedure-scoped dotted variable inside a code block in P2 must report
	// P2's `:PARAMETERS a.b;` (Line 6), never P1's `:DECLARE a.b;` (Line 2).
	src := ":PROCEDURE P1;\n\t:DECLARE a.b;\n\ta.b := 1;\n:ENDPROC;\n:PROCEDURE P2;\n\t:PARAMETERS a.b;\n\t:DECLARE fn;\n\tfn := {|x| a.b + x};\n:ENDPROC;\n"
	uri := "file:///r17_p23.ssl"
	openDocument(s, uri, src)
	h, err := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
			Position:     protocol.Position{Line: 7, Character: 12},
		},
	})
	if err != nil || h == nil {
		t.Fatalf("handleHover on P2 code-block a.b = (%+v, %v), want P2 parameter hover", h, err)
	}
	val := h.Contents.(protocol.MarkupContent).Value
	if !strings.Contains(val, "**a.b**") || !strings.Contains(val, "Line 6") || strings.Contains(val, "Line 2") {
		t.Errorf("P2-3 handleHover leaked P1 declaration instead of P2 Line 6:\n%s", val)
	}

	// Same-line P1/P2 with code block in P2 must also report P2's :PARAMETERS (not P1's :DECLARE).
	slSrc := ":PROCEDURE P1; :DECLARE a.b; a.b := 1; :ENDPROC; :PROCEDURE P2; :PARAMETERS a.b; :DECLARE fn; fn := {|x| a.b + x}; :ENDPROC;\n"
	slURI := "file:///r18_sl_cb.ssl"
	openDocument(s, slURI, slSrc)
	slCol := strings.LastIndex(slSrc, "a.b")
	hSL, err := s.handleHover(nopContext, &protocol.HoverParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(slURI)},
			Position:     protocol.Position{Line: 0, Character: uint32(slCol)},
		},
	})
	if err != nil || hSL == nil {
		t.Fatalf("same-line code-block handleHover = (%+v, %v), want P2 parameter hover", hSL, err)
	}
	slVal := hSL.Contents.(protocol.MarkupContent).Value
	if !strings.Contains(slVal, "**a.b**") || !strings.Contains(slVal, "parameter") || strings.Contains(slVal, "Column 25") {
		t.Errorf("same-line code-block handleHover leaked P1:\n%s", slVal)
	}

	// Defect B (P2): CodeBlockPosition.SymbolsIn receives cache.Tokens so `a` of `{|a| a.AND + a}` /
	// `{|a| a.OR + a}` / `{|a| a.NOT + a}` keeps `procedures` intact and never leaks P1's declaration.
	for _, tc := range []struct {
		name    string
		src     string
		wantNil bool
		wantSub string
		forbid  string
	}{
		{
			name:    "undeclared P2 same-line a.AND",
			src:     ":PROCEDURE P1; :DECLARE a.AND; a.AND := 1; :ENDPROC; :PROCEDURE P2; :DECLARE fn; fn := {|a| a.AND + a}; :ENDPROC;\n",
			wantNil: true,
		},
		{
			name:    "undeclared P2 multi-line a.NOT",
			src:     ":PROCEDURE P1;\n\t:DECLARE a.NOT;\n\ta.NOT := 1;\n:ENDPROC;\n:PROCEDURE P2;\n\t:DECLARE fn;\n\tfn := {|a| a.NOT + a};\n:ENDPROC;\n",
			wantNil: true,
		},
		{
			name:    "declared P2 same-line a.OR",
			src:     ":PROCEDURE P1; :DECLARE a.OR; a.OR := 1; :ENDPROC; :PROCEDURE P2; :PARAMETERS a.OR; :DECLARE fn; fn := {|a| a.OR + a}; :ENDPROC;\n",
			wantSub: "parameter",
			forbid:  "Column 25",
		},
		{
			name:    "declared P2 multi-line a.OR",
			src:     ":PROCEDURE P1;\n\t:DECLARE a.OR;\n\ta.OR := 1;\n:ENDPROC;\n:PROCEDURE P2;\n\t:PARAMETERS a.OR;\n\t:DECLARE fn;\n\tfn := {|a| a.OR + a};\n:ENDPROC;\n",
			wantSub: "Line 6",
			forbid:  "Line 2",
		},
	} {
		u := "file:///r19_defb_" + strings.ReplaceAll(tc.name, " ", "_") + ".ssl"
		openDocument(s, u, tc.src)
		idx := strings.LastIndex(tc.src, "a.")
		line := strings.Count(tc.src[:idx], "\n")
		lineStart := strings.LastIndex(tc.src[:idx], "\n") + 1
		col := idx - lineStart
		hB, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(u)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("%s: handleHover error: %v", tc.name, err)
		}
		if tc.wantNil {
			if hB != nil {
				t.Errorf("%s: handleHover leaked P1 local: %+v", tc.name, hB)
			}
		} else {
			if hB == nil {
				t.Fatalf("%s: handleHover = nil, want %q", tc.name, tc.wantSub)
			}
			v := hB.Contents.(protocol.MarkupContent).Value
			if !strings.Contains(v, tc.wantSub) || strings.Contains(v, tc.forbid) {
				t.Errorf("%s: handleHover = %q, want %q and not %q", tc.name, v, tc.wantSub, tc.forbid)
			}
		}
	}
}

// [spec feature.hover/A9]
func TestDecisionPass_Round20EndpointAmbientHoverBoundsAndDotGuards(t *testing.T) {
	s := NewSSLServer()
	src := "/* Endpoint: TestEp;\nRequest:Headers;\n\tRequest:Headers;\n:DECLARE o, b, x;\no := 1; b := 1;\nx := Len(Request);\nx := Response;\nx := {|y| Request + y};\nx := o.b.Request;\nx := o.t.Response;\nx := {|y| o.b.Request + y};\n:PROCEDURE P1;\n\t:DECLARE Request.b;\n\tRequest.b := 1;\n:ENDPROC;\n:PROCEDURE P2;\n\t:DECLARE y;\n\ty := Request.b;\n:ENDPROC;\n"
	uri := "file:///r20_endpoint.ssl"
	openDocument(s, uri, src)

	hoverAt := func(line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}

	// 1. Defect 1 (P2): Bare Request / Response must hover at EVERY character offset 0..len-1
	//    (including offset 0 'R' after newline, tab, '(', space, and inside a code block).
	for _, tc := range []struct {
		line int
		col  int
		word string
		want string
	}{
		{1, 0, "Request", "SSLRequest"},
		{2, 1, "Request", "SSLRequest"},
		{5, 9, "Request", "SSLRequest"},
		{6, 5, "Response", "SSLResponse"},
		{7, 10, "Request", "SSLRequest"},
	} {
		for off := 0; off < len(tc.word); off++ {
			h := hoverAt(tc.line, tc.col+off)
			if h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, tc.want) {
				t.Errorf("endpoint ambient hover(%d,%d) [%s+%d] = %+v, want %s", tc.line, tc.col+off, tc.word, off, h, tc.want)
			}
		}
	}

	// 2. Defect 2 (P2): Dot-glued tails (`o.b.Request`, `o.t.Response`, `{|y| o.b.Request + y}`)
	//    and out-of-scope dotted variables (`P2`'s `Request.b`) must return nil at every offset.
	for _, tc := range []struct {
		line int
		col  int
		span int
	}{
		{8, 9, len("Request")},
		{9, 9, len("Response")},
		{10, 14, len("Request")},
		{17, 6, len("Request.b")},
	} {
		for off := 0; off < tc.span; off++ {
			if h := hoverAt(tc.line, tc.col+off); h != nil {
				t.Errorf("endpoint ambient leaked on dot-glued/dotted site (%d,%d): %+v", tc.line, tc.col+off, h)
			}
		}
	}
}

// [spec feature.hover/A9] [spec feature.hover/A15] [spec feature.completion/A10]
func TestDecisionPass_Round21EndpointCodeBlockCallsShadowedMembersAndParityDot(t *testing.T) {
	s := NewSSLServer()
	src := strings.Join([]string{
		"/* Endpoint: R21Demo;",
		":PROCEDURE CodeBlockCalls;",
		"\t:DECLARE fn, x;",
		"\tfn := {|y| Request()};",
		"\tfn := {|y| Request{}};",
		"\tfn := {|y| Response()};",
		"\tfn := {|y| Response{}};",
		"\tfn := {|y| Request + y};",
		"\tfn := {|y| Response + y};",
		"\tx := Request.t.a;",
		"\tx := Request.f.a;",
		"\tx := Response.t.a;",
		"\tx := Response.f.a;",
		"\tfn := {|y| Request.t.a + y};",
		"\tfn := {|y| Request.f.a + y};",
		"\tfn := {|y| Response.t.a + y};",
		"\tfn := {|y| Response.f.a + y};",
		"\tx := Request .AND.Response;",
		":ENDPROC;",
		":PROCEDURE Shadow;",
		"\t:DECLARE Request, Response, z, fn;",
		"\tRequest := CreateUdObject({{\"Foo\", 1}});",
		"\tResponse := CreateUdObject({{\"Bar\", 2}});",
		"\tz := Request:SaveInputStream();",
		"\tz := Response:StatusCode;",
		"\tz := Request:Foo;",
		"\tz := Response:Bar;",
		"\tfn := {|y| Request:SaveInputStream() + Request:Foo + y};",
		"\tRequest:",
		"\tResponse:",
		":ENDPROC;",
		":PROCEDURE Unshadowed;",
		"\t:DECLARE z;",
		"\tz := Request:SaveInputStream();",
		"\tz := Response:StatusCode;",
		"\tRequest:",
		"\tResponse:",
		":ENDPROC;",
		":PROCEDURE SameLineA; :DECLARE Request; :DECLARE z; z := Request:SaveInputStream(); :ENDPROC; :PROCEDURE SameLineB; :DECLARE z; z := Request:SaveInputStream(); :ENDPROC;",
		":PROCEDURE ParamShadow;",
		"\t:PARAMETERS Request;",
		"\tRequest:",
		":ENDPROC;",
	}, "\n") + "\n"
	uri := "file:///r21_endpoint.ssl"
	openDocument(s, uri, src)

	hoverAt := func(line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	completeAt := func(line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #2 (P2): Request()/Request{}/Response()/Response{} inside parameterized
	//    code blocks must return nil, while bare Request/Response still return ambient hover.
	for _, tc := range []struct {
		line int
		col  int
		word string
	}{
		{3, 12, "Request"},
		{4, 12, "Request"},
		{5, 12, "Response"},
		{6, 12, "Response"},
	} {
		for off := 0; off < len(tc.word); off++ {
			if h := hoverAt(tc.line, tc.col+off); h != nil {
				t.Errorf("code-block call/ctor ambient leak at (%d,%d): %+v", tc.line, tc.col+off, h)
			}
		}
	}
	if h := hoverAt(7, 12); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
		t.Errorf("bare Request inside {|y| Request + y} = %+v, want SSLRequest", h)
	}
	if h := hoverAt(8, 12); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLResponse") {
		t.Errorf("bare Response inside {|y| Response + y} = %+v, want SSLResponse", h)
	}

	// 2. Defect #4 (P2): Parity-shifted `.t.`/`.f.` after Request/Response (top-level and
	//    inside code blocks) must return nil at every offset; `Request.AND.Response` stays ambient.
	for _, tc := range []struct {
		line int
		col  int
		word string
	}{
		{9, 6, "Request"},
		{10, 6, "Request"},
		{11, 6, "Response"},
		{12, 6, "Response"},
		{13, 12, "Request"},
		{14, 12, "Request"},
		{15, 12, "Response"},
		{16, 12, "Response"},
	} {
		for off := 0; off <= len(tc.word); off++ {
			if h := hoverAt(tc.line, tc.col+off); h != nil {
				t.Errorf("parity-shifted dot-keyword ambient leak at (%d,%d): %+v", tc.line, tc.col+off, h)
			}
		}
	}
	if h := hoverAt(17, 6); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
		t.Errorf("Request in Request .AND.Response = %+v, want SSLRequest", h)
	}
	if h := hoverAt(17, 19); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLResponse") {
		t.Errorf("Response in Request .AND.Response = %+v, want SSLResponse", h)
	}

	// 3. Defect #3 (P2): Locally shadowed `:DECLARE Request, Response;` must not hover or
	//    complete ambient SSLRequest/SSLResponse members, while UDObject properties and
	//    unshadowed procedures (including same-line procedures) still resolve properly.
	if h := hoverAt(23, 16); h != nil {
		t.Errorf("shadowed Request:SaveInputStream() leaked ambient hover: %+v", h)
	}
	if h := hoverAt(24, 17); h != nil {
		t.Errorf("shadowed Response:StatusCode leaked ambient hover: %+v", h)
	}
	if h := hoverAt(25, 14); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Foo") {
		t.Errorf("shadowed Request:Foo = %+v, want UDObject property Foo", h)
	}
	if h := hoverAt(26, 15); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Bar") {
		t.Errorf("shadowed Response:Bar = %+v, want UDObject property Bar", h)
	}
	if h := hoverAt(27, 22); h != nil {
		t.Errorf("shadowed code-block Request:SaveInputStream() leaked ambient hover: %+v", h)
	}
	if h := hoverAt(27, 48); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Foo") {
		t.Errorf("shadowed code-block Request:Foo = %+v, want UDObject property Foo", h)
	}

	reqShadowComp := completeAt(28, 9)
	if !hasLabel(reqShadowComp, "Foo") || hasLabel(reqShadowComp, "SaveInputStream") {
		t.Errorf("shadowed Request: completions = %+v, want Foo and no SaveInputStream", reqShadowComp)
	}
	respShadowComp := completeAt(29, 10)
	if !hasLabel(respShadowComp, "Bar") || hasLabel(respShadowComp, "Redirect") || hasLabel(respShadowComp, "StatusCode") {
		t.Errorf("shadowed Response: completions = %+v, want Bar and no SSLResponse members", respShadowComp)
	}

	if h := hoverAt(33, 16); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
		t.Errorf("unshadowed Request:SaveInputStream() = %+v, want SSLRequest", h)
	}
	if h := hoverAt(34, 17); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLResponse") {
		t.Errorf("unshadowed Response:StatusCode = %+v, want SSLResponse", h)
	}
	if reqUnshadowComp := completeAt(35, 9); !hasLabel(reqUnshadowComp, "SaveInputStream") {
		t.Errorf("unshadowed Request: completions missing SaveInputStream: %+v", reqUnshadowComp)
	}
	if respUnshadowComp := completeAt(36, 10); !hasLabel(respUnshadowComp, "Redirect") {
		t.Errorf("unshadowed Response: completions missing Redirect: %+v", respUnshadowComp)
	}

	// Same-line procedure scoping: SameLineA shadows Request, SameLineB keeps ambient SSLRequest.
	lines := strings.Split(src, "\n")
	sameLine := lines[38]
	firstCall := strings.Index(sameLine, "SaveInputStream")
	secondCall := strings.LastIndex(sameLine, "SaveInputStream")
	if h := hoverAt(38, firstCall+2); h != nil {
		t.Errorf("same-line shadowed SameLineA Request:SaveInputStream() leaked: %+v", h)
	}
	if h := hoverAt(38, secondCall+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
		t.Errorf("same-line unshadowed SameLineB Request:SaveInputStream() = %+v, want SSLRequest", h)
	}
	// Parameter-shadowed Request without any `Request :=` assignment must suppress ambient completion.
	if paramComp := completeAt(41, 9); len(paramComp) != 0 {
		t.Errorf("ParamShadow Request: completions = %+v, want empty", paramComp)
	}
}

// [spec feature.hover/A9] [spec feature.hover/A29] [spec feature.hover/A33] [spec feature.completion/A10] [spec feature.completion/A20] [spec feature.completion/A28]
func TestDecisionPass_Round22SameLineReceiverScopeParityTokenHoverAndSettledAmbient(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #2 (P2): Same-line procedure receiver scoping across typed reassignments,
	//    UDObject shapes, ad-hoc augmentations, code blocks, and non-endpoint procedures.
	{
		s := NewSSLServer()
		epSrc := strings.Join([]string{
			"/* Endpoint: R22SameLine;",
			`:PROCEDURE A; :DECLARE Request; Request := Email{}; :RETURN Request:Subject + Request:SaveInputStream(); :ENDPROC; :PROCEDURE B; :DECLARE fn; fn := {|y| Request:SaveInputStream() + Request:Subject + y}; :RETURN Request:SaveInputStream() + Request:Subject; Request: :ENDPROC;`,
			`:PROCEDURE C; :RETURN Request:SaveInputStream() + Request:Subject; :ENDPROC; :PROCEDURE D; :DECLARE Request; Request := Email{}; :RETURN Request:Subject; :ENDPROC;`,
			`:PROCEDURE E; :DECLARE Request; Request := CreateUdObject({{"Foo", 1}}); :RETURN Request:Foo; :ENDPROC; :PROCEDURE F; :RETURN Request:Foo; Request: :ENDPROC;`,
			`:PROCEDURE G; :DECLARE z; Request:MyTag := 1; z := Request:SaveInputStream() + Request:MyTag; :ENDPROC; :PROCEDURE H; :DECLARE Request, z; z := Request:MyTag; Request: :ENDPROC;`,
		}, "\n") + "\n"
		uri := "file:///r22_sameline_ep.ssl"
		openDocument(s, uri, epSrc)
		lines := strings.Split(epSrc, "\n")

		// Line 1: A shadows Request := Email{}, B is unshadowed (including code block).
		l1 := lines[1]
		if h := hoverAt(s, uri, 1, strings.Index(l1, "Subject")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Email") {
			t.Errorf("A Request:Subject = %+v, want Email", h)
		}
		if h := hoverAt(s, uri, 1, strings.Index(l1, "SaveInputStream")+2); h != nil {
			t.Errorf("A Request:SaveInputStream() leaked: %+v", h)
		}
		bStart := strings.Index(l1, ":PROCEDURE B;")
		bCB := bStart + strings.Index(l1[bStart:], "SaveInputStream")
		if h := hoverAt(s, uri, 1, bCB+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("B code-block Request:SaveInputStream() = %+v, want SSLRequest", h)
		}
		bCBSubj := bStart + strings.Index(l1[bStart:], "Subject")
		if h := hoverAt(s, uri, 1, bCBSubj+2); h != nil {
			t.Errorf("B code-block Request:Subject leaked Email: %+v", h)
		}
		bRetSave := strings.LastIndex(l1, "SaveInputStream")
		if h := hoverAt(s, uri, 1, bRetSave+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("B Request:SaveInputStream() = %+v, want SSLRequest", h)
		}
		bRetSubj := strings.LastIndex(l1, "Subject")
		if h := hoverAt(s, uri, 1, bRetSubj+2); h != nil {
			t.Errorf("B Request:Subject leaked Email: %+v", h)
		}
		bComp := completeAt(s, uri, 1, strings.LastIndex(l1, "Request:")+len("Request:"))
		if !hasLabel(bComp, "SaveInputStream") || hasLabel(bComp, "Subject") {
			t.Errorf("B Request: completions = %+v, want SaveInputStream and no Subject", bComp)
		}

		// Line 2: reverse order (C unshadowed, D shadows Request := Email{}).
		l2 := lines[2]
		if h := hoverAt(s, uri, 2, strings.Index(l2, "SaveInputStream")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("C Request:SaveInputStream() = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, uri, 2, strings.Index(l2, "Subject")+2); h != nil {
			t.Errorf("C Request:Subject leaked Email from D: %+v", h)
		}
		if h := hoverAt(s, uri, 2, strings.LastIndex(l2, "Subject")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Email") {
			t.Errorf("D Request:Subject = %+v, want Email", h)
		}

		// Line 3: E defines Request UDObject {Foo}, F is unshadowed.
		l3 := lines[3]
		if h := hoverAt(s, uri, 3, strings.LastIndex(l3, "Foo")+1); h != nil {
			t.Errorf("F Request:Foo leaked UDObject shape from E: %+v", h)
		}
		fComp := completeAt(s, uri, 3, strings.LastIndex(l3, "Request:")+len("Request:"))
		if !hasLabel(fComp, "SaveInputStream") || hasLabel(fComp, "Foo") {
			t.Errorf("F Request: completions = %+v, want SaveInputStream and no Foo", fComp)
		}

		// Line 4: G augments ambient Request:MyTag, H declares local Request.
		l4 := lines[4]
		if h := hoverAt(s, uri, 4, strings.Index(l4, "SaveInputStream")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("G Request:SaveInputStream() = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, uri, 4, strings.Index(l4, "MyTag")+1); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "MyTag") {
			t.Errorf("G Request:MyTag = %+v, want MyTag", h)
		}
		if h := hoverAt(s, uri, 4, strings.LastIndex(l4, "MyTag")+1); h != nil {
			t.Errorf("H Request:MyTag leaked augmentation from G: %+v", h)
		}
		if hComp := completeAt(s, uri, 4, strings.LastIndex(l4, "Request:")+len("Request:")); len(hComp) != 0 {
			t.Errorf("H shadowed Request: completions = %+v, want empty", hComp)
		}

		// Non-endpoint same-line procedures: typed Email{} vs unknown param vs UDObject shape.
		nonEp := strings.Join([]string{
			`:PROCEDURE P1; :DECLARE oM; oM := Email{}; :RETURN oM:Subject; :ENDPROC; :PROCEDURE P2; :PARAMETERS oM; :RETURN oM:Subject; :ENDPROC;`,
			`:PROCEDURE Q1; :DECLARE oM; oM := Email{}; oM: :ENDPROC; :PROCEDURE Q2; :DECLARE oM; oM := CreateUdObject({{"Bar", 1}}); oM: :ENDPROC;`,
		}, "\n") + "\n"
		uri2 := "file:///r22_sameline_nonep.ssl"
		openDocument(s, uri2, nonEp)
		nLines := strings.Split(nonEp, "\n")
		if h := hoverAt(s, uri2, 0, strings.LastIndex(nLines[0], "Subject")+2); h != nil {
			t.Errorf("P2 unknown param oM:Subject leaked Email from P1: %+v", h)
		}
		q1Comp := completeAt(s, uri2, 1, strings.Index(nLines[1], "oM:")+len("oM:"))
		if !hasLabel(q1Comp, "Subject") || hasLabel(q1Comp, "Bar") {
			t.Errorf("Q1 oM: completions = %+v, want Subject and no Bar", q1Comp)
		}
		q2Comp := completeAt(s, uri2, 1, strings.LastIndex(nLines[1], "oM:")+len("oM:"))
		if !hasLabel(q2Comp, "Bar") || hasLabel(q2Comp, "Subject") {
			t.Errorf("Q2 oM: completions = %+v, want Bar and no Subject", q2Comp)
		}
	}

	// 2. Defect #3 (P3): Parity-shifted `.t.`/`.f.` offsets inside Request.t.a / Response.f.a
	//    (top-level and inside code blocks) must return nil at every column, while spaced
	//    `Request .t.` still hovers `.T.` and `Request.AND.Response` hovers both ambients.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			"/* Endpoint: R22Parity;",
			":PROCEDURE P;",
			"\t:DECLARE x, fn;",
			"\tx := Request.t.a;",
			"\tx := Request.f.a;",
			"\tx := Response.t.a;",
			"\tx := Response.f.a;",
			"\tfn := {|y| Request.t.a + y};",
			"\tfn := {|y| Response.f.a + y};",
			"\tx := Request .t.;",
			"\tx := Request .AND.Response;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r22_parity_ep.ssl"
		openDocument(s, uri, src)
		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{3, 6, len("Request.t.a")},
			{4, 6, len("Request.f.a")},
			{5, 6, len("Response.t.a")},
			{6, 6, len("Response.f.a")},
			{7, 12, len("Request.t.a")},
			{8, 12, len("Response.f.a")},
		} {
			for off := 0; off < tc.span; off++ {
				if h := hoverAt(s, uri, tc.line, tc.col+off); h != nil {
					t.Errorf("parity-shifted endpoint hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
		}
		if h := hoverAt(s, uri, 9, 14); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, ".T.") {
			t.Errorf("spaced Request .t. hover = %+v, want .T.", h)
		}
		if h := hoverAt(s, uri, 10, 6); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("Request .AND.Response hover on Request = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, uri, 10, 19); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLResponse") {
			t.Errorf("Request .AND.Response hover on Response = %+v, want SSLResponse", h)
		}
	}

	// 3. Defect #4 (P3): Undeclared `Request := CreateUdObject("Rules.DueRule");` and
	//    undeclared `Request := CreateUdObject({{"Foo", 1}});` in endpoint files must
	//    agree across hover and completion without leaking ambient SSLRequest members.
	{
		clsSrc := ":CLASS DueRule;\n:DECLARE sTag;\n:PROCEDURE Check;\n\t:RETURN .T.;\n:ENDPROC;\n"
		epClsSrc := strings.Join([]string{
			"/* Endpoint: R22Settled;",
			":PROCEDURE ClassShadow;",
			"\tRequest := CreateUdObject(\"Rules.DueRule\");",
			"\t:DECLARE z;",
			"\tz := Request:Check();",
			"\tz := Request:SaveInputStream();",
			"\tRequest:",
			":ENDPROC;",
			":PROCEDURE PlainAmbient;",
			"\t:DECLARE z;",
			"\tz := Request:SaveInputStream();",
			"\tRequest:",
			":ENDPROC;",
		}, "\n") + "\n"
		epUdoSrc := strings.Join([]string{
			"/* Endpoint: R22Udo;",
			":PROCEDURE UdoShadow;",
			"\tRequest := CreateUdObject({{\"Foo\", 1}});",
			"\t:DECLARE z;",
			"\tz := Request:Foo;",
			"\tz := Request:SaveInputStream();",
			"\tRequest:",
			":ENDPROC;",
			":PROCEDURE PlainAmbient;",
			"\t:DECLARE z;",
			"\tz := Request:SaveInputStream();",
			"\tRequest:",
			":ENDPROC;",
		}, "\n") + "\n"
		w := newClassWorkspace(t, map[string]string{
			"Rules/DueRule.ssl": clsSrc,
			"EndpointClass.ssl": epClsSrc,
			"EndpointUdo.ssl":   epUdoSrc,
		})
		s := w.s
		epClsURI := w.uri["EndpointClass.ssl"]
		epUdoURI := w.uri["EndpointUdo.ssl"]
		openDocument(s, epClsURI, epClsSrc)
		openDocument(s, epUdoURI, epUdoSrc)

		// ClassShadow: hover and completion both agree on Rules.DueRule (no SSLRequest).
		if h := hoverAt(s, epClsURI, 4, 16); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Check") {
			t.Errorf("ClassShadow Request:Check() hover = %+v, want Check", h)
		}
		if h := hoverAt(s, epClsURI, 5, 16); h != nil {
			t.Errorf("ClassShadow Request:SaveInputStream() leaked ambient hover: %+v", h)
		}
		clsComp := completeAt(s, epClsURI, 6, 9)
		if !hasLabel(clsComp, "Check") || !hasLabel(clsComp, "sTag") || hasLabel(clsComp, "SaveInputStream") {
			t.Errorf("ClassShadow Request: completions = %+v, want Check/sTag and no SaveInputStream", clsComp)
		}
		if h := hoverAt(s, epClsURI, 10, 16); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("ClassShadow sibling PlainAmbient Request:SaveInputStream() hover = %+v, want SSLRequest", h)
		}
		if ambComp := completeAt(s, epClsURI, 11, 9); !hasLabel(ambComp, "SaveInputStream") {
			t.Errorf("ClassShadow sibling PlainAmbient Request: completions missing SaveInputStream: %+v", ambComp)
		}

		// UdoShadow (undeclared): hover and completion both agree on UDObject {Foo}.
		if h := hoverAt(s, epUdoURI, 4, 14); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Foo") {
			t.Errorf("UdoShadow Request:Foo hover = %+v, want Foo", h)
		}
		if h := hoverAt(s, epUdoURI, 5, 16); h != nil {
			t.Errorf("UdoShadow Request:SaveInputStream() leaked ambient hover: %+v", h)
		}
		udoComp := completeAt(s, epUdoURI, 6, 9)
		if !hasLabel(udoComp, "Foo") || hasLabel(udoComp, "SaveInputStream") {
			t.Errorf("UdoShadow Request: completions = %+v, want Foo and no SaveInputStream", udoComp)
		}
		if h := hoverAt(s, epUdoURI, 10, 16); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("UdoShadow sibling PlainAmbient Request:SaveInputStream() hover = %+v, want SSLRequest", h)
		}
		if ambComp := completeAt(s, epUdoURI, 11, 9); !hasLabel(ambComp, "SaveInputStream") {
			t.Errorf("UdoShadow sibling PlainAmbient Request: completions missing SaveInputStream: %+v", ambComp)
		}
	}
}

// [spec feature.hover/A9] [spec feature.hover/A15] [spec feature.hover/A33] [spec feature.completion/A20]
func TestDecisionPass_Round23EndpointNumberGluedPropAssignBareReassignAndGluedBool(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #1 & #4 (P1/P3): Number-glued endpoint ambients (`o.2Request`,
	//    `GetObj().2Request`, `GetObj().t.2Request`) and glued `.t.`/`.f.` after
	//    non-identifier receivers (`Request.v2.t.a`, `GetObj().t.a`, `aRows[1].t.a`,
	//    `(o).t.a`, `o.v2.t.a`) must return nil hover, while `GetObj() .t.` hovers `.T.`.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			"/* Endpoint: R23Glued;",
			":PROCEDURE P;",
			"\t:DECLARE o, aRows, x;",
			"\tx := o.2Request;",
			"\tx := GetObj().2Request;",
			"\tx := GetObj().t.2Request;",
			"\tx := Request.v2.t.a;",
			"\tx := GetObj().t.a;",
			"\tx := aRows[1].t.a;",
			"\tx := (o).t.a;",
			"\tx := o.v2.t.a;",
			"\tx := GetObj() .t.;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r23_glued.ssl"
		openDocument(s, uri, src)

		for _, tc := range []struct {
			line int
			col  int
			span int
		}{
			{3, 9, len("Request")},
			{4, 16, len("Request")},
			{5, 18, len("Request")},
			{6, 6, len("Request.v2.t.a")},
			{7, 14, len(".t.a")},
			{8, 14, len(".t.a")},
			{9, 9, len(".t.a")},
			{10, 10, len(".t.a")},
		} {
			for off := 0; off < tc.span; off++ {
				if h := hoverAt(s, uri, tc.line, tc.col+off); h != nil {
					t.Errorf("R23 glued hover(%d,%d) leaked %+v, want nil", tc.line, tc.col+off, h)
				}
			}
		}
		if h := hoverAt(s, uri, 11, 16); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, ".T.") {
			t.Errorf("spaced GetObj() .t. hover = %+v, want .T.", h)
		}
	}

	// 2. Defect #2 (P2): `oOuter:Request := CreateUdObject({{"LeakProp", 1}});` must NOT
	//    poison Request hover or completion in enclosing or sibling procedures, and
	//    `oOuter:oTarget := CreateUdObject(...)` / `oSrc:clone()` must not poison oTarget.
	{
		s := NewSSLServer()
		epSrc := strings.Join([]string{
			"/* Endpoint: R23PropAssign;",
			":PROCEDURE G;",
			"\t:DECLARE oOuter;",
			"\toOuter:Request := CreateUdObject({{\"LeakProp\", 1}});",
			"\t:RETURN Request:LeakProp;",
			"\tRequest:",
			":ENDPROC;",
			":PROCEDURE B;",
			"\t:RETURN Request:LeakProp;",
			"\tRequest:",
			":ENDPROC;",
		}, "\n") + "\n"
		epURI := "file:///r23_propassign_ep.ssl"
		openDocument(s, epURI, epSrc)
		if h := hoverAt(s, epURI, 4, 18); h != nil {
			t.Errorf("G Request:LeakProp leaked: %+v", h)
		}
		if h := hoverAt(s, epURI, 8, 18); h != nil {
			t.Errorf("B Request:LeakProp leaked from G: %+v", h)
		}
		if comp := completeAt(s, epURI, 5, 9); !hasLabel(comp, "SaveInputStream") || hasLabel(comp, "LeakProp") {
			t.Errorf("G Request: completions = %+v, want SaveInputStream and no LeakProp", comp)
		}
		if comp := completeAt(s, epURI, 9, 9); !hasLabel(comp, "SaveInputStream") || hasLabel(comp, "LeakProp") {
			t.Errorf("B Request: completions = %+v, want SaveInputStream and no LeakProp", comp)
		}

		nonEpSrc := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE oOuter, oSrc, oTarget;",
			"\toSrc := CreateUdObject({{\"FromSrc\", 1}});",
			"\toOuter:oTarget := CreateUdObject({{\"FromDict\", 1}});",
			"\toTarget:FromDict;",
			"\toTarget:",
			":ENDPROC;",
			":PROCEDURE Q;",
			"\t:DECLARE oOuter, oSrc, oTarget;",
			"\toSrc := CreateUdObject({{\"FromSrc\", 1}});",
			"\toOuter:oTarget := oSrc:clone();",
			"\toTarget:FromSrc;",
			"\toTarget:",
			":ENDPROC;",
		}, "\n") + "\n"
		nonEpURI := "file:///r23_propassign_nonep.ssl"
		openDocument(s, nonEpURI, nonEpSrc)
		if h := hoverAt(s, nonEpURI, 4, 10); h != nil {
			t.Errorf("P oTarget:FromDict leaked: %+v", h)
		}
		if comp := completeAt(s, nonEpURI, 5, 9); len(comp) != 0 {
			t.Errorf("P oTarget: completions = %+v, want empty", comp)
		}
		if h := hoverAt(s, nonEpURI, 11, 10); h != nil {
			t.Errorf("Q oTarget:FromSrc leaked: %+v", h)
		}
		if comp := completeAt(s, nonEpURI, 12, 9); len(comp) != 0 {
			t.Errorf("Q oTarget: completions = %+v, want empty", comp)
		}
	}

	// 3. Defect #3 (P3): Bare `Request`/`Response` hover must return nil when reassigned
	//    without `:DECLARE` (class, built-in, UDObject, scalar, top-level, same-line proc A,
	//    and code block inside reassigned proc), while unshadowed siblings keep SSLRequest.
	{
		clsSrc := ":CLASS DueRule;\n:DECLARE sTag;\n:PROCEDURE Check;\n\t:RETURN .T.;\n:ENDPROC;\n"
		epCls := strings.Join([]string{
			"/* Endpoint: R23BareCls;",
			":PROCEDURE Re;",
			"\tRequest := CreateUdObject(\"Rules.DueRule\");",
			"\t:RETURN Request:Check();",
			":ENDPROC;",
			":PROCEDURE Un;",
			"\t:RETURN Request;",
			":ENDPROC;",
		}, "\n") + "\n"
		epBuiltin := strings.Join([]string{
			"/* Endpoint: R23BareBuiltin;",
			":PROCEDURE A; Request := Email{}; :RETURN Request; :ENDPROC; :PROCEDURE B; :RETURN Request; :ENDPROC;",
			":PROCEDURE Udo;",
			"\tResponse := CreateUdObject({{\"Bar\", 1}});",
			"\t:RETURN Response:Bar;",
			":ENDPROC;",
			":PROCEDURE Scalar;",
			"\tRequest := 42;",
			"\t:DECLARE fn;",
			"\tfn := {|y| Request + y};",
			"\t:RETURN Request;",
			":ENDPROC;",
		}, "\n") + "\n"
		epTop := "/* Endpoint: R23BareTop;\nRequest := CreateUdObject(\"Rules.DueRule\");\n:RETURN Request;\n"

		w := newClassWorkspace(t, map[string]string{
			"Rules/DueRule.ssl": clsSrc,
			"EpCls.ssl":         epCls,
			"EpBuiltin.ssl":     epBuiltin,
			"EpTop.ssl":         epTop,
		})
		s := w.s
		openDocument(s, w.uri["EpCls.ssl"], epCls)
		openDocument(s, w.uri["EpBuiltin.ssl"], epBuiltin)
		openDocument(s, w.uri["EpTop.ssl"], epTop)

		if h := hoverAt(s, w.uri["EpCls.ssl"], 3, 11); h != nil {
			t.Errorf("EpCls bare Request leaked ambient hover: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpCls.ssl"], 6, 11); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("EpCls unshadowed bare Request = %+v, want SSLRequest", h)
		}

		l1 := strings.Split(epBuiltin, "\n")[1]
		aRet := strings.Index(l1, ":RETURN Request;") + len(":RETURN ")
		bRet := strings.LastIndex(l1, ":RETURN Request;") + len(":RETURN ")
		if h := hoverAt(s, w.uri["EpBuiltin.ssl"], 1, aRet+2); h != nil {
			t.Errorf("EpBuiltin same-line A bare Request leaked ambient hover: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpBuiltin.ssl"], 1, bRet+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("EpBuiltin same-line B bare Request = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, w.uri["EpBuiltin.ssl"], 4, 11); h != nil {
			t.Errorf("EpBuiltin Udo bare Response leaked ambient hover: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpBuiltin.ssl"], 9, 14); h != nil {
			t.Errorf("EpBuiltin Scalar code-block bare Request leaked ambient hover: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpBuiltin.ssl"], 10, 11); h != nil {
			t.Errorf("EpBuiltin Scalar bare Request leaked ambient hover: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpTop.ssl"], 2, 10); h != nil {
			t.Errorf("EpTop top-level reassigned bare Request leaked ambient hover: %+v", h)
		}
	}
}

// [spec diag.unknown_procedure] [spec feature.hover/A9] [spec feature.completion/A3] [spec feature.completion/A24]
func TestDecisionPass_Round24InlineClassDiagChainedReceiversAndDotGluedAssign(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	defAt := func(s *SSLServer, uri string, line, col int) any {
		d, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleDefinition(%d,%d) error: %v", line, col, err)
		}
		return d
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Finding #1 (P1): :BEGININLINECODE bodies holding :PUBLIC, :ENDPROC, or
	//    Request := CreateUdObject(...) must not silence unknown_procedure or hijack
	//    endpoint Request across diagnostics, hover, definition, and completion.
	{
		clsSrc := ":CLASS DueRule;\n:DECLARE sTag;\n:PROCEDURE Check;\n\t:RETURN .T.;\n:ENDPROC;\n"
		baseSrc := ":CLASS BaseRule;\n:DECLARE nDays;\n:PROCEDURE Days;\n\t:RETURN nDays;\n:ENDPROC;\n"
		childSrc := ":CLASS ChildAdv;\n:INHERIT Rules.BaseRule;\n:PROCEDURE Own;\n\t:DECLARE oOuter;\n\toOuter:Me:\n\toOuter:Base:\n:ENDPROC;\n"
		pubCaller := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE oRule;",
			"\toRule := CreateUdObject(\"Rules.DueRule\");",
			"\t:RETURN oRule:NoSuchMethod() + oRule:Check();",
			":ENDPROC;",
			":BEGININLINECODE Q;",
			":PUBLIC oRule;",
			":ENDINLINECODE;",
		}, "\n") + "\n"
		endCaller := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE oRule;",
			"\toRule := CreateUdObject(\"Rules.DueRule\");",
			"\t:BEGININLINECODE Q;",
			"\t:ENDPROC;",
			"\t:ENDINLINECODE;",
			"\t:RETURN oRule:NoSuchMethod() + oRule:Check();",
			":ENDPROC;",
		}, "\n") + "\n"
		epInline := strings.Join([]string{
			"/* Endpoint: EpDiag;",
			":DECLARE sPath;",
			"sPath := Request:SaveInputStream();",
			"sPath := Request:Check();",
			"Request:",
			":BEGININLINECODE Q;",
			"Request := CreateUdObject(\"Rules.DueRule\");",
			":ENDINLINECODE;",
		}, "\n") + "\n"
		epDotAssign := strings.Join([]string{
			"/* Endpoint: EpDot;",
			":PROCEDURE P;",
			"\t:DECLARE o, oTarget, sPath;",
			"\to.t.Request := 42;",
			"\to.b.Request := CreateUdObject(\"Rules.DueRule\");",
			"\to.t.oTarget := CreateUdObject({{\"LeakFromDotT\", 1}});",
			"\to.t.oTarget := Email{};",
			"\to.t.oTarget:AugLeak := 1;",
			"\tsPath := Request:SaveInputStream();",
			"\tsPath := oTarget:LeakFromDotT + oTarget:Subject + oTarget:AugLeak;",
			"\tRequest:",
			"\toTarget:",
			":ENDPROC;",
		}, "\n") + "\n"

		w := newClassWorkspace(t, map[string]string{
			"Rules/DueRule.ssl":  clsSrc,
			"Rules/BaseRule.ssl": baseSrc,
			"ChildAdv.ssl":       childSrc,
			"PubCaller.ssl":      pubCaller,
			"EndCaller.ssl":      endCaller,
			"EpInline.ssl":       epInline,
			"EpDotAssign.ssl":    epDotAssign,
		})
		s := w.s
		for _, name := range []string{"ChildAdv.ssl", "PubCaller.ssl", "EndCaller.ssl", "EpInline.ssl", "EpDotAssign.ssl"} {
			openDocument(s, w.uri[name], w.text[name])
		}

		// PubCaller and EndCaller must BOTH emit unknown_procedure on NoSuchMethod and hover/def Check.
		for _, tc := range []struct {
			file string
			line int
		}{
			{"PubCaller.ssl", 3},
			{"EndCaller.ssl", 6},
		} {
			_, _, diags, _, _ := s.computeDiagnostics(w.uri[tc.file])
			foundUnknown := false
			for _, d := range diags {
				if d.Code == "unknown_procedure" {
					foundUnknown = true
				}
			}
			if !foundUnknown {
				t.Errorf("%s: inline block silenced unknown_procedure: diags=%+v", tc.file, diags)
			}
			lineText := strings.Split(w.text[tc.file], "\n")[tc.line]
			col := strings.Index(lineText, "Check") + 2
			if h := hoverAt(s, w.uri[tc.file], tc.line, col); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Check") {
				t.Errorf("%s: oRule:Check() hover = %+v, want Check", tc.file, h)
			}
			if def := defAt(s, w.uri[tc.file], tc.line, col); def == nil {
				t.Errorf("%s: oRule:Check() definition = nil, want DueRule:Check", tc.file)
			}
		}

		// EpInline: zero unknown_procedure on Request:SaveInputStream(), bare/member Request stays SSLRequest.
		_, _, epInDiags, _, _ := s.computeDiagnostics(w.uri["EpInline.ssl"])
		for _, d := range epInDiags {
			if d.Code == "unknown_procedure" {
				t.Errorf("EpInline false unknown_procedure from inline block: %+v", d)
			}
		}
		if h := hoverAt(s, w.uri["EpInline.ssl"], 2, 11); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("EpInline bare Request hover = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, w.uri["EpInline.ssl"], 2, 20); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("EpInline Request:SaveInputStream() hover = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, w.uri["EpInline.ssl"], 3, 19); h != nil {
			t.Errorf("EpInline Request:Check() leaked inline DueRule: %+v", h)
		}
		if comp := completeAt(s, w.uri["EpInline.ssl"], 4, 8); !hasLabel(comp, "SaveInputStream") || hasLabel(comp, "Check") {
			t.Errorf("EpInline Request: completions = %+v, want SaveInputStream and no Check", comp)
		}

		// ChildAdv: oOuter:Me: and oOuter:Base: must return empty completion list.
		if comp := completeAt(s, w.uri["ChildAdv.ssl"], 4, 11); len(comp) != 0 {
			t.Errorf("oOuter:Me: completions = %+v, want empty", comp)
		}
		if comp := completeAt(s, w.uri["ChildAdv.ssl"], 5, 13); len(comp) != 0 {
			t.Errorf("oOuter:Base: completions = %+v, want empty", comp)
		}

		// EpDotAssign (Finding #3): o.t.Request / o.b.Request / o.t.oTarget must not poison Request or oTarget.
		_, _, epDotDiags, _, _ := s.computeDiagnostics(w.uri["EpDotAssign.ssl"])
		for _, d := range epDotDiags {
			if d.Code == "unknown_procedure" {
				t.Errorf("EpDotAssign false unknown_procedure: %+v", d)
			}
		}
		if h := hoverAt(s, w.uri["EpDotAssign.ssl"], 8, 12); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("EpDotAssign bare Request hover = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, w.uri["EpDotAssign.ssl"], 8, 22); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("EpDotAssign Request:SaveInputStream() hover = %+v, want SSLRequest", h)
		}
		l9 := strings.Split(epDotAssign, "\n")[9]
		for _, mem := range []string{"LeakFromDotT", "Subject", "AugLeak"} {
			if h := hoverAt(s, w.uri["EpDotAssign.ssl"], 9, strings.Index(l9, mem)+2); h != nil {
				t.Errorf("EpDotAssign oTarget:%s leaked: %+v", mem, h)
			}
		}
		if comp := completeAt(s, w.uri["EpDotAssign.ssl"], 10, 9); !hasLabel(comp, "SaveInputStream") || hasLabel(comp, "Check") {
			t.Errorf("EpDotAssign Request: completions = %+v, want SaveInputStream and no Check", comp)
		}
		if comp := completeAt(s, w.uri["EpDotAssign.ssl"], 11, 9); len(comp) != 0 {
			t.Errorf("EpDotAssign oTarget: completions = %+v, want empty", comp)
		}
	}

	// 2. Finding #2 (P2) & #4 (P3): Chained & dot/number-glued receivers across hover,
	//    definition, completion (including code blocks), plus `Request.2_3` and glued `.t.`.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			"/* Endpoint: EpChain;",
			":PROCEDURE P;",
			"\t:DECLARE oOuter, oMail, oObj, o, x, fn;",
			"\toMail := Email{};",
			"\toObj := CreateUdObject({{\"Name\", \"x\"}});",
			"\tx := oOuter:Request:SaveInputStream();",
			"\tx := oOuter:oMail:Subject;",
			"\tx := oOuter:oObj:Name;",
			"\tfn := {|y| oOuter:oMail:Subject + oOuter:Request:SaveInputStream() + y};",
			"\tx := o.2Request:SaveInputStream();",
			"\tx := o.b.Request:SaveInputStream();",
			"\tx := o.t.Request:SaveInputStream();",
			"\tx := o.b.oMail:Subject;",
			"\tx := o.b.oObj:Name;",
			"\tx := o.2oObj:Name;",
			"\toOuter:Request:",
			"\toOuter:oMail:",
			"\toOuter:oObj:",
			"\toOuter:Email:",
			"\toOuter:Email{",
			"\to.2Request:",
			"\to.b.Request:",
			"\to.b.oMail:",
			"\to.b.oObj:",
			"\tx := Request.2_3 + Request.2;",
			"\tx := Email{}.t. + \"abc\".t. + o.b..t. + o .t.NIL;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r24_chain.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")

		// Hover on chained/dot-glued member accesses (lines 5..14) must all return nil.
		for _, tc := range []struct {
			line int
			sub  string
		}{
			{5, "SaveInputStream"},
			{6, "Subject"},
			{7, "Name"},
			{8, "Subject"},
			{8, "SaveInputStream"},
			{9, "SaveInputStream"},
			{10, "SaveInputStream"},
			{11, "SaveInputStream"},
			{12, "Subject"},
			{13, "Name"},
			{14, "Name"},
		} {
			col := strings.Index(lines[tc.line], tc.sub) + 2
			if h := hoverAt(s, uri, tc.line, col); h != nil {
				t.Errorf("chained/dot-glued hover line %d (%s) leaked: %+v", tc.line, tc.sub, h)
			}
		}
		if d := defAt(s, uri, 7, strings.Index(lines[7], "Name")+1); d != nil {
			t.Errorf("oOuter:oObj:Name definition leaked: %+v", d)
		}
		if d := defAt(s, uri, 13, strings.Index(lines[13], "Name")+1); d != nil {
			t.Errorf("o.b.oObj:Name definition leaked: %+v", d)
		}

		// Completion after chained/dot-glued receivers (lines 15..23) must return empty
		// (for `{`, never Email constructor completions).
		for l := 15; l <= 23; l++ {
			col := len(lines[l])
			comp := completeAt(s, uri, l, col)
			if l == 19 {
				if hasLabel(comp, "Email") && len(comp) <= 5 {
					t.Errorf("oOuter:Email{ leaked Email constructor completions: %+v", comp)
				}
			} else if len(comp) != 0 {
				t.Errorf("line %d (%s) completions = %+v, want empty", l, strings.TrimSpace(lines[l]), comp)
			}
		}

		// Line 24: Request.2_3 and Request.2 must return nil on Request.
		for off := 0; off < len("Request"); off++ {
			if h := hoverAt(s, uri, 24, 6+off); h != nil {
				t.Errorf("Request.2_3 hover(%d) leaked: %+v", off, h)
			}
			if h := hoverAt(s, uri, 24, 20+off); h != nil {
				t.Errorf("Request.2 hover(%d) leaked: %+v", off, h)
			}
		}
		// Line 25: Email{}.t., "abc".t., o.b..t., o .t.NIL must return nil on every col of `.t.`.
		for _, sub := range []string{"Email{}.t.", `"abc".t.`, "o.b..t.", "o .t.NIL"} {
			start := strings.Index(lines[25], sub) + strings.Index(sub, ".t.")
			for off := 0; off < 3; off++ {
				if h := hoverAt(s, uri, 25, start+off); h != nil {
					t.Errorf("glued %s hover(%d) leaked: %+v", sub, off, h)
				}
			}
		}
	}
}

// [spec feature.completion/A21] [spec feature.completion/A24] [spec feature.completion/A28] [spec feature.hover/A9] [spec diag.glued_logical_operator]
func TestDecisionPass_Round25SettledCompletionDottedReceiversSkipArgsAndGluedLogical(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	defAt := func(s *SSLServer, uri string, line, col int) any {
		d, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleDefinition(%d,%d) error: %v", line, col, err)
		}
		return d
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
			Context: &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindInvoked},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #1 (P2): Unfinished `Me:` / `Request:` on an earlier line must NOT
	//    break settled user-class completion on `oRule:` on the next line, while
	//    same-line `oOuter:oRule:` stays empty.
	{
		clsSrc := ":CLASS DueRule;\n:DECLARE sTag;\n:PROCEDURE Check;\n\t:RETURN Me:sTag;\n:ENDPROC;\n"
		clsUser := strings.Join([]string{
			":CLASS RushDueRule;",
			":PROCEDURE P;",
			"\t:DECLARE oRule, oOuter;",
			"\toRule := CreateUdObject(\"Rules.DueRule\");",
			"\tMe:",
			"\toRule:",
			"\toOuter:oRule:",
			":ENDPROC;",
		}, "\n") + "\n"
		epUser := strings.Join([]string{
			"/* Endpoint: EpRule;",
			":PROCEDURE P;",
			"\t:DECLARE oRule, oMail, o, x;",
			"\toRule := CreateUdObject(\"Rules.DueRule\");",
			"\toMail := Email{};",
			"\tRequest:",
			"\toRule:",
			"\tx := o.AND.Request:SaveInputStream();",
			"\tx := o.AND.oMail:Subject;",
			"\tx := o.AND.oRule:Check();",
			"\to.AND.Request:",
			"\tx := o.AND.Request;",
			"\tx := Request.AND.Response;",
			"\tx := o .AND.Request:SaveInputStream();",
			"\tx := o .AND.Request;",
			"\tx := Request.;",
			":ENDPROC;",
		}, "\n") + "\n"
		w := newClassWorkspace(t, map[string]string{
			"Rules/DueRule.ssl": clsSrc,
			"RushDueRule.ssl":   clsUser,
			"EpRule.ssl":        epUser,
		})
		s := w.s
		openDocument(s, w.uri["RushDueRule.ssl"], clsUser)
		openDocument(s, w.uri["EpRule.ssl"], epUser)

		if comp := completeAt(s, w.uri["RushDueRule.ssl"], 5, 7); !hasLabel(comp, "sTag") || !hasLabel(comp, "Check") {
			t.Errorf("Me:\\n\\toRule: completions = %+v, want sTag and Check", comp)
		}
		if comp := completeAt(s, w.uri["RushDueRule.ssl"], 6, 14); len(comp) != 0 {
			t.Errorf("same-line oOuter:oRule: completions = %+v, want empty", comp)
		}
		if comp := completeAt(s, w.uri["EpRule.ssl"], 6, 7); !hasLabel(comp, "sTag") || !hasLabel(comp, "Check") {
			t.Errorf("Request:\\n\\toRule: completions = %+v, want sTag and Check", comp)
		}

		// Defect #4 (P2): Glued-left `.AND.` chains return nil/empty across hover, def, completion.
		epLines := strings.Split(epUser, "\n")
		if h := hoverAt(s, w.uri["EpRule.ssl"], 7, strings.Index(epLines[7], "SaveInputStream")+2); h != nil {
			t.Errorf("o.AND.Request:SaveInputStream() leaked: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpRule.ssl"], 8, strings.Index(epLines[8], "Subject")+2); h != nil {
			t.Errorf("o.AND.oMail:Subject leaked: %+v", h)
		}
		checkCol := strings.Index(epLines[9], "Check") + 2
		if h := hoverAt(s, w.uri["EpRule.ssl"], 9, checkCol); h != nil {
			t.Errorf("o.AND.oRule:Check() hover leaked: %+v", h)
		}
		if d := defAt(s, w.uri["EpRule.ssl"], 9, checkCol); d != nil {
			t.Errorf("o.AND.oRule:Check() definition leaked: %+v", d)
		}
		if comp := completeAt(s, w.uri["EpRule.ssl"], 10, len(epLines[10])); len(comp) != 0 {
			t.Errorf("o.AND.Request: completions = %+v, want empty", comp)
		}
		if h := hoverAt(s, w.uri["EpRule.ssl"], 11, strings.Index(epLines[11], "Request")+2); h != nil {
			t.Errorf("bare o.AND.Request leaked: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpRule.ssl"], 12, 6); h != nil {
			t.Errorf("glued Request.AND.Response on Request leaked: %+v", h)
		}
		if h := hoverAt(s, w.uri["EpRule.ssl"], 12, 18); h != nil {
			t.Errorf("glued Request.AND.Response on Response leaked: %+v", h)
		}
		// Positive spaced-left controls still work!
		if h := hoverAt(s, w.uri["EpRule.ssl"], 13, strings.Index(epLines[13], "SaveInputStream")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("spaced o .AND.Request:SaveInputStream() = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, w.uri["EpRule.ssl"], 14, strings.Index(epLines[14], "Request")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("spaced o .AND.Request = %+v, want SSLRequest", h)
		}
		// Defect #5 (P3): trailing bare dot `Request.;` must not hover ambient SSLRequest.
		if h := hoverAt(s, w.uri["EpRule.ssl"], 15, 7); h != nil {
			t.Errorf("Request.; leaked ambient hover: %+v", h)
		}
	}

	// 2. Defect #2 (P2): Explicit completion after dotted receivers (`a.b:`, `a.b:Su`,
	//    `a.v2:`, `a.v2:Su`, `o.prop:`, `o.prop:Su`, `o.2.Request:`, `o.2.Request:Sa`,
	//    `o.2.oMail:`, `o.2.oRule:`, `NIL:`, `NIL:To`) must return [] instead of dumping
	//    general completions, while whitespace-preceded `:` keeps keyword completions.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			"/* Endpoint: EpDotted;",
			":PROCEDURE P;",
			"\t:DECLARE o, a.b, a.v2;",
			"\ta.b:",
			"\ta.b:Su",
			"\ta.v2:",
			"\ta.v2:Su",
			"\to.prop:",
			"\to.prop:Su",
			"\to.2.Request:",
			"\to.2.Request:Sa",
			"\to.2.oMail:",
			"\to.2.oRule:",
			"\tNIL:",
			"\tNIL:To",
			"\t:",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r25_dotted_comp.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")
		for l := 3; l <= 14; l++ {
			if comp := completeAt(s, uri, l, len(lines[l])); len(comp) != 0 {
				t.Errorf("explicit completion on line %d (%s) returned %d items, want 0", l, strings.TrimSpace(lines[l]), len(comp))
			}
		}
		if comp := completeAt(s, uri, 15, len(lines[15])); !hasLabel(comp, ":IF") {
			t.Errorf("SOL/whitespace ':' completion missing :IF keyword: len=%d", len(comp))
		}
	}

	// 3. Defect #3 (P2): Live hover with skipped comma `{sA,, oSrc}` and compound args.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE oSrc, sA;",
			"\toSrc := CreateUdObject({{\"SrcProp\", \"hello\"}});",
			"\tDoProc(\"TargetSkip\", {sA,, oSrc});",
			"\tDoProc(\"TargetMember\", {oSrc:SubProp});",
			":ENDPROC;",
			":PROCEDURE TargetSkip;",
			"\t:PARAMETERS p1, p2, p3;",
			"\t:DECLARE z;",
			"\tz := p2:SrcProp + p3:SrcProp;",
			":ENDPROC;",
			":PROCEDURE TargetMember;",
			"\t:PARAMETERS pm;",
			"\t:DECLARE z;",
			"\tz := pm:SrcProp;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r25_skiparg.ssl"
		openDocument(s, uri, src)
		l9 := strings.Split(src, "\n")[9]
		if h := hoverAt(s, uri, 9, strings.Index(l9, "SrcProp")+2); h != nil {
			t.Errorf("TargetSkip p2:SrcProp leaked skipped arg shape: %+v", h)
		}
		if h := hoverAt(s, uri, 9, strings.LastIndex(l9, "SrcProp")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SrcProp") {
			t.Errorf("TargetSkip p3:SrcProp = %+v, want SrcProp", h)
		}
		if h := hoverAt(s, uri, 14, 10); h != nil {
			t.Errorf("TargetMember pm:SrcProp leaked compound arg shape: %+v", h)
		}
	}
}

// [spec feature.completion/A21] [spec feature.completion/A24] [spec feature.hover/A9] [spec feature.hover/A15] [spec feature.rename]
func TestDecisionPass_Round26TrailingDotAmbientCodeBlockCompAndDoProcReceiver(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
			Context: &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindInvoked},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #2 (P2) & #5 (P3): Trailing-dot Request chains & glued operator/keyword/NIL
	//    must return nil hover across all characters.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			"/* Endpoint: EpR26;",
			":PROCEDURE P;",
			"\t:DECLARE o, b, x, fn;",
			"\tx := Request.b.;",
			"\tx := Request.b.t.;",
			"\tx := Request.b.c.;",
			"\tx := Request.b..;",
			"\tx := Request.v2.;",
			"\tfn := {|z| o.b. + o.b.t. + Request.b. + o + z};",
			"\tx := Request.AND.Response;",
			"\t:IF.NOT.b;",
			"\t:RETURN.T.;",
			"\tx := NIL.b + NIL.;",
			"\tx := o.AND..t.;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r26_ep_trail.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")

		for l := 3; l <= 7; l++ {
			for off := 0; off < len("Request"); off++ {
				if h := hoverAt(s, uri, l, 6+off); h != nil {
					t.Errorf("trailing-dot endpoint hover line %d col %d leaked: %+v", l, 6+off, h)
				}
			}
		}
		reqIdx := strings.Index(lines[8], "Request")
		for off := 0; off < len("Request"); off++ {
			if h := hoverAt(s, uri, 8, reqIdx+off); h != nil {
				t.Errorf("code-block Request.b. hover leaked: %+v", h)
			}
		}
		// Glued `.AND.`, `:IF.NOT.`, `:RETURN.T.`, `NIL.b`, `NIL.`, `o.AND..t.` all return nil.
		if h := hoverAt(s, uri, 9, strings.Index(lines[9], ".AND.")+2); h != nil {
			t.Errorf("Request.AND.Response on .AND. leaked: %+v", h)
		}
		if h := hoverAt(s, uri, 10, strings.Index(lines[10], ".NOT.")+2); h != nil {
			t.Errorf(":IF.NOT.b on .NOT. leaked: %+v", h)
		}
		for off := 0; off < len(":RETURN.T."); off++ {
			if h := hoverAt(s, uri, 11, 1+off); h != nil {
				t.Errorf(":RETURN.T. col %d leaked: %+v", 1+off, h)
			}
		}
		for off := 0; off < len("NIL.b"); off++ {
			if h := hoverAt(s, uri, 12, 6+off); h != nil {
				t.Errorf("NIL.b col %d leaked: %+v", 6+off, h)
			}
		}
		for off := 0; off < len("o.AND..t."); off++ {
			if h := hoverAt(s, uri, 13, 6+off); h != nil {
				t.Errorf("o.AND..t. col %d leaked: %+v", 6+off, h)
			}
		}
	}

	// 2. Defect #3 (P2): `oOuter:DoProc(...)` and `o.AND.DoProc(...)` must NOT leak
	//    UDObject shapes into hover or completion of the target procedure's parameter.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE Caller;",
			"\t:DECLARE oSrc, oOuter, o;",
			"\toSrc := CreateUdObject({{\"SrcProp\", \"hello\"}});",
			"\toOuter:DoProc(\"TargetMethodCall\", {oSrc});",
			"\to.AND.DoProc(\"TargetGluedCall\", {oSrc});",
			":ENDPROC;",
			":PROCEDURE TargetMethodCall;",
			"\t:PARAMETERS pmc;",
			"\t:RETURN pmc:SrcProp;",
			"\tpmc:",
			":ENDPROC;",
			":PROCEDURE TargetGluedCall;",
			"\t:PARAMETERS pgc;",
			"\t:RETURN pgc:SrcProp;",
			"\tpgc:",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r26_doproc.ssl"
		openDocument(s, uri, src)
		if h := hoverAt(s, uri, 8, 15); h != nil {
			t.Errorf("TargetMethodCall pmc:SrcProp leaked: %+v", h)
		}
		if comp := completeAt(s, uri, 9, 5); len(comp) != 0 {
			t.Errorf("TargetMethodCall pmc: completions = %+v, want empty", comp)
		}
		if h := hoverAt(s, uri, 13, 15); h != nil {
			t.Errorf("TargetGluedCall pgc:SrcProp leaked: %+v", h)
		}
		if comp := completeAt(s, uri, 14, 5); len(comp) != 0 {
			t.Errorf("TargetGluedCall pgc: completions = %+v, want empty", comp)
		}
	}

	// 3. Defect #4 (P2): Explicit completion after `{|a| a}:`, `{|a| a}:Su`, `o.2:`, `o.2:Su`,
	//    `o.b.:`, `o.b.:Su`, `o.:`, `o.:Su`, `o.t.:`, `o.t.:Su`, `o.AND.:`, `o.AND.:Su`
	//    must return [] (not 525 general completions), while SOL/whitespace `:` keeps keywords.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE o;",
			"\t{|a| a}:",
			"\t{|a| a}:Su",
			"\to.2:",
			"\to.2:Su",
			"\to.b.:",
			"\to.b.:Su",
			"\to.:",
			"\to.:Su",
			"\to.t.:",
			"\to.t.:Su",
			"\to.AND.:",
			"\to.AND.:Su",
			"\t:",
			"\t:RETU",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r26_comp_recv.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")
		for l := 2; l <= 13; l++ {
			if comp := completeAt(s, uri, l, len(lines[l])); len(comp) != 0 {
				t.Errorf("explicit completion line %d (%s) returned %d items, want 0", l, strings.TrimSpace(lines[l]), len(comp))
			}
		}
		if comp := completeAt(s, uri, 14, len(lines[14])); !hasLabel(comp, ":IF") {
			t.Errorf("SOL ':' missing :IF keyword: len=%d", len(comp))
		}
		if comp := completeAt(s, uri, 15, len(lines[15])); !hasLabel(comp, ":RETURN") {
			t.Errorf("SOL ':RETU' missing :RETURN keyword: len=%d", len(comp))
		}
	}
}

// [spec diag.glued_logical_operator] [spec feature.completion/A24] [spec feature.hover/A9] [spec feature.signature_help] [spec feature.call_graph]
func TestDecisionPass_Round27CodeBlockEndpointDotNumCompAndGluedCalls(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	defAt := func(s *SSLServer, uri string, line, col int) any {
		d, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleDefinition(%d,%d) error: %v", line, col, err)
		}
		return d
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
			Context: &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindInvoked},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #1 (P2) & #4 (P3): Endpoint code blocks `{|x|.NOT.Request}`,
	//    `{|x|.NOT.Request:QueryString}`, `{|x|.NOT.x}`, `{|x|.NOT.b}`, `{|x|.NOT.Empty(x)}`
	//    must preserve hover, while `Request.b..AND.Response` returns nil across all parts.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			"/* Endpoint: EpR27;",
			":PROCEDURE P;",
			"\t:DECLARE b, fn1, fn2, fn3, fn4, x;",
			"\tb := .T.;",
			"\tfn1 := {|x|.NOT.Request};",
			"\tfn2 := {|x|.NOT.Request:SaveInputStream()};",
			"\tfn3 := {|x|.NOT.Empty(x) .AND. .NOT.b};",
			"\tfn4 := {|x|.NOT.x};",
			"\tx := Request.b..AND.Response;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r27_ep_cb.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")

		if h := hoverAt(s, uri, 4, strings.Index(lines[4], "Request")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("{|x|.NOT.Request} hover = %+v, want SSLRequest", h)
		}
		if h := hoverAt(s, uri, 4, strings.Index(lines[4], ".NOT.")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, ".NOT.") {
			t.Errorf("{|x|.NOT.Request} .NOT. hover = %+v, want .NOT.", h)
		}
		if h := hoverAt(s, uri, 5, strings.Index(lines[5], "SaveInputStream")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "SSLRequest") {
			t.Errorf("{|x|.NOT.Request:SaveInputStream()} hover = %+v, want SSLRequest member", h)
		}
		if h := hoverAt(s, uri, 6, strings.Index(lines[6], "Empty")+2); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "Empty") {
			t.Errorf("{|x|.NOT.Empty(x)} hover = %+v, want Empty", h)
		}
		if h := hoverAt(s, uri, 6, strings.LastIndex(lines[6], "b")); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "b") {
			t.Errorf("{|x|... .NOT.b} hover = %+v, want variable b", h)
		}
		if h := hoverAt(s, uri, 7, strings.LastIndex(lines[7], "x")); h == nil || !strings.Contains(h.Contents.(protocol.MarkupContent).Value, "x") {
			t.Errorf("{|x|.NOT.x} hover on body x = %+v, want parameter x", h)
		}
		// `Request.b..AND.Response` must return nil everywhere.
		startCol := strings.Index(lines[8], "Request")
		for off := 0; off < len("Request.b..AND.Response"); off++ {
			if h := hoverAt(s, uri, 8, startCol+off); h != nil {
				t.Errorf("Request.b..AND.Response col %d leaked: %+v", startCol+off, h)
			}
		}
	}

	// 2. Defect #2 (P2): Explicit completion after dot-number and chained-dot receivers
	//    (`o.b.2:`, `o.b.2.:`, `o.b.2.5:`, `o.t.2:`, `o.AND.2:`, `o.v2.3:`, `GetObj().2:`,
	//    `a[1].2:`, `{|a| a}.2:`, `Email{}.2:`, `NIL.2:`, and their `:Su` forms) must return [].
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE o, a;",
			"\to.b.2:",
			"\to.b.2:Su",
			"\to.b.2.:",
			"\to.b.2.:Su",
			"\to.b.2.5:",
			"\to.b.2.5:Su",
			"\to.t.2:",
			"\to.t.2:Su",
			"\to.AND.2:",
			"\to.AND.2:Su",
			"\to.v2.3:",
			"\to.v2.3:Su",
			"\tGetObj().2:",
			"\tGetObj().2:Su",
			"\ta[1].2:",
			"\ta[1].2:Su",
			"\t{|a| a}.2:",
			"\t{|a| a}.2:Su",
			"\tEmail{}.2:",
			"\tEmail{}.2:Su",
			"\tNIL.2:",
			"\tNIL.2:Su",
			"\t:",
			"\t:RETU",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r27_dotnum_comp.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")
		for l := 2; l <= 23; l++ {
			if comp := completeAt(s, uri, l, len(lines[l])); len(comp) != 0 {
				t.Errorf("explicit completion line %d (%s) returned %d items, want 0", l, strings.TrimSpace(lines[l]), len(comp))
			}
		}
		if comp := completeAt(s, uri, 24, len(lines[24])); !hasLabel(comp, ":IF") {
			t.Errorf("SOL ':' missing :IF keyword: len=%d", len(comp))
		}
		if comp := completeAt(s, uri, 25, len(lines[25])); !hasLabel(comp, ":RETURN") {
			t.Errorf("SOL ':RETU' missing :RETURN keyword: len=%d", len(comp))
		}
	}

	// 3. Defect #3 (P2): Live server dispatch completion, definition, signatureHelp, and
	//    callGraph must ignore dot-glued `o.AND.DoProc`, `o.b.DoProc`, `o.AND.CreateUdObject`,
	//    `o.AND.Email{`, and `o.AND.Left(`.
	{
		clsSrc := ":CLASS DueRule;\n:PROCEDURE Check;\n\t:RETURN .T.;\n:ENDPROC;\n"
		callerSrc := strings.Join([]string{
			":PROCEDURE Main;",
			"\t:DECLARE o, s;",
			"\to.AND.DoProc(\"Helper\");",
			"\to.b.DoProc(\"Helper\");",
			"\to.AND.CreateUdObject(\"Rules.DueRule\");",
			"\to.AND.Email{s};",
			"\to.AND.Left(s, 1);",
			"\tDoProc(\"Helper\");",
			":ENDPROC;",
			":PROCEDURE Helper;",
			"\t:RETURN 1;",
			":ENDPROC;",
		}, "\n") + "\n"
		w := newClassWorkspace(t, map[string]string{
			"Rules/DueRule.ssl": clsSrc,
			"Caller.ssl":        callerSrc,
		})
		s := w.s
		uri := w.uri["Caller.ssl"]
		openDocument(s, uri, callerSrc)
		lines := strings.Split(callerSrc, "\n")

		// Completion inside `o.AND.DoProc("Helper")` / `o.b.DoProc("Helper")` must NOT offer `Helper`,
		// while valid `DoProc("Helper")` MUST offer `Helper`.
		if comp := completeAt(s, uri, 2, strings.Index(lines[2], "Helper")+2); hasLabel(comp, "Helper") {
			t.Errorf("o.AND.DoProc completion leaked Helper: %+v", comp)
		}
		if comp := completeAt(s, uri, 3, strings.Index(lines[3], "Helper")+2); hasLabel(comp, "Helper") {
			t.Errorf("o.b.DoProc completion leaked Helper: %+v", comp)
		}
		if comp := completeAt(s, uri, 7, strings.Index(lines[7], "Helper")+2); !hasLabel(comp, "Helper") {
			t.Errorf("valid DoProc completion missing Helper: %+v", comp)
		}
		// Definition on `"Helper"` in `o.AND.DoProc("Helper")` and `"Rules.DueRule"` in `o.AND.CreateUdObject` must be nil.
		if d := defAt(s, uri, 2, strings.Index(lines[2], "Helper")+2); d != nil {
			t.Errorf("o.AND.DoProc definition leaked: %+v", d)
		}
		if d := defAt(s, uri, 4, strings.Index(lines[4], "DueRule")+2); d != nil {
			t.Errorf("o.AND.CreateUdObject definition leaked: %+v", d)
		}
		if d := defAt(s, uri, 7, strings.Index(lines[7], "Helper")+2); d == nil {
			t.Errorf("valid DoProc definition = nil, want Helper")
		}
		// Signature help on `o.AND.Email{` and `o.AND.Left(` must be nil.
		sigEmail, err := s.handleSignatureHelp(nil, &protocol.SignatureHelpParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: uri},
				Position:     protocol.Position{Line: 5, Character: uint32(strings.Index(lines[5], "{") + 1)},
			},
		})
		if err != nil || sigEmail != nil {
			t.Errorf("o.AND.Email{ handleSignatureHelp = (%+v, %v), want nil", sigEmail, err)
		}
		sigLeft, err := s.handleSignatureHelp(nil, &protocol.SignatureHelpParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: uri},
				Position:     protocol.Position{Line: 6, Character: uint32(strings.Index(lines[6], "(") + 1)},
			},
		})
		if err != nil || sigLeft != nil {
			t.Errorf("o.AND.Left( handleSignatureHelp = (%+v, %v), want nil", sigLeft, err)
		}
		// Call graph for Caller.ssl must contain ONLY the valid DoProc edge on line 7 (zero edges for lines 2, 3, 4).
		cg, err := s.handleCallGraph(&CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: uri}, Direction: "outgoing"})
		if err != nil {
			t.Fatalf("handleCallGraph error: %v", err)
		}
		if len(cg.Edges) != 1 || cg.Edges[0].Location.Range.Start.Line != 7 {
			t.Errorf("handleCallGraph edges = %+v, want only line 7", cg.Edges)
		}
	}
}

// [spec feature.rename] [spec diag.glued_logical_operator] [spec feature.completion/A24] [spec feature.hover/A9] [spec feature.call_graph]
func TestDecisionPass_Round28RenameMemberTextGluedBoolNumAndSignedExpComp(t *testing.T) {
	hoverAt := func(s *SSLServer, uri string, line, col int) *protocol.Hover {
		h, err := s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleHover(%d,%d) error: %v", line, col, err)
		}
		return h
	}
	defAt := func(s *SSLServer, uri string, line, col int) any {
		d, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
		})
		if err != nil {
			t.Fatalf("handleDefinition(%d,%d) error: %v", line, col, err)
		}
		return d
	}
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
			Context: &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindInvoked},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #1 (P2): Live handleRename succeeds when a file has `oRow:GetByName(sKey)`,
	//    `:BEGININLINECODE ... IsDefined(sKey);`, or `o.AND.IsDefined(sKey)` beside built text.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE Main;",
			"\t:DECLARE oRow, o, sKey, sSuffix, nTotal;",
			"\tsSuffix := \"Total\";",
			"\tsKey := \"n\" + sSuffix;",
			"\tnTotal := oRow:GetByName(sKey);",
			"\t:BEGININLINECODE RawJS;",
			"\tIsDefined(sKey);",
			"\t:ENDINLINECODE;",
			"\to.AND.IsDefined(sKey);",
			"\t:RETURN nTotal;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r28_member_rename.ssl"
		openDocument(s, uri, src)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 4, Character: 2},
			},
			NewName: "nSum",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uri)]) != 3 {
			t.Fatalf("handleRename nTotal->nSum = (%+v, %v), want 3 edits", edit, err)
		}
	}

	// 2. Defect #2 (P2) & #3 (P3): Endpoint + workspace live checks for `o.t..AND.*`,
	//    `o.b.2.5.AND.*`, `Request.t..AND.Response`, `Request.b.c.AND d`, `Request.AND d`.
	{
		clsSrc := ":CLASS DueRule;\n:PROCEDURE Check;\n\t:RETURN .T.;\n:ENDPROC;\n"
		epSrc := strings.Join([]string{
			"/* Endpoint: EpR28;",
			":PROCEDURE Main;",
			"\t:DECLARE o, s, d, x;",
			"\tx := Request.t..AND.Response;",
			"\tx := Request.b.2.5.AND.Response;",
			"\to.t..AND.Request:",
			"\to.b.2.5.AND.Request:",
			"\to.t..AND.Email{",
			"\to.b.2.5.AND.Email{",
			"\to.t..AND.DoProc(\"Helper\");",
			"\to.b.2.5.AND.DoProc(\"Helper\");",
			"\to.t..AND.CreateUdObject(\"Rules.DueRule\");",
			"\t:IF Request.b.c.AND d;",
			"\t:ENDIF;",
			"\t:IF Request.AND d;",
			"\t:ENDIF;",
			"\tDoProc(\"Helper\");",
			":ENDPROC;",
			":PROCEDURE Helper;",
			"\t:RETURN 1;",
			":ENDPROC;",
		}, "\n") + "\n"
		w := newClassWorkspace(t, map[string]string{
			"Rules/DueRule.ssl": clsSrc,
			"EpR28.ssl":         epSrc,
		})
		s := w.s
		uri := w.uri["EpR28.ssl"]
		openDocument(s, uri, epSrc)
		lines := strings.Split(epSrc, "\n")

		for _, tc := range []struct {
			line int
			sub  string
		}{
			{3, "Request.t..AND.Response"},
			{4, "Request.b.2.5.AND.Response"},
			{12, "Request.b.c.AND"},
			{14, "Request.AND"},
		} {
			start := strings.Index(lines[tc.line], tc.sub)
			for off := 0; off < len(tc.sub); off++ {
				if h := hoverAt(s, uri, tc.line, start+off); h != nil {
					t.Errorf("%s hover(%d,%d) leaked: %+v", tc.sub, tc.line, start+off, h)
				}
			}
		}
		for _, l := range []int{5, 6} {
			if comp := completeAt(s, uri, l, len(lines[l])); len(comp) != 0 {
				t.Errorf("line %d (%s) completion = %d items, want 0", l, strings.TrimSpace(lines[l]), len(comp))
			}
		}
		brace := "{"
		for _, l := range []int{7, 8} {
			res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
					Position:     protocol.Position{Line: uint32(l), Character: uint32(len(lines[l]))},
				},
				Context: &protocol.CompletionContext{
					TriggerKind:      protocol.CompletionTriggerKindTriggerCharacter,
					TriggerCharacter: &brace,
				},
			})
			if err != nil {
				t.Fatalf("line %d trigger '{' error: %v", l, err)
			}
			if items, ok := res.([]protocol.CompletionItem); ok && len(items) != 0 {
				t.Errorf("line %d (%s) trigger '{' returned %d constructor items, want 0", l, strings.TrimSpace(lines[l]), len(items))
			}
		}
		if comp := completeAt(s, uri, 9, strings.Index(lines[9], "Helper")+2); hasLabel(comp, "Helper") {
			t.Errorf("o.t..AND.DoProc completion leaked Helper")
		}
		if comp := completeAt(s, uri, 10, strings.Index(lines[10], "Helper")+2); hasLabel(comp, "Helper") {
			t.Errorf("o.b.2.5.AND.DoProc completion leaked Helper")
		}
		if d := defAt(s, uri, 9, strings.Index(lines[9], "Helper")+2); d != nil {
			t.Errorf("o.t..AND.DoProc definition leaked: %+v", d)
		}
		if d := defAt(s, uri, 11, strings.Index(lines[11], "DueRule")+2); d != nil {
			t.Errorf("o.t..AND.CreateUdObject definition leaked: %+v", d)
		}
		cg, err := s.handleCallGraph(&CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: uri}, Direction: "outgoing"})
		if err != nil {
			t.Fatalf("handleCallGraph error: %v", err)
		}
		if len(cg.Edges) != 1 || cg.Edges[0].Location.Range.Start.Line != 16 {
			t.Errorf("handleCallGraph edges = %+v, want only line 16", cg.Edges)
		}
	}

	// 3. Minor P3: Signed dot-exponent receivers (`o.b.2e+3:`, `o.2e-1:`, `GetObj().2e+3:`,
	//    `o.b.2.e+3:`, and `:Su` forms) return [] on explicit completion.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE o;",
			"\to.b.2e+3:",
			"\to.b.2e+3:Su",
			"\to.2e-1:",
			"\to.2e-1:Su",
			"\tGetObj().2e+3:",
			"\tGetObj().2e+3:Su",
			"\to.b.2.e+3:",
			"\to.b.2.e+3:Su",
			"\t:",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r28_signed_exp.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")
		for l := 2; l <= 9; l++ {
			if comp := completeAt(s, uri, l, len(lines[l])); len(comp) != 0 {
				t.Errorf("signed-exp completion line %d (%s) = %d items, want 0", l, strings.TrimSpace(lines[l]), len(comp))
			}
		}
		if comp := completeAt(s, uri, 10, len(lines[10])); !hasLabel(comp, ":IF") {
			t.Errorf("SOL ':' missing :IF keyword")
		}
	}
}

// [spec feature.rename] [spec feature.completion/A24] [spec feature.call_graph]
func TestDecisionPass_Round29CodeBlockRenameInlineURLAndSignedExpComp(t *testing.T) {
	completeAt := func(s *SSLServer, uri string, line, col int) []protocol.CompletionItem {
		res, err := s.handleCompletion(nopContext, &protocol.CompletionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: uint32(line), Character: uint32(col)},
			},
			Context: &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindInvoked},
		})
		if err != nil {
			t.Fatalf("handleCompletion(%d,%d) error: %v", line, col, err)
		}
		items, ok := res.([]protocol.CompletionItem)
		if !ok {
			t.Fatalf("handleCompletion(%d,%d) returned %T, want []CompletionItem", line, col, res)
		}
		return items
	}
	hasLabel := func(items []protocol.CompletionItem, label string) bool {
		for _, it := range items {
			if strings.EqualFold(it.Label, label) {
				return true
			}
		}
		return false
	}

	// 1. Defect #1 (P1): Live handlePrepareRename / handleRename must REFUSE when
	//    dynamic lookup or SQL marker building occurs inside a code block, while
	//    ACCEPTING member calls inside a code block (`Eval({|| oRow:GetByName(sKey)})`).
	for _, tc := range []struct {
		name       string
		body       string
		wantRefuse bool
	}{
		{"aeval_getbyname", "\taCols := {\"nTotal\"};\n\tAEval(aCols, {|sCol| GetByName(sCol)});", true},
		{"eval_isdefined", "\tsSuffix := \"Total\";\n\tsKey := \"n\" + sSuffix;\n\tEval({|| IsDefined(sKey)});", true},
		{"eval_concat_strings", "\tsKey := Eval({|| \"n\" + \"Total\"});\n\tGetByName(sKey);", true},
		{"eval_getbyname_concat", "\tEval({|| GetByName(\"n\" + \"Total\")});", true},
		{"eval_sqlexecute_marker", "\tsCol := \"nTotal\";\n\tEval({|| SQLExecute(\"SELECT ?\" + sCol + \"?\")});", true},
		{"eval_partial_marker", "\tEval({|| sSql := \"select ?nT\"});\n\tEval({|| SQLExecute(sSql + \"otal?\")});", true},
		{"eval_member_getbyname", "\tsSuffix := \"Total\";\n\tsKey := \"n\" + sSuffix;\n\tEval({|| oRow:GetByName(sKey)});", false},
	} {
		s := NewSSLServer()
		src := ":PROCEDURE Main;\n\t:DECLARE oRow, aCols, sCol, sKey, sSuffix, sSql, nTotal;\n\tnTotal := 1;\n" + tc.body + "\n\t:RETURN nTotal;\n:ENDPROC;\n"
		uri := "file:///r29_" + tc.name + ".ssl"
		openDocument(s, uri, src)
		_, prepErr := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
		})
		edit, renErr := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nSum",
		})
		if tc.wantRefuse {
			if prepErr == nil && renErr == nil {
				t.Errorf("%s: prepareRename and rename both succeeded (%+v), want refusal", tc.name, edit)
			}
		} else {
			if prepErr != nil || renErr != nil || edit == nil {
				t.Errorf("%s: valid rename failed: prepErr=%v renErr=%v edit=%+v", tc.name, prepErr, renErr, edit)
			}
		}
	}

	// 2. Defect #2 (P2) & Minor P3 #1: Live handlePrepareRename + handleRename succeed
	//    on `nTotal -> nSum` alongside unfetched :BEGININLINECODE URL/?-strings and
	//    dot-glued `o.AND.SQLExecute` / `o.AND.StrTran`.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE Main;",
			"\t:DECLARE o, sCol, nTotal;",
			"\tnTotal := 1;",
			"\t:BEGININLINECODE ClientJS;",
			"\tvar u = \"https://example.com/api?nTotal\";",
			"\tvar q = \"select ?nT\";",
			"\tStrTran(\"select ?nZ? as x\", \"Z\", \"A\");",
			"\tSQLExecute(\"SELECT ?\" + sCol + \"?\");",
			"\t:ENDINLINECODE;",
			"\to.AND.SQLExecute(\"SELECT ?\" + sCol + \"?\");",
			"\to.AND.StrTran(\"select ?nZ? as x\", \"Z\", \"A\");",
			"\t:RETURN nTotal;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r29_inline_url.ssl"
		openDocument(s, uri, src)
		if _, err := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
		}); err != nil {
			t.Fatalf("handlePrepareRename beside inline URL failed: %v", err)
		}
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nSum",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uri)]) != 3 {
			t.Fatalf("handleRename beside inline URL = (%+v, %v), want 3 edits", edit, err)
		}
	}

	// 3. Minor P3 #3: Incomplete signed dot-exponent receivers (`o.b.2e+:`, `o.2e-:`,
	//    `GetObj().2e+:`) return [] on explicit completion, and `o.b.2e+3.5.AND.DoProc`
	//    emits zero ssl/callGraph edges.
	{
		s := NewSSLServer()
		src := strings.Join([]string{
			":PROCEDURE P;",
			"\t:DECLARE o;",
			"\to.b.2e+:",
			"\to.2e-:",
			"\tGetObj().2e+:",
			"\to.b.2e+3.5.AND.DoProc(\"Helper\", {1});",
			"\t:",
			":ENDPROC;",
			":PROCEDURE Helper;",
			"\t:PARAMETERS nV;",
			"\t:RETURN nV;",
			":ENDPROC;",
		}, "\n") + "\n"
		uri := "file:///r29_signed_exp_inc.ssl"
		openDocument(s, uri, src)
		lines := strings.Split(src, "\n")
		for _, l := range []int{2, 3, 4} {
			if comp := completeAt(s, uri, l, len(lines[l])); len(comp) != 0 {
				t.Errorf("line %d (%s) completion = %d items, want 0", l, strings.TrimSpace(lines[l]), len(comp))
			}
		}
		if comp := completeAt(s, uri, 6, len(lines[6])); !hasLabel(comp, ":IF") {
			t.Errorf("SOL ':' missing :IF")
		}
		cg, err := s.handleCallGraph(&CallGraphParams{TextDocument: &TextDocumentIdentifier{URI: uri}, Direction: "outgoing"})
		if err != nil {
			t.Fatalf("handleCallGraph error: %v", err)
		}
		if len(cg.Edges) != 0 {
			t.Errorf("o.b.2e+3.5.AND.DoProc leaked callGraph edges: %+v", cg.Edges)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round30InlineFetchesTextCodeAndCrossFileRenameSafety(t *testing.T) {
	// 1. Defect #1 (P1): Deferred GetInlineCode inside Eval({|| ...}) / ExecUdf("...")
	//    must refuse split rename and word-collision rename, and cross-file Eval({|| GetInlineCode("Tpl")})
	//    must refuse renaming variables inside Tpl.
	{
		for _, tc := range []struct {
			name    string
			src     string
			newName string
		}{
			{
				"eval_getinlinecode_list",
				":DECLARE nTotal, sOut;\nnTotal := 42;\n:BEGININLINECODE Tpl;\nresult = nTotal;\n:ENDINLINECODE;\nsOut := Eval({|| GetInlineCode(\"Tpl\", {\"nTotal\"})});\n",
				"nSum",
			},
			{
				"execudf_getinlinecode_list",
				":DECLARE nTotal, sOut;\nnTotal := 42;\n:BEGININLINECODE Tpl;\nresult = nTotal;\n:ENDINLINECODE;\nsOut := ExecUdf(\"GetInlineCode('Tpl', {'nTotal'})\");\n",
				"nSum",
			},
			{
				"eval_getinlinecode_collision",
				":DECLARE nOld, sOut;\nnOld := 7;\n:BEGININLINECODE Tpl;\nresult = nOther;\n:ENDINLINECODE;\nsOut := Eval({|| GetInlineCode(\"Tpl\", {\"nOld\"})});\n",
				"nOther",
			},
		} {
			s := NewSSLServer()
			uri := "file:///r30_" + tc.name + ".ssl"
			openDocument(s, uri, tc.src)
			edit, err := s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
					Position:     protocol.Position{Line: 1, Character: 2},
				},
				NewName: tc.newName,
			})
			if err == nil {
				t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
			}
		}

		// Cross-file Eval({|| GetInlineCode("Tpl")}) refuses rename of nTotal in Core/A.ssl.
		w := newClassWorkspace(t, map[string]string{
			"Core/A.ssl": ":PROCEDURE P;\n\t:DECLARE nTotal;\n\tnTotal := 1;\n\t:BEGININLINECODE Tpl;\n\tresult = nTotal;\n\t:ENDINLINECODE;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			"Core/B.ssl": "ExecFunction(\"Core.A.P\");\ns := Eval({|| GetInlineCode(\"Tpl\")});\n",
		})
		openDocument(w.s, w.uri["Core/A.ssl"], ":PROCEDURE P;\n\t:DECLARE nTotal;\n\tnTotal := 1;\n\t:BEGININLINECODE Tpl;\n\tresult = nTotal;\n\t:ENDINLINECODE;\n\t:RETURN nTotal;\n:ENDPROC;\n")
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/A.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file Eval({|| GetInlineCode(\"Tpl\")}) accepted rename (%+v), want refusal", edit)
		}
	}

	// 2. Defect #2 (P1): Dynamic lookup inside ExecUdf/LCase/LimsType/SQL-span and
	//    cross-file ExecUdf("Eval(fnBlk)") must refuse breaking renames.
	{
		for _, tc := range []struct {
			name string
			body string
		}{
			{"execudf_getbyname", "\tsKey := \"nTotal\";\n\tExecUdf(\"GetByName(sKey)\");"},
			{"execudf_concat", "\tExecUdf(\"GetByName('n' + 'Total')\");"},
			{"execudf_sql_marker", "\tsCol := \"nTotal\";\n\tExecUdf(\"SQLExecute('SELECT ?' + sCol + '?')\");"},
			{"lcase_getbyname", "\tsKey := \"nTotal\";\n\tLCase(.T., \"GetByName(sKey)\", \"0\");"},
			{"limstype_getbyname", "\tsKey := \"nTotal\";\n\tLimsType(\"GetByName(sKey)\");"},
			{"sql_span_cb_execudf", "\tsKey := \"nTotal\";\n\tSQLExecute(\"SELECT ?Eval({|| ExecUdf('GetByName(sKey)')})?\");"},
		} {
			s := NewSSLServer()
			src := ":PROCEDURE P;\n\t:DECLARE sKey, sCol, nTotal;\n\tnTotal := 1;\n" + tc.body + "\n\t:RETURN nTotal;\n:ENDPROC;\n"
			uri := "file:///r30_tc_" + tc.name + ".ssl"
			openDocument(s, uri, src)
			if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
					Position:     protocol.Position{Line: 2, Character: 2},
				},
				NewName: "nSum",
			}); err == nil {
				t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
			}
		}

		// Cross-file ExecUdf("Eval(fnBlk)") refuses rename of nOther in Core/Callee.ssl.
		calleeSrc := ":PROCEDURE DoRun;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nOther;\n\tnOther := 99;\n\t:RETURN ExecUdf(\"Eval(fnBlk)\");\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": ":PROCEDURE Run;\n\t:DECLARE nOther;\n\tnOther := 10;\n\tExecFunction(\"Core.Callee.DoRun\", {{|| nOther}});\n\t:RETURN nOther;\n:ENDPROC;\n",
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file ExecUdf(\"Eval(fnBlk)\") accepted rename (%+v), want refusal", edit)
		}
	}

	// 3. Defect #3 (P2): D23 :BEGININLINECODE mentions, member `o:GetInlineCode`,
	//    dot-glued `o.AND.GetInlineCode`, and cross-file D23 inline bodies must allow valid local rename.
	{
		aSrc := ":BEGININLINECODE Doc;\nresult = nTotal;\n:ENDINLINECODE;\n:PROCEDURE P;\n\t:DECLARE o, nTotal;\n\tnTotal := 1;\n\to:GetInlineCode(\"Doc\");\n\to.AND.GetInlineCode(\"Doc\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/A.ssl": aSrc,
			"Core/B.ssl": ":BEGININLINECODE Note;\ns := GetInlineCode(\"Doc\");\n:ENDINLINECODE;\n",
		})
		openDocument(w.s, w.uri["Core/A.ssl"], aSrc)
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/A.ssl"])},
				Position:     protocol.Position{Line: 5, Character: 2},
			},
			NewName: "nSum",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/A.ssl"])]) != 3 {
			t.Fatalf("valid rename beside D23/member/dot-glued GetInlineCode = (%+v, %v), want 3 edits", edit, err)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round31MultilineNestedSQLSpanAndOwnInlineServer(t *testing.T) {
	// 1. Defect #1 & #2 (P1): Multi-line ExecUdf, multi-line sCode, and cross-file
	//    nested strings/code blocks (`GetByName('nOther')`, `Eval({|| nOther})`)
	//    must refuse breaking renames.
	{
		for _, tc := range []struct {
			name string
			src  string
			line uint32
		}{
			{
				"ml_execudf_inline",
				":DECLARE nTotal, sOut;\nnTotal := 42;\n:BEGININLINECODE Tpl;\nresult = nTotal;\n:ENDINLINECODE;\nsOut := ExecUdf([\n\tx := 1;\n\tGetInlineCode(\"Tpl\", {\"nTotal\"})\n]);\n",
				1,
			},
			{
				"ml_scode_execudf",
				":PROCEDURE P;\n\t:DECLARE sCode, nTotal;\n\tnTotal := 1;\n\tsCode := \"x := 1;\nnTotal + 1\";\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n",
				2,
			},
			{
				"nested_getbyname_str",
				":PROCEDURE P;\n\t:DECLARE sCode, nTotal;\n\tnTotal := 1;\n\tsCode := \"GetByName('nTotal')\";\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n",
				2,
			},
			{
				"nested_eval_cb_str",
				":PROCEDURE P;\n\t:DECLARE sCode, nTotal;\n\tnTotal := 1;\n\tsCode := \"Eval({|| nTotal})\";\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n",
				2,
			},
		} {
			s := NewSSLServer()
			uri := "file:///r31_" + tc.name + ".ssl"
			openDocument(s, uri, tc.src)
			if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
					Position:     protocol.Position{Line: tc.line, Character: 2},
				},
				NewName: "vSum",
			}); err == nil {
				t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
			}
		}

		// Cross-file nested Eval({|| nOther}) string passed to callee running ExecUdf(sCode).
		calleeSrc := ":PROCEDURE DoRun;\n\t:PARAMETERS sCode;\n\t:DECLARE nOther;\n\tnOther := 99;\n\t:RETURN ExecUdf(sCode);\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": ":PROCEDURE Run;\n\tExecFunction(\"Core.Callee.DoRun\", {\"Eval({|| nOther})\"});\n:ENDPROC;\n",
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file nested Eval({|| nOther}) string accepted rename (%+v), want refusal", edit)
		}
	}

	// 2. Defect #3 (P1): Cross-file SQL span `?Eval(fnBlk)?` & `?GetInlineCode('Tpl')?`
	//    must refuse breaking renames; same-file `?Eval({|| nTotal})?` edits all 4 sites.
	{
		calleeSrc := ":PROCEDURE DoRun;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nOther;\n\tnOther := 99;\n\tSQLExecute(\"SELECT ?Eval(fnBlk)?\");\n\t:RETURN nOther;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": ":PROCEDURE Run;\n\t:DECLARE nOther;\n\tnOther := 10;\n\tExecFunction(\"Core.Callee.DoRun\", {{|| nOther}});\n\t:RETURN nOther;\n:ENDPROC;\n",
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file SQL span ?Eval(fnBlk)? accepted rename (%+v), want refusal", edit)
		}

		// Same-file SQL code-block span edits all 4 sites.
		s := NewSSLServer()
		src := ":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 1;\n\taRes := SQLExecute(\"SELECT ?Eval({|| nTotal})?\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		uri := "file:///r31_sqlcb_live.ssl"
		openDocument(s, uri, src)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nSum",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uri)]) != 4 {
			t.Fatalf("same-file SQL span ?Eval({|| nTotal})? = (%+v, %v), want 4 edits", edit, err)
		}
	}

	// 3. Defect #4 (P2): Member `o:GetInlineCode("Tpl")` / `x := o:GetInlineCode`
	//    between `:BEGININLINECODE Tpl;` and `GetInlineCode("Tpl", {"nTotal"})` refuses rename.
	for _, tc := range []struct {
		name string
		mid  string
	}{
		{"member_call", "o:GetInlineCode(\"Tpl\");"},
		{"member_prop", "x := o:GetInlineCode;"},
	} {
		s := NewSSLServer()
		src := ":DECLARE o, x, nTotal, sOut;\nnTotal := 42;\n:BEGININLINECODE Tpl;\nresult = nTotal;\n:ENDINLINECODE;\n" + tc.mid + "\nsOut := GetInlineCode(\"Tpl\", {\"nTotal\"});\n"
		uri := "file:///r31_own_" + tc.name + ".ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 1, Character: 2},
			},
			NewName: "vSum",
		}); err == nil {
			t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round32RenameSafetyAllSevenP1Server(t *testing.T) {
	// 1. Defect #1: SQL ?Eval({|nOther| nTotal + nOther}, 1)? refuses capture; outside allows rename.
	{
		s := NewSSLServer()
		capSrc := ":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?Eval({|nOther| nTotal + nOther}, 1)?\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		capURI := "file:///r32_sql_capture.ssl"
		openDocument(s, capURI, capSrc)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(capURI)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("SQL codeblock capture accepted rename (%+v), want refusal", edit)
		}

		okSrc := ":PROCEDURE P;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?Eval({|nOther| nOther}, 1) + nTotal?\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		okURI := "file:///r32_sql_outside.ssl"
		openDocument(s, okURI, okSrc)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(okURI)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nOther",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(okURI)]) != 4 {
			t.Errorf("SQL outside codeblock = (%+v, %v), want 4 edits", edit, err)
		}
	}

	// 2. Defect #2: String with `?` + nested concat in ExecUdf / held variable / cross-file refuses rename.
	{
		s := NewSSLServer()
		src := ":PROCEDURE P;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"sUrl := 'a?b'; GetByName('n' + 'Total')\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		uri := "file:///r32_qmark_execudf.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("ExecUdf with `?` + concat accepted rename (%+v), want refusal", edit)
		}

		calleeSrc := ":PROCEDURE DoRun;\n\t:PARAMETERS sCode;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.DoRun\", {\"sUrl := 'a?b'; GetByName('nOther')\"});\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Callee.ssl": calleeSrc,
			"Core/Caller.ssl": callerSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("cross-file `?` + GetByName('nOther') accepted rename (%+v), want refusal", edit)
		}
	}

	// 3. Defect #3: Joined SQL chain ?GetInlineCode(' + 'Tpl', {'nTotal'})? and cross-file ?Eval(' + 'fnBlk)?.
	{
		s := NewSSLServer()
		src := ":BEGININLINECODE Tpl;\n\tnTotal\n:ENDINLINECODE;\n:DECLARE nTotal, aRes;\nnTotal := 10;\naRes := SQLExecute(\"SELECT ?GetInlineCode(\" + \"'Tpl', {'nTotal'})?\");\n"
		uri := "file:///r32_joined_inline.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 4, Character: 1},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("joined SQL chain GetInlineCode accepted rename (%+v), want refusal", edit)
		}

		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.Run\", {{|| nTotal}});\n:ENDPROC;\n"
		calleeSrc := ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(\"SELECT ?Eval(\" + \"fnBlk)?\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file joined SQL ?Eval(' + 'fnBlk)? accepted rename (%+v), want refusal", edit)
		}
	}

	// 4. Defect #4: Multi-line ExecUdf dispatching cross-file reader refuses rename.
	{
		callerSrc := ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"\n\t\tExecFunction('Core.Reader.Read');\n\t\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		readerSrc := ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Reader.ssl": readerSrc,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("multi-line ExecUdf cross-file reader accepted rename (%+v), want refusal", edit)
		}
	}

	// 5. Defect #5: Dynamic ExecUdf(sCode) running passed code block refuses cross-file rename.
	{
		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.Run\", {{|| nTotal}});\n:ENDPROC;\n"
		calleeSrc := ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal, sCode;\n\tnTotal := 10;\n\tsCode := \"Eval(fnBlk)\";\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file dynamic ExecUdf(sCode) accepted rename (%+v), want refusal", edit)
		}
	}

	// 6. Defect #6: :BEGININLINECODE with Eval({|| nTotal}) refuses both single-file and cross-file rename.
	{
		s := NewSSLServer()
		src := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Code;\n\tEval({|| nTotal});\n:ENDINLINECODE;\nExecUdf(GetInlineCode(\"Code\"));\n"
		uri := "file:///r32_inline_cb.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("single-file inline codeblock Eval({|| nTotal}) accepted rename (%+v), want refusal", edit)
		}

		ownerSrc := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Tpl;\n\tEval({|| nTotal});\n:ENDINLINECODE;\n"
		fetcherSrc := ":PROCEDURE Main;\n\tExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Owner.ssl":   ownerSrc,
			"Core/Fetcher.ssl": fetcherSrc,
		})
		openDocument(w.s, w.uri["Core/Owner.ssl"], ownerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Owner.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("cross-file inline codeblock Eval({|| nTotal}) accepted rename (%+v), want refusal", edit)
		}
	}

	// 7. Defect #7: Variable-held SQL and :REGION SQL with ?GetByName(sKey)? refuse rename.
	for _, tc := range []struct {
		name string
		src  string
		line uint32
	}{
		{
			"var_held_sql_getbyname",
			":PROCEDURE P;\n\t:DECLARE nTotal, sKey, sSQL;\n\tnTotal := 10;\n\tsKey := \"nTotal\";\n\tsSQL := \"SELECT ?GetByName(sKey)?\";\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			2,
		},
		{
			"region_sql_getbyname",
			":REGION Qry;\nSELECT ?GetByName(sKey)?\n:ENDREGION;\n:PROCEDURE P;\n\t:DECLARE nTotal, sKey;\n\tnTotal := 10;\n\tsKey := \"nTotal\";\n\tSQLExecute(GetRegion(\"Qry\"));\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5,
		},
	} {
		s := NewSSLServer()
		uri := "file:///r32_" + tc.name + ".ssl"
		openDocument(s, uri, tc.src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: tc.line, Character: 2},
			},
			NewName: "nSum",
		}); err == nil {
			t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round33RenameSafetyAllNineDefectsServer(t *testing.T) {
	// 1. Defect #1: Nested SQL ?...? strings inside `+` expression operands refuse breaking rename.
	{
		s := NewSSLServer()
		src := ":PROCEDURE P;\n\t:DECLARE nTotal, sKey, sSQL;\n\tnTotal := 10;\n\tsKey := \"nTotal\";\n\tsSQL := \"a?1?\" + IIf(.T., \"SELECT ?GetByName(sKey)?\", \"\");\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		uri := "file:///r33_nested_chain_getbyname.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("nested chain ?GetByName(sKey)? accepted rename (%+v), want refusal", edit)
		}

		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.Run\", {{|| nTotal}});\n:ENDPROC;\n"
		calleeSrc := ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal, sOut;\n\tnTotal := 10;\n\tsOut := \"a?1?\" + LimsString(SQLExecute(\"SELECT ?Eval(fnBlk)?\"));\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("nested chain ?Eval(fnBlk)? accepted rename (%+v), want refusal", edit)
		}
	}

	// 2. Defect #2: Cross-file BlockParameter inside SQL ?...? and :REGION spans refuses capture.
	for _, tc := range []struct {
		name      string
		runnerSrc string
	}{
		{
			"sql_span_block_param",
			":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(\"SELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\");\n:ENDPROC;\n",
		},
		{
			"region_sql_block_param",
			":REGION Qry;\nSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDREGION;\n:PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetRegion(\"Qry\"));\n:ENDPROC;\n",
		},
	} {
		senderSrc := ":PROCEDURE Send;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Sender.ssl": senderSrc,
			"Core/Runner.ssl": tc.runnerSrc,
		})
		openDocument(w.s, w.uri["Core/Sender.ssl"], senderSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Sender.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("%s: cross-file SQL block param capture accepted (%+v), want refusal", tc.name, edit)
		}
	}

	// 3. Defect #3 & #4: SQL comment-masked markers in :REGION/ExecUdf & fetched inline bodies.
	{
		ownerSrc := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Tpl;\n\tsSQL := \"SELECT /* hint */ ?IIf(IsDefined('n' + 'Total'), 1, 0)?\";\n\tSQLExecute(sSQL);\n:ENDINLINECODE;\n"
		fetcherSrc := ":PROCEDURE Main;\n\tExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Owner.ssl":   ownerSrc,
			"Core/Fetcher.ssl": fetcherSrc,
		})
		openDocument(w.s, w.uri["Core/Owner.ssl"], ownerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Owner.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("cross-file fetched inline SQL comment concat accepted (%+v), want refusal", edit)
		}
	}

	// 4. Defect #5: Non-colon SQL ?ExecUdf(sCode)? / ?ExecInternal(...)?, :REGION method,
	//    joined SQL callsForeign, GetInlineCode method, and -= ExecUdf all refuse breaking rename.
	{
		readerSrc := ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		callerSrc := ":PROCEDURE Main;\n\t:DECLARE nTotal, sCode, aRes;\n\tnTotal := 10;\n\tsCode := \"ExecFunction('Core.Reader.Read')\";\n\taRes := SQLExecute(\"SELECT ?ExecUdf(sCode)?\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Reader.ssl": readerSrc,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("SQL ?ExecUdf(sCode)? reader accepted (%+v), want refusal", edit)
		}

		s := NewSSLServer()
		qSrc := ":PROCEDURE P;\n\t:DECLARE nTotal, q, oObj;\n\tnTotal := 10;\n\tq := \"\";\n\tSQLExecute(\"SELECT ?oObj:\" + \"Mutate()?\");\n\tSQLExecute(\"select \" + q + \"?nTotal?\" + q);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		qURI := "file:///r33_joined_calls_foreign.ssl"
		openDocument(s, qURI, qSrc)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(qURI)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("joined SQL ?oObj:' + 'Mutate()? callsForeign accepted (%+v), want refusal", edit)
		}
	}

	// 5. Defect #6: seenDoes retains file-level :REGION body when reached calls GetRegion,
	//    refusing both old-name and new-name renames in cross-file textReaching.
	for _, tc := range []struct {
		name      string
		callerArg string
		newName   string
	}{
		{"old_name_refusal", `"nTotal"`, "xSum"},
		{"new_name_refusal", `"nOther"`, "nOther"},
	} {
		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.Run\", {" + tc.callerArg + "});\n:ENDPROC;\n"
		calleeSrc := ":REGION Qry;\nSELECT ?GetByName(sKey)?\n:ENDREGION;\n:PROCEDURE Run;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(GetRegion(\"Qry\"));\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 6, Character: 2},
			},
			NewName: tc.newName,
		}); err == nil {
			t.Errorf("seenDoes :REGION %s accepted (%+v), want refusal", tc.name, edit)
		}
	}

	// 6. Defect #7 & #8: Variable-held closed built SQL & concatenated ExecUdf/LimsType/LCase.
	{
		s := NewSSLServer()
		src := ":PROCEDURE P;\n\t:DECLARE nTotal, sCol, sSQL;\n\tnTotal := 10;\n\tsCol := \"nTotal\";\n\tsSQL := \"SELECT ?\" + sCol + \"?\";\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		uri := "file:///r33_closed_built_sql.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("closed built variable-held SQL accepted (%+v), want refusal", edit)
		}

		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.Run\", {{|| nTotal}});\n:ENDPROC;\n"
		calleeSrc := ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"Eval(\" + \"fnBlk)\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Callee.ssl": calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("concatenated ExecUdf(\"Eval(\" + \"fnBlk)\") accepted (%+v), want refusal", edit)
		}
	}

	// 7. Defect #9 (P2): D23 unfetched :BEGININLINECODE and member/dot-glued ExecUdf MUST allow valid rename.
	{
		s := NewSSLServer()
		src := ":DECLARE nTotal;\nnTotal := 10;\n:BEGININLINECODE Unused;\n\tsSQL := \"SELECT ?nTotal?\";\n\tEval({|| nTotal});\n:ENDINLINECODE;\n:RETURN nTotal;\n"
		uri := "file:///r33_d23_allow.ssl"
		openDocument(s, uri, src)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "xSum",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uri)]) != 3 {
			t.Fatalf("D23 unfetched inline SQL/codeblock rename = (%+v, %v), want 3 edits", edit, err)
		}

		readerSrc := ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		callerSrc := ":PROCEDURE Main;\n\t:DECLARE nTotal, oObj, sCode, sDoc;\n\tnTotal := 10;\n\tsDoc := \"ExecFunction('Core.Reader.Read')\";\n\toObj:ExecUdf(sCode);\n\t:BEGININLINECODE Doc;\n\t\tExecUdf(\"oObj:DoWork()\");\n\t:ENDINLINECODE;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Reader.ssl": readerSrc,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
		edit2, err2 := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		})
		if err2 != nil || edit2 == nil || len(edit2.Changes[protocol.DocumentUri(w.uri["Core/Caller.ssl"])]) != 3 {
			t.Fatalf("D23 member/inline ExecUdf rename = (%+v, %v), want 3 edits", edit2, err2)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round34AllSixP1AndThreeP2Server(t *testing.T) {
	// 1. P1-1: File-level :REGION SQL ?oObj:DoWork()? / ?ExecInternal(...)? refuses procedure-local rename (old & new name).
	for _, tc := range []struct {
		name      string
		region    string
		readerVar string
		newName   string
	}{
		{"region_method_old_name", "SELECT ?oObj:DoWork()?", "nTotal", "xSum"},
		{"region_execinternal_old_name", "SELECT ?ExecInternal(oObj, 'DoWork')?", "nTotal", "xSum"},
		{"region_method_new_name", "SELECT ?oObj:DoWork()?", "nOther", "nOther"},
	} {
		callerSrc := ":REGION Qry;\n" + tc.region + "\n:ENDREGION;\n:PROCEDURE Main;\n\t:DECLARE nTotal, oObj, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(GetRegion(\"Qry\"));\n\t:RETURN nTotal;\n:ENDPROC;\n"
		readerSrc := ":PROCEDURE Read;\n\t:RETURN " + tc.readerVar + ";\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Reader.ssl": readerSrc,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 5, Character: 2},
			},
			NewName: tc.newName,
		}); err == nil {
			t.Errorf("P1-1 %s: accepted rename (%+v), want refusal", tc.name, edit)
		}
	}

	// 2. P1-2: Single-file SQLExecute(GetInlineCode("Code")) & cross-file Owner->Fetcher new-name refusal (xVal -> nOther).
	{
		for _, tc := range []struct {
			name string
			body string
		}{
			{"owner_fetcher_return", ":RETURN nOther;"},
			{"owner_fetcher_concat", `GetByName("n" + "Other");`},
		} {
			ownerSrc := ":DECLARE xVal;\nxVal := 10;\n:BEGININLINECODE Tpl;\n\t" + tc.body + "\n:ENDINLINECODE;\nExecFunction(\"Core.Fetcher.Run\");\n:RETURN xVal;\n"
			fetcherSrc := ":PROCEDURE Run;\n\tExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Owner.ssl":   ownerSrc,
				"Core/Fetcher.ssl": fetcherSrc,
			})
			openDocument(w.s, w.uri["Core/Owner.ssl"], ownerSrc)
			if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Owner.ssl"])},
					Position:     protocol.Position{Line: 1, Character: 1},
				},
				NewName: "nOther",
			}); err == nil {
				t.Errorf("P1-2 %s: cross-file Owner->Fetcher new-name accepted (%+v), want refusal", tc.name, edit)
			}
		}
	}

	// 3. P1-3: Cross-file fetched inline / nested SQL-in-ExecUdf-in-SQL / concat ExecUdf BlockParameter capture.
	for _, tc := range []struct {
		name      string
		runnerSrc string
	}{
		{"fetched_inline_param", ":BEGININLINECODE Tpl;\n\tEval({|nOther| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"},
		{"nested_sql_in_execudf_in_sql", ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute([SELECT ?ExecUdf(\"SQLExecute('SELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?')\")?]);\n:ENDPROC;\n"},
		{"concat_execudf_param", ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN ExecUdf(\"Eval({|nOther|\" + \" Eval(fnBlk)}, 99)\");\n:ENDPROC;\n"},
	} {
		senderSrc := ":PROCEDURE Send;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Sender.ssl": senderSrc,
			"Core/Runner.ssl": tc.runnerSrc,
		})
		openDocument(w.s, w.uri["Core/Sender.ssl"], senderSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Sender.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("P1-3 %s: cross-file capture accepted (%+v), want refusal", tc.name, edit)
		}
	}

	// 4. P1-4: Joined SQL in code block / ExecUdf & fetched inline SQL callsForeign.
	{
		s := NewSSLServer()
		src := ":PROCEDURE P;\n\t:DECLARE nTotal, q, oObj;\n\tnTotal := 10;\n\tq := \"\";\n\t:BEGININLINECODE Mut;\n\t\tSELECT ?oObj:Mutate()?\n\t:ENDINLINECODE;\n\tSQLExecute(GetInlineCode(\"Mut\"));\n\tSQLExecute(\"select \" + q + \"?nTotal?\" + q);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		uri := "file:///r34_fetched_inline_calls_foreign.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("P1-4 fetched inline SQL callsForeign accepted (%+v), want refusal", edit)
		}
	}

	// 5. P1-5: seenDoes with top-level SQL string, caller-passed GetRegion, and top-level code block.
	for _, tc := range []struct {
		name      string
		calleeSrc string
		line      uint32
	}{
		{
			"top_level_sql_var",
			":PARAMETERS sKey;\n:DECLARE sQry;\nsQry := \"SELECT ?GetByName(sKey)?\";\nDoProc(\"Run\", {sKey});\n:PROCEDURE Run;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sQry);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			7,
		},
		{
			"caller_passed_getregion",
			":REGION Qry;\nSELECT ?GetByName(sKey)?\n:ENDREGION;\n:PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\tDoProc(\"Run\", {sKey, GetRegion(\"Qry\")});\n:ENDPROC;\n:PROCEDURE Run;\n\t:PARAMETERS sKey, sQry;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sQry);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			10,
		},
		{
			"top_level_codeblock_eval",
			":PARAMETERS sKey;\n:DECLARE fnDo;\nfnDo := {|sK| GetByName(sK)};\nDoProc(\"Run\", {sKey});\n:PROCEDURE Run;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval(fnDo, sKey);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			7,
		},
	} {
		callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee\", {\"nTotal\"});\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Callee.ssl": tc.calleeSrc,
		})
		openDocument(w.s, w.uri["Core/Callee.ssl"], tc.calleeSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
				Position:     protocol.Position{Line: tc.line, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("P1-5 %s: accepted (%+v), want refusal", tc.name, edit)
		}
	}

	// 6. P1-6: Split concatenated name in joined SQL with /* hint */ refuses rename.
	{
		s := NewSSLServer()
		src := ":DECLARE nTotal;\nnTotal := 10;\nSQLExecute(\"SELECT /* hint */ ?IIf(IsDefined('n' + \" + \"'Total'), 1, 0)?\");\n:RETURN nTotal;\n"
		uri := "file:///r34_split_comment_sql.ssl"
		openDocument(s, uri, src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("P1-6 split /* hint */ SQL concat accepted (%+v), want refusal", edit)
		}
	}

	// 7. P2-1: Unfetched :BEGININLINECODE in Runner must NOT trigger false refusal via hasVariable/VariableLines/definitionFileSymbols.
	for _, tc := range []struct {
		name       string
		inlineBody string
	}{
		{"inline_assign", "x := nOther;"},
		{"inline_declare", ":DECLARE nOther;"},
		{"inline_proc_param", ":PROCEDURE Inner;\n\t:PARAMETERS nOther;\n:ENDPROC;"},
	} {
		senderSrc := ":PROCEDURE Send;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n"
		runnerSrc := ":BEGININLINECODE Unused;\n\t" + tc.inlineBody + "\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Sender.ssl": senderSrc,
			"Core/Runner.ssl": runnerSrc,
		})
		openDocument(w.s, w.uri["Core/Sender.ssl"], senderSrc)
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Sender.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nOther",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Sender.ssl"])]) != 4 {
			t.Errorf("P2-1 %s: rename = (%+v, %v), want 4 edits (D23)", tc.name, edit, err)
		}
	}

	// 8. P2-2 & P2-3: Dot-glued o.AND.ExecUdf(sCode) with sCode holding prose, o.AND.ExecFunction in callsForeign,
	//    and unfetched :BEGININLINECODE assignment in piecesRun must all ALLOW valid renames.
	{
		readerSrc := ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		callerSrc := ":PROCEDURE Main;\n\t:DECLARE nTotal, o, sCode, x;\n\tnTotal := 10;\n\tsCode := \"ExecFunction('Core.Reader.Read')\";\n\tx := o.AND.ExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Reader.ssl": readerSrc,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Caller.ssl"])]) != 3 {
			t.Errorf("P2-2 D9.5 dot-glued o.AND.ExecUdf(sCode) = (%+v, %v), want 3 edits", edit, err)
		}

		s := NewSSLServer()
		qSrc := ":PROCEDURE P;\n\t:DECLARE nTotal, q, o, x;\n\tnTotal := 10;\n\tq := \"\";\n\tx := o.AND.ExecFunction(\"Core.Reader.Read\");\n\tSQLExecute(\"select \" + q + \"?nTotal?\" + q);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		qURI := "file:///r34_dotglued_calls_foreign.ssl"
		openDocument(s, qURI, qSrc)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(qURI)},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(qURI)]) != 4 {
			t.Errorf("P2-2 P2-9B dot-glued callsForeign = (%+v, %v), want 4 edits", edit, err)
		}

		adv11Caller := ":BEGININLINECODE Unused;\n\tsCode := \"oObj:DoWork()\";\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal, sCode;\n\tnTotal := 10;\n\tsCode := \"1 + 1\";\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w2 := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": adv11Caller,
			"Core/Reader.ssl": readerSrc,
		})
		openDocument(w2.s, w2.uri["Core/Caller.ssl"], adv11Caller)
		if edit, err := w2.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w2.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 5, Character: 2},
			},
			NewName: "xSum",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w2.uri["Core/Caller.ssl"])]) != 3 {
			t.Errorf("P2-3 ADV11 unfetched inline sCode in piecesRun = (%+v, %v), want 3 edits", edit, err)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round35AllSevenP1Server(t *testing.T) {
	// 1. P1-A: Fetched :BEGININLINECODE SQL ?oObj:DoWork()? and ?ExecInternal(...)? refuse old & new name,
	//    while unfetched :BEGININLINECODE Unused allows rename (D23).
	{
		for _, tc := range []struct {
			name      string
			body      string
			readerVar string
			newName   string
		}{
			{"method_old", "SELECT ?oObj:DoWork()?", "nTotal", "xSum"},
			{"method_new", "SELECT ?oObj:DoWork()?", "nOther", "nOther"},
			{"execinternal_old", "SELECT ?ExecInternal(oObj, 'DoWork')?", "nTotal", "xSum"},
		} {
			callerSrc := ":BEGININLINECODE Qry;\n\t" + tc.body + "\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal, oObj, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(GetInlineCode(\"Qry\"));\n\t:RETURN nTotal;\n:ENDPROC;\n"
			readerSrc := ":PROCEDURE Read;\n\t:RETURN " + tc.readerVar + ";\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Caller.ssl": callerSrc,
				"Core/Reader.ssl": readerSrc,
			})
			openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
			if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
					Position:     protocol.Position{Line: 5, Character: 2},
				},
				NewName: tc.newName,
			}); err == nil {
				t.Errorf("P1-A %s accepted (%+v), want refusal", tc.name, edit)
			}
		}
	}

	// 2. P1-B: SQL /* hint */ comment-masked ?nOther? inside :BEGININLINECODE refuses single-file and cross-file Owner->Fetcher.
	{
		ownerSrc := ":DECLARE xVal;\nxVal := 10;\n:BEGININLINECODE Tpl;\n\tSELECT /* hint */ ?nOther? FROM T;\n:ENDINLINECODE;\nExecFunction(\"Core.Fetcher.Run\");\n:RETURN xVal;\n"
		fetcherSrc := ":PROCEDURE Run;\n\tSQLExecute(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Owner.ssl":   ownerSrc,
			"Core/Fetcher.ssl": fetcherSrc,
		})
		openDocument(w.s, w.uri["Core/Owner.ssl"], ownerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Owner.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("P1-B cross-file Owner->Fetcher /* hint */ ?nOther? accepted (%+v), want refusal", edit)
		}
	}

	// 3. P1-C: Cross-file Caller->Fetcher SQLExecute(GetInlineCode("Tpl")) UnboundNames & Callee BuildsText.
	{
		for _, tc := range []struct {
			name    string
			tpl     string
			oldVar  string
			newName string
		}{
			{"caller_fetcher_old", "SELECT ?nTotal?", "nTotal", "xSum"},
			{"caller_fetcher_new", "SELECT ?nOther?", "xVal", "nOther"},
		} {
			callerSrc := ":PROCEDURE Main;\n\t:DECLARE " + tc.oldVar + ";\n\t" + tc.oldVar + " := 10;\n\tExecFunction(\"Core.Fetcher.Run\");\n\t:RETURN " + tc.oldVar + ";\n:ENDPROC;\n"
			fetcherSrc := ":BEGININLINECODE Tpl;\n\t" + tc.tpl + "\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:RETURN SQLExecute(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Caller.ssl":  callerSrc,
				"Core/Fetcher.ssl": fetcherSrc,
			})
			openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
			if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
					Position:     protocol.Position{Line: 2, Character: 2},
				},
				NewName: tc.newName,
			}); err == nil {
				t.Errorf("P1-C %s accepted (%+v), want refusal", tc.name, edit)
			}
		}

		for _, tc := range []struct {
			name      string
			callerArg string
			newName   string
		}{
			{"callee_inline_sql_dyn_old", `"nTotal"`, "xSum"},
			{"callee_inline_sql_dyn_new", `"nOther"`, "nOther"},
		} {
			callerSrc := ":PROCEDURE Main;\n\tExecFunction(\"Core.Callee.Run\", {" + tc.callerArg + "});\n:ENDPROC;\n"
			calleeSrc := ":BEGININLINECODE Dyn;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal, aRes;\n\tnTotal := 10;\n\taRes := SQLExecute(GetInlineCode(\"Dyn\"));\n\t:RETURN nTotal;\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Caller.ssl": callerSrc,
				"Core/Callee.ssl": calleeSrc,
			})
			openDocument(w.s, w.uri["Core/Callee.ssl"], calleeSrc)
			if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Callee.ssl"])},
					Position:     protocol.Position{Line: 6, Character: 2},
				},
				NewName: tc.newName,
			}); err == nil {
				t.Errorf("P1-C %s accepted (%+v), want refusal", tc.name, edit)
			}
		}
	}

	// 4. P1-D: Cross-file callee GetByName("n" + "Total"/"Other") (plain & fetched inline) + Owner->Fetcher via UnnamedRuns.
	{
		for _, tc := range []struct {
			name       string
			fetcherSrc string
			oldVar     string
			newName    string
		}{
			{"plain_concat_old", ":PROCEDURE Run;\n\t:RETURN GetByName(\"n\" + \"Total\");\n:ENDPROC;\n", "nTotal", "xSum"},
			{"plain_concat_new", ":PROCEDURE Run;\n\t:RETURN GetByName(\"n\" + \"Other\");\n:ENDPROC;\n", "xVal", "nOther"},
			{"inline_concat_old", ":BEGININLINECODE Tpl;\n\tGetByName(\"n\" + \"Total\");\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n", "nTotal", "xSum"},
			{"inline_concat_new", ":BEGININLINECODE Tpl;\n\tGetByName(\"n\" + \"Other\");\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n", "xVal", "nOther"},
		} {
			callerSrc := ":PROCEDURE Main;\n\t:DECLARE " + tc.oldVar + ";\n\t" + tc.oldVar + " := 10;\n\tExecFunction(\"Core.Fetcher.Run\");\n\t:RETURN " + tc.oldVar + ";\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Caller.ssl":  callerSrc,
				"Core/Fetcher.ssl": tc.fetcherSrc,
			})
			openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
			if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
					Position:     protocol.Position{Line: 2, Character: 2},
				},
				NewName: tc.newName,
			}); err == nil {
				t.Errorf("P1-D %s accepted (%+v), want refusal", tc.name, edit)
			}
		}

		ownerSrc := ":DECLARE xVal, aT;\nxVal := 10;\n:BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\naT := {};\nAAdd(aT, \"Core.Fetcher.Run\");\nExecFunction(aT[1]);\n:RETURN xVal;\n"
		fetcherSrc := ":PROCEDURE Run;\n\tExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Owner.ssl":   ownerSrc,
			"Core/Fetcher.ssl": fetcherSrc,
		})
		openDocument(w.s, w.uri["Core/Owner.ssl"], ownerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Owner.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 1},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("P1-D Owner->Fetcher via UnnamedRuns accepted (%+v), want refusal", edit)
		}
	}

	// 5. P1-E, P1-F, P1-G: Script-level cross-proc capture, callGraph ExecUdf/joined SQL DoProc,
	//    and Eval({|| SQLExecute(GetInlineCode("Mut"))}) callsForeign.
	for _, tc := range []struct {
		name    string
		src     string
		line    uint32
		col     uint32
		newName string
	}{
		{
			"P1E_script_level_sender_to_runner",
			":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Sender;\n\tDoProc(\"Runner\", {{|| nTotal}});\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
			1, 1, "nOther",
		},
		{
			"P1E_script_level_sibling_entry",
			":DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Entry;\n\t:DECLARE fnR;\n\tfnR := DoProc(\"Sender\");\n\tDoProc(\"Runner\", {fnR});\n:ENDPROC;\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
			1, 1, "nOther",
		},
		{
			"P1F_execudf_dynamic_doproc_old",
			":PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"DoProc('Rea' + 'der')\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			2, 2, "xSum",
		},
		{
			"P1F_joined_sql_dynamic_doproc_new",
			":PROCEDURE Unrelated;\n\t:RETURN 1;\n:ENDPROC;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tEval({|| SQLExecute(\"SELECT ?Eval({|nOther| DoProc('Rea' + \" + \"'der')}, 99)?\")});\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			4, 1, "nOther",
		},
		{
			"P1G_codeblock_fetched_inline_calls_foreign",
			":PROCEDURE P;\n\t:DECLARE nTotal, q, oObj;\n\tnTotal := 10;\n\tq := \"\";\n\t:BEGININLINECODE Mut;\n\t\tSELECT ?oObj:Mutate()?\n\t:ENDINLINECODE;\n\tEval({|| SQLExecute(GetInlineCode(\"Mut\"))});\n\tSQLExecute(\"select \" + q + \"?nTotal?\" + q);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			2, 2, "xSum",
		},
	} {
		s := NewSSLServer()
		uri := "file:///r35_" + tc.name + ".ssl"
		openDocument(s, uri, tc.src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		}); err == nil {
			t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round36AllSixP1AndOneP2Server(t *testing.T) {
	// 1. P1-1 (ADV17a/b/c): Cross-file template script returning GetInlineCode(...) (SQL or SSL)
	//    to caller running SQLExecute/ExecUdf refuses both old and new name, while unfetched D23 allows.
	{
		queriesSQL := ":BEGININLINECODE PendingQry;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE GetPendingSQL;\n\t:RETURN GetInlineCode(\"PendingQry\");\n:ENDPROC;\n"
		for _, tc := range []struct {
			name    string
			oldVar  string
			newName string
		}{
			{"ADV17a_old_name", "sStatus", "sNewStatus"},
			{"ADV17b_new_name", "xVal", "sStatus"},
		} {
			callerSrc := ":PROCEDURE Main;\n\t:DECLARE " + tc.oldVar + ", sSQL;\n\t" + tc.oldVar + " := \"A\";\n\tsSQL := ExecFunction(\"Core.Queries.GetPendingSQL\");\n\tSQLExecute(sSQL);\n\t:RETURN " + tc.oldVar + ";\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Queries.ssl": queriesSQL,
				"Core/Caller.ssl":  callerSrc,
			})
			openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
			if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
					Position:     protocol.Position{Line: 2, Character: 2},
				},
				NewName: tc.newName,
			}); err == nil {
				t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
			}
		}

		queriesSSL := ":BEGININLINECODE Code;\n\t:RETURN nTotal + 1;\n:ENDINLINECODE;\n:PROCEDURE GetCode;\n\t:RETURN GetInlineCode(\"Code\");\n:ENDPROC;\n"
		callerSSL := ":PROCEDURE Main;\n\t:DECLARE nTotal, sCode;\n\tnTotal := 10;\n\tsCode := ExecFunction(\"Core.Queries.GetCode\");\n\tExecUdf(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Queries.ssl": queriesSSL,
			"Core/Caller.ssl":  callerSSL,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSSL)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("ADV17c SSL inline template accepted (%+v), want refusal", edit)
		}

		// Returned code block whose captured variable is locally declared in Queries (UnboundPassed without UnboundRead).
		queriesBlk := ":PROCEDURE GetBlk;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\t:RETURN {|| sStatus};\n:ENDPROC;\n"
		callerBlk := ":PROCEDURE Main;\n\t:DECLARE xVal, fnBlk;\n\txVal := \"B\";\n\tfnBlk := ExecFunction(\"Core.Queries.GetBlk\");\n\tEval(fnBlk);\n\t:RETURN xVal;\n:ENDPROC;\n"
		wBlk := newClassWorkspace(t, map[string]string{
			"Core/Queries.ssl": queriesBlk,
			"Core/Caller.ssl":  callerBlk,
		})
		openDocument(wBlk.s, wBlk.uri["Core/Caller.ssl"], callerBlk)
		if edit, err := wBlk.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(wBlk.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "sStatus",
		}); err == nil {
			t.Errorf("ADV17b returned bound code block UnboundPassed accepted (%+v), want refusal", edit)
		}
	}

	// 2. P1-3 (ADV12a): Cross-file Runner with comment-masked SQL block param in fetched inline block.
	{
		callerSrc := ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n"
		runnerSrc := ":BEGININLINECODE Qry;\n\tSELECT /* hint */ ?Eval({|nOther| Eval(fnBlk)}, 99)? FROM T;\n:ENDINLINECODE;\n:PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": callerSrc,
			"Core/Runner.ssl": runnerSrc,
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 2},
			},
			NewName: "nOther",
		}); err == nil {
			t.Errorf("ADV12a comment-masked inline SQL block param accepted (%+v), want refusal", edit)
		}
	}

	// 3. P1-5 (ADV14a/b/c + ADV8a control): 3-file chain Caller -> Helper -> EvalUtil(GetByName(sKey)).
	{
		evalUtilSrc := ":PROCEDURE Lookup;\n\t:PARAMETERS sKey;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n"
		for _, tc := range []struct {
			name      string
			helperArg string
			oldVar    string
			newName   string
			wantErr   bool
		}{
			{"ADV14a_concat_old", `"n" + "Total"`, "nTotal", "xSum", true},
			{"ADV14c_plain_old", `"nTotal"`, "nTotal", "xSum", true},
			{"ADV14b_concat_new", `"n" + "Other"`, "xVal", "nOther", true},
			{"ADV8a_unrelated_string_allowed", `"otherKey"`, "nTotal", "xSum", false},
		} {
			callerSrc := ":PROCEDURE Main;\n\t:DECLARE " + tc.oldVar + ";\n\t" + tc.oldVar + " := 10;\n\tExecFunction(\"Core.Helper.Run\");\n\t:RETURN " + tc.oldVar + ";\n:ENDPROC;\n"
			helperSrc := ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.EvalUtil.Lookup\", {" + tc.helperArg + "});\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Caller.ssl":   callerSrc,
				"Core/Helper.ssl":   helperSrc,
				"Core/EvalUtil.ssl": evalUtilSrc,
			})
			openDocument(w.s, w.uri["Core/Caller.ssl"], callerSrc)
			edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
					Position:     protocol.Position{Line: 2, Character: 2},
				},
				NewName: tc.newName,
			})
			if tc.wantErr && err == nil {
				t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
			}
			if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Caller.ssl"])]) != 3) {
				t.Errorf("%s: got (%+v, %v), want 3 edits", tc.name, edit, err)
			}
		}
	}

	// 4. P1-6 (ADV3a, ADV18c, ADV3c old/new, + ADV8b D23 unfetched control):
	//    Owner defines :BEGININLINECODE Qry; fetched by Fetcher.
	{
		readerSrc := ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		for _, tc := range []struct {
			name       string
			inlineBody string
			fetcherSrc string
			oldVar     string
			newName    string
			wantErr    bool
		}{
			{
				"ADV3a_owner_sql_method_fetched",
				"SELECT ?oObj:DoWork()?",
				":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"nTotal", "xSum", true,
			},
			{
				"ADV18c_owner_ssl_method_fetched",
				"oObj:DoWork();",
				":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:RETURN ExecUdf(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"nTotal", "xSum", true,
			},
			{
				"ADV3c_owner_sql_getbyname_old",
				"SELECT ?GetByName(sKey)?",
				":PROCEDURE Run;\n\t:DECLARE sKey;\n\tsKey := \"nTotal\";\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"nTotal", "xSum", true,
			},
			{
				"ADV3c_owner_sql_getbyname_new",
				"SELECT ?GetByName(sKey)?",
				":PROCEDURE Run;\n\t:DECLARE sKey;\n\tsKey := \"nOther\";\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"xVal", "nOther", true,
			},
			{
				"ADV8b_owner_unfetched_inline_allowed",
				"SELECT ?oObj:DoWork()?",
				":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:RETURN 1;\n:ENDPROC;\n",
				"nTotal", "xSum", false,
			},
		} {
			ownerSrc := ":BEGININLINECODE Qry;\n\t" + tc.inlineBody + "\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE " + tc.oldVar + ", oObj;\n\t" + tc.oldVar + " := 10;\n\tExecFunction(\"Core.Fetcher.Run\", {oObj});\n\t:RETURN " + tc.oldVar + ";\n:ENDPROC;\n"
			w := newClassWorkspace(t, map[string]string{
				"Core/Owner.ssl":   ownerSrc,
				"Core/Fetcher.ssl": tc.fetcherSrc,
				"Core/Reader.ssl":  readerSrc,
			})
			openDocument(w.s, w.uri["Core/Owner.ssl"], ownerSrc)
			edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Owner.ssl"])},
					Position:     protocol.Position{Line: 5, Character: 2},
				},
				NewName: tc.newName,
			})
			if tc.wantErr && err == nil {
				t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
			}
			if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Owner.ssl"])]) != 3) {
				t.Errorf("%s: got (%+v, %v), want 3 edits (D23)", tc.name, edit, err)
			}
		}
	}

	// 5. Single-file P1-2, P1-3, P1-4, P2-1 server end-to-end checks (ADV1, ADV2a..d, ADV13b, ADV12c, ADV6).
	for _, tc := range []struct {
		name    string
		src     string
		line    uint32
		col     uint32
		newName string
	}{
		{
			"ADV1_top_level_orchestrator",
			":DECLARE nTotal, fnR;\nnTotal := 10;\nfnR := DoProc(\"Sender\");\nDoProc(\"Runner\", {fnR});\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
			1, 1, "nOther",
		},
		{
			"ADV2a_inline_sql_doproc",
			":BEGININLINECODE CallInline;\n\tSELECT ?DoProc('Reader')?\n:ENDINLINECODE;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetInlineCode(\"CallInline\"));\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, 2, "xSum",
		},
		{
			"ADV2b_inline_sql_dynamic_doproc",
			":BEGININLINECODE CallInline;\n\tSELECT ?DoProc('Rea' + 'der')?\n:ENDINLINECODE;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetInlineCode(\"CallInline\"));\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, 2, "xSum",
		},
		{
			"ADV2c_region_sql_doproc",
			":REGION CallReg;\nSELECT ?DoProc('Reader')?\n:ENDREGION;\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetRegion(\"CallReg\"));\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			5, 2, "xSum",
		},
		{
			"ADV2d_inline_sql_block_param_doproc",
			":BEGININLINECODE CallInline;\n\tSELECT ?Eval({|nOther| DoProc('Reader')}, 99)?\n:ENDINLINECODE;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Caller;\n\tSQLExecute(GetInlineCode(\"CallInline\"));\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			4, 1, "nOther",
		},
		{
			"ADV13b_top_level_sql_var",
			":DECLARE sSQL;\nsSQL := \"SELECT ?DoProc('Reader')?\";\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			4, 2, "xSum",
		},
		{
			"ADV12c_inline_sql_block_param",
			":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"Runner\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
			5, 2, "nOther",
		},
		{
			"ADV6_codeblock_nested_sql_getinlinecode_foreign",
			":PROCEDURE P;\n\t:DECLARE nTotal, q, oObj;\n\tnTotal := 10;\n\tq := \"\";\n\t:BEGININLINECODE Mut;\n\t\tSELECT ?oObj:Mutate()?\n\t:ENDINLINECODE;\n\tEval({|| SQLExecute(\"SELECT ?SQLExecute(GetInlineCode('Mut'))?\")});\n\tSQLExecute(\"select \" + q + \"?nTotal?\" + q);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			2, 2, "xSum",
		},
	} {
		s := NewSSLServer()
		uri := "file:///r36_" + tc.name + ".ssl"
		openDocument(s, uri, tc.src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		}); err == nil {
			t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round37AllFiveP1Server(t *testing.T) {
	// 1. P1-3 (R37_3a..g + D23 controls R37_3k/l): Cross-file :BEGININLINECODE owned by :INCLUDEd or called
	//    script and fetched by Caller or Fetcher.
	{
		tplSQL := ":BEGININLINECODE PendingQry;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
		tplSSL := ":BEGININLINECODE Code;\n\t:RETURN nTotal + 1;\n:ENDINLINECODE;\n"
		for _, tc := range []struct {
			name    string
			files   map[string]string
			editURI string
			line    uint32
			newName string
			wantErr bool
		}{
			{
				"R37_3a_include_sql_old",
				map[string]string{
					"Core/Templates.ssl": tplSQL,
					"Core/Caller.ssl":    ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, "sNewStatus", true,
			},
			{
				"R37_3b_include_sql_new",
				map[string]string{
					"Core/Templates.ssl": tplSQL,
					"Core/Caller.ssl":    ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, "sStatus", true,
			},
			{
				"R37_3c_include_ssl_old",
				map[string]string{
					"Core/Templates.ssl": tplSSL,
					"Core/Caller.ssl":    ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(GetInlineCode(\"Code\"));\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, "xSum", true,
			},
			{
				"R37_3c_include_ssl_new",
				map[string]string{
					"Core/Templates.ssl": tplSSL,
					"Core/Caller.ssl":    ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecUdf(GetInlineCode(\"Code\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, "nTotal", true,
			},
			{
				"R37_3d_execfunction_init_then_fetch",
				map[string]string{
					"Core/Templates.ssl": tplSQL,
					"Core/Caller.ssl":    ":PROCEDURE Main;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tExecFunction(\"Core.Templates.Init\");\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 2, "sNewStatus", true,
			},
			{
				"R37_3e_3file_owner_unnamed_fetcher",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Main;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Fetcher.Run\", {oObj});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 2, "xSum", true,
			},
			{
				"R37_3f_3file_owner_getbyname_fetcher_old",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tsKey := \"nTotal\";\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Fetcher.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 2, "xSum", true,
			},
			{
				"R37_3f_3file_owner_getbyname_fetcher_new",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tsKey := \"nOther\";\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Fetcher.Run\");\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 2, "nOther", true,
			},
			{
				"R37_3g_owner_inline_execudf_var_in_fetcher",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?ExecUdf(sCode)?\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Fetcher.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:DECLARE sCode;\n\tsCode := \"ExecFunction('Core.Reader.DoWork')\";\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Owner.ssl", 5, "xSum", true,
			},
			{
				"R37_3k_include_unfetched_d23_allowed",
				map[string]string{
					"Core/Templates.ssl": tplSQL,
					"Core/Caller.ssl":    ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\t:RETURN sStatus;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, "sNewStatus", false,
			},
			{
				"R37_3l_owner_getbyname_unrelated_key_allowed",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tsKey := \"otherKey\";\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Fetcher.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 2, "xSum", false,
			},
		} {
			w := newClassWorkspace(t, tc.files)
			openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
			edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
					Position:     protocol.Position{Line: tc.line, Character: 2},
				},
				NewName: tc.newName,
			})
			if tc.wantErr && err == nil {
				t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
			}
			if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != 3) {
				t.Errorf("%s: got (%+v, %v), want 3 edits", tc.name, edit, err)
			}
		}
	}

	// 2. P1-5 (R37_3i & BUG_SIBLING_textReaching_GetByName): Sibling Entry -> Worker data flow
	//    for returned UnboundPassed SQL templates and GetByName keys.
	{
		queriesSQL := ":BEGININLINECODE PendingQry;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE GetPendingSQL;\n\t:RETURN GetInlineCode(\"PendingQry\");\n:ENDPROC;\n"
		callerSQL := ":PROCEDURE Entry;\n\t:DECLARE sSQL;\n\tsSQL := ExecFunction(\"Core.Queries.GetPendingSQL\");\n\tDoProc(\"Worker\", {sSQL});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSQL;\n\t:DECLARE xVal;\n\txVal := \"A\";\n\tSQLExecute(sSQL);\n\t:RETURN xVal;\n:ENDPROC;\n"
		w1 := newClassWorkspace(t, map[string]string{
			"Core/Queries.ssl": queriesSQL,
			"Core/Caller.ssl":  callerSQL,
		})
		openDocument(w1.s, w1.uri["Core/Caller.ssl"], callerSQL)
		if edit, err := w1.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w1.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 8, Character: 2},
			},
			NewName: "sStatus",
		}); err == nil {
			t.Errorf("R37_3i sibling Entry->Worker UnboundPassed new name accepted (%+v), want refusal", edit)
		}

		// Plain returned bound code block (no :BEGININLINECODE) passed from sibling Entry -> Worker.
		queriesBlk := ":PROCEDURE GetBlk;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\t:RETURN {|| sStatus};\n:ENDPROC;\n"
		callerBlk := ":PROCEDURE Entry;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Queries.GetBlk\");\n\tDoProc(\"Worker\", {fnBlk});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS fnBlk;\n\t:DECLARE xVal;\n\txVal := \"B\";\n\tEval(fnBlk);\n\t:RETURN xVal;\n:ENDPROC;\n"
		wBlk := newClassWorkspace(t, map[string]string{
			"Core/Queries.ssl": queriesBlk,
			"Core/Caller.ssl":  callerBlk,
		})
		openDocument(wBlk.s, wBlk.uri["Core/Caller.ssl"], callerBlk)
		if edit, err := wBlk.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(wBlk.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 8, Character: 2},
			},
			NewName: "sStatus",
		}); err == nil {
			t.Errorf("R37_3i sibling Entry->Worker returned code block UnboundPassed accepted (%+v), want refusal", edit)
		}

		keysSrc := ":PROCEDURE GetKey;\n\t:RETURN \"nTotal\";\n:ENDPROC;\n"
		callerKeys := ":PROCEDURE Entry;\n\t:DECLARE sKey;\n\tsKey := ExecFunction(\"Core.Keys.GetKey\");\n\tDoProc(\"Worker\", {sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tGetByName(sKey);\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w2 := newClassWorkspace(t, map[string]string{
			"Core/Keys.ssl":   keysSrc,
			"Core/Caller.ssl": callerKeys,
		})
		openDocument(w2.s, w2.uri["Core/Caller.ssl"], callerKeys)
		if edit, err := w2.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w2.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 8, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("P1-5 sibling Entry->Worker textReaching GetByName accepted (%+v), want refusal", edit)
		}
	}

	// 3. Single-file P1-1, P1-2, P1-4 server end-to-end checks.
	for _, tc := range []struct {
		name    string
		src     string
		line    uint32
		col     uint32
		newName string
	}{
		{
			"P1_1_dynamic_toplevel_doproc",
			":DECLARE nTotal, fnR;\nnTotal := 10;\nfnR := DoProc(\"Sen\" + \"der\");\nDoProc(\"Runner\", {fnR});\n:PROCEDURE Sender;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDPROC;\n",
			1, 1, "nOther",
		},
		{
			"P1_1_R37_2e_top_level_getregion",
			":REGION CallReg;\nSELECT ?DoProc('Reader')?\n:ENDREGION;\n:DECLARE sSQL;\nsSQL := GetRegion(\"CallReg\");\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			7, 2, "xSum",
		},
		{
			"P1_2_R37_1a_captures_toplevel_orchestrator",
			":DECLARE nOther, fnR;\nnOther := 1;\nfnR := DoProc(\"Sender\");\nDoProc(\"Runner\", {fnR});\n:PROCEDURE Sender;\n\t:RETURN {|| nOther};\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:DECLARE xVal;\n\txVal := 99;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
			10, 2, "nOther",
		},
		{
			"P1_4_R37_2a_entry_getsql_caller",
			":PROCEDURE Entry;\n\t:DECLARE sSQL;\n\tsSQL := DoProc(\"GetSQL\");\n\tDoProc(\"Caller\", {sSQL});\n:ENDPROC;\n:PROCEDURE GetSQL;\n\t:RETURN \"SELECT ?DoProc('Reader')?\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sSQL;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSQL);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			11, 2, "xSum",
		},
	} {
		s := NewSSLServer()
		uri := "file:///r37_" + tc.name + ".ssl"
		openDocument(s, uri, tc.src)
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		}); err == nil {
			t.Errorf("%s: handleRename accepted (%+v), want refusal", tc.name, edit)
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round38AllFourP1Server(t *testing.T) {
	// 1. P1-1: LimsType/LCase in callGraph & scriptCalls, plus plain-SSL fetched inline block scanning.
	{
		for _, tc := range []struct {
			name    string
			src     string
			line    uint32
			col     uint32
			newName string
			wantErr bool
		}{
			{
				"ADV_1a_inline_ssl_limstype",
				":BEGININLINECODE CallInline;\n\tDoProc(\"Reader\");\n:ENDINLINECODE;\n:DECLARE sCode;\nsCode := GetInlineCode(\"CallInline\");\n:PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLimsType(sCode);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				7, 2, "xSum", true,
			},
			{
				"ADV_1b_lcase",
				":PROCEDURE Entry;\n\t:DECLARE sCode;\n\tsCode := DoProc(\"GetCode\");\n\tDoProc(\"Caller\", {sCode});\n:ENDPROC;\n:PROCEDURE GetCode;\n\t:RETURN \"DoProc('Reader')\";\n:ENDPROC;\n:PROCEDURE Caller;\n\t:PARAMETERS sCode;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLCase(.T., sCode, \"\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				11, 2, "xSum", true,
			},
			{
				"CTRL_1o_lcase_literals_allowed",
				":PROCEDURE Caller;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLCase(.T., \"1\", \"2\");\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Reader;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				2, 2, "xSum", false,
			},
		} {
			s := NewSSLServer()
			uri := "file:///r38_" + tc.name + ".ssl"
			openDocument(s, uri, tc.src)
			edit, err := s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(uri)},
					Position:     protocol.Position{Line: tc.line, Character: tc.col},
				},
				NewName: tc.newName,
			})
			if tc.wantErr && err == nil {
				t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
			}
			if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uri)]) != 3) {
				t.Errorf("%s: got (%+v, %v), want 3 edits", tc.name, edit, err)
			}
		}

		// ADV_1n: cross-file Outer -> Inner with top-level LimsType(sCode) before :DECLARE nTotal.
		outerSrc := ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 1;\n\tExecFunction(\"Core.Inner\", {\"DoProc('Read')\"});\n:ENDPROC;\n"
		innerSrc := ":PARAMETERS sCode;\nLimsType(sCode);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Outer.ssl": outerSrc,
			"Core/Inner.ssl": innerSrc,
		})
		openDocument(w.s, w.uri["Core/Inner.ssl"], innerSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Inner.ssl"])},
				Position:     protocol.Position{Line: 5, Character: 9},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("ADV_1n top-level LimsType before :DECLARE accepted (%+v), want refusal", edit)
		}
	}

	// 2. P1-2, P1-3, P1-4: Cross-file inline owners (3-file Entry->Templates+Worker, sibling Keys),
	//    :INCLUDEd UnnamedRuns, and cross-file :BEGININLINECODE code-block parameter capture.
	{
		tplPending := ":BEGININLINECODE PendingQry;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
		for _, tc := range []struct {
			name      string
			files     map[string]string
			editURI   string
			line      uint32
			col       uint32
			newName   string
			wantErr   bool
			wantEdits int
		}{
			{
				"ADV_2a_sibling_templates_old",
				map[string]string{
					"Core/Templates.ssl": tplPending,
					"Core/Caller.ssl":    ":PROCEDURE Entry;\n\tExecFunction(\"Core.Templates.Init\");\n\tDoProc(\"Worker\");\n:ENDPROC;\n:PROCEDURE Worker;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 6, 2, "sNewStatus", true, 0,
			},
			{
				"ADV_2a_sibling_templates_new",
				map[string]string{
					"Core/Templates.ssl": tplPending,
					"Core/Caller.ssl":    ":PROCEDURE Entry;\n\tExecFunction(\"Core.Templates.Init\");\n\tDoProc(\"Worker\");\n:ENDPROC;\n:PROCEDURE Worker;\n\t:DECLARE xVal;\n\txVal := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 6, 2, "sStatus", true, 0,
			},
			{
				"ADV_2b_3file_entry_templates_worker_old",
				map[string]string{
					"Core/Templates.ssl": tplPending,
					"Core/Entry.ssl":     ":PROCEDURE Run;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Worker.DoWork\");\n:ENDPROC;\n",
					"Core/Worker.ssl":    ":PROCEDURE DoWork;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n",
				},
				"Core/Worker.ssl", 2, 2, "sNewStatus", true, 0,
			},
			{
				"ADV_2b_3file_entry_templates_worker_new",
				map[string]string{
					"Core/Templates.ssl": tplPending,
					"Core/Entry.ssl":     ":PROCEDURE Run;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Worker.DoWork\");\n:ENDPROC;\n",
					"Core/Worker.ssl":    ":PROCEDURE DoWork;\n\t:DECLARE xVal;\n\txVal := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Worker.ssl", 2, 2, "sStatus", true, 0,
			},
			{
				"ADV_2h_4file_entry_templates_unnamed_worker",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Entry.ssl":     ":PROCEDURE Run;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Worker.DoWork\");\n:ENDPROC;\n",
					"Core/Reader.ssl":    ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Worker.ssl":    ":PROCEDURE DoWork;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tSQLExecute(GetInlineCode(\"Qry\"));\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Worker.ssl", 2, 2, "xSum", true, 0,
			},
			{
				"ADV_2f_sibling_owner_fetcher_unnamed",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Entry;\n\tExecFunction(\"Core.Owner.Init\");\n\tDoProc(\"Worker\");\n:ENDPROC;\n:PROCEDURE Worker;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tExecFunction(\"Core.Fetcher.Run\", {oObj});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 6, 2, "xSum", true, 0,
			},
			{
				"ADV_2g_sibling_keys_owner_fetcher_old",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Keys.ssl":    ":PROCEDURE GetKey;\n\t:RETURN \"nTotal\";\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:PARAMETERS sKey;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sKey;\n\tExecFunction(\"Core.Owner.Init\");\n\tsKey := ExecFunction(\"Core.Keys.GetKey\");\n\tDoProc(\"Worker\", {sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Fetcher.Run\", {sKey});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 9, 2, "xSum", true, 0,
			},
			{
				"ADV_2g_sibling_keys_owner_fetcher_new",
				map[string]string{
					"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Keys.ssl":    ":PROCEDURE GetKey;\n\t:RETURN \"nOther\";\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:PARAMETERS sKey;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sKey;\n\tExecFunction(\"Core.Owner.Init\");\n\tsKey := ExecFunction(\"Core.Keys.GetKey\");\n\tDoProc(\"Worker\", {sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecFunction(\"Core.Fetcher.Run\", {sKey});\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 9, 2, "nOther", true, 0,
			},
			{
				"CTRL_2j_worker_own_localqry_unrelated_templates_allowed",
				map[string]string{
					"Core/Templates.ssl": tplPending,
					"Core/Worker.ssl":    ":BEGININLINECODE LocalQry;\n\tSELECT 1\n:ENDINLINECODE;\n:PROCEDURE DoWork;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tSQLExecute(GetInlineCode(\"LocalQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n",
				},
				"Core/Worker.ssl", 5, 2, "sNewStatus", false, 3,
			},
			{
				"ADV_3a_include_lib_unnamed_old",
				map[string]string{
					"Core/Lib.ssl":    ":PROCEDURE RunDynamic;\n\t:DECLARE aT;\n\taT := {};\n\tAAdd(aT, \"Core.Reader.Read\");\n\t:RETURN ExecFunction(aT[1]);\n:ENDPROC;\n",
					"Core/Reader.ssl": ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Caller.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"RunDynamic\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, 2, "xSum", true, 0,
			},
			{
				"ADV_3b_include_lib_unnamed_execudf",
				map[string]string{
					"Core/Lib.ssl":    ":PROCEDURE RunDynamic;\n\t:DECLARE sCode;\n\tsCode := \"ExecFunction('Core.Reader.Read')\";\n\t:RETURN ExecUdf(sCode);\n:ENDPROC;\n",
					"Core/Reader.ssl": ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Caller.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"RunDynamic\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, 2, "xSum", true, 0,
			},
			{
				"ADV_3c_include_lib_unnamed_new",
				map[string]string{
					"Core/Lib.ssl":    ":PROCEDURE RunDynamic;\n\t:DECLARE aT;\n\taT := {};\n\tAAdd(aT, \"Core.Reader.Read\");\n\t:RETURN ExecFunction(aT[1]);\n:ENDPROC;\n",
					"Core/Reader.ssl": ":PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Caller.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := 10;\n\tDoProc(\"RunDynamic\");\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, 2, "nTotal", true, 0,
			},
			{
				"ADV_3_include_lib_hasUnnamed_fetcherOf",
				map[string]string{
					"Core/Lib.ssl":     ":PROCEDURE RunDynamic;\n\t:DECLARE aT;\n\taT := {};\n\tAAdd(aT, \"Core.Fetcher.Run\");\n\t:RETURN ExecFunction(aT[1]);\n:ENDPROC;\n",
					"Core/Fetcher.ssl": ":PROCEDURE Run;\n\tExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n",
					"Core/Owner.ssl":   ":INCLUDE Core.Lib;\n:BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := 10;\n\tDoProc(\"RunDynamic\");\n\t:RETURN xVal;\n:ENDPROC;\n",
				},
				"Core/Owner.ssl", 6, 2, "nOther", true, 0,
			},
			{
				"ADV_2e_include_templates_own_inline_unnamed",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:DECLARE sQry;\nsQry := GetInlineCode(\"Qry\");\n",
					"Core/Reader.ssl":    ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
					"Core/Caller.ssl":    ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sQry);\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Caller.ssl", 3, 2, "xSum", true, 0,
			},
			{
				"ADV_4a_3file_sql_inline_block_param",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Runner.ssl":    ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Main.ssl":      ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Main.ssl", 2, 2, "nOther", true, 0,
			},
			{
				"ADV_4b_include_sql_inline_block_param",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n",
					"Core/Main.ssl":      ":INCLUDE Core.Templates;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"Runner\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Runner;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				},
				"Core/Main.ssl", 3, 2, "nOther", true, 0,
			},
			{
				"ADV_4c_3file_ssl_inline_block_param",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Runner.ssl":    ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN ExecUdf(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Main.ssl":      ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Main.ssl", 2, 2, "nOther", true, 0,
			},
			{
				"CTRL_4d_unfetched_templates_d23_allowed",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Runner.ssl":    ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
					"Core/Main.ssl":      ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Main.ssl", 2, 2, "nOther", false, 4,
			},
			{
				"CTRL_4e_3file_innocent_inline_block_param_no_deferred_allowed",
				map[string]string{
					"Core/Templates.ssl": ":BEGININLINECODE Qry;\n\t:RETURN Eval({|nOther| 5}, 99);\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
					"Core/Runner.ssl":    ":PROCEDURE Run;\n\t:RETURN ExecUdf(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
					"Core/Main.ssl":      ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Runner.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				},
				"Core/Main.ssl", 2, 2, "nOther", false, 3,
			},
		} {
			w := newClassWorkspace(t, tc.files)
			openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
			edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
					Position:     protocol.Position{Line: tc.line, Character: tc.col},
				},
				NewName: tc.newName,
			})
			if tc.wantErr && err == nil {
				t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
			}
			if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
				t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
			}
		}
	}
}

// [spec feature.rename]
func TestDecisionPass_Round39AllSixP1OneP2AndOneP3Server(t *testing.T) {
	tplPending := ":BEGININLINECODE PendingQry;\n\tSELECT * FROM Samples WHERE Status = ?sStatus?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		// P1-1: uri owns :BEGININLINECODE with code-block param fetched by Runner / :INCLUDEd Runner.
		{
			"P1_1_uri_owns_sql_blockparam_fetched_by_runner",
			map[string]string{
				"Core/Runner.ssl": ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"Core/Main.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Main.ssl", 5, 2, "nOther", true, 0,
		},
		{
			"P1_1_uri_owns_ssl_blockparam_fetched_by_runner",
			map[string]string{
				"Core/Runner.ssl": ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN ExecUdf(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"Core/Main.ssl":   ":BEGININLINECODE Qry;\n\t:RETURN Eval({|nOther| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Main.ssl", 5, 2, "nOther", true, 0,
		},
		{
			"P1_1_uri_owns_ssl_blockparam_oldname",
			map[string]string{
				"Core/Runner.ssl": ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN ExecUdf(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"Core/Main.ssl":   ":BEGININLINECODE Qry;\n\t:RETURN Eval({|nTotal| Eval(fnBlk)}, 99);\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Main.ssl", 5, 2, "xSum", true, 0,
		},
		{
			"P1_1_G3_7_uri_owns_qry_included_runner_fetches",
			map[string]string{
				"Core/Runner.ssl": ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"Core/Main.ssl":   ":INCLUDE Core.Runner;\n:BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Main.ssl", 6, 2, "nOther", true, 0,
		},
		{
			"P1_1_ctrl_uri_owns_unfetched_d23_allowed",
			map[string]string{
				"Core/Runner.ssl": ":PROCEDURE Run;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
				"Core/Main.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?Eval({|nOther| Eval(fnBlk)}, 99)?\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Runner.Run\", {{|| nTotal}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Main.ssl", 5, 2, "nOther", false, 4,
		},
		// P1-2: inlineOwnersFor finds external same-named block when Worker's own registration is in another proc or skipped by 3-part entry.
		{
			"P1_2_P2B_worker_late_ownDef_overwritten_by_tpl",
			map[string]string{
				"Core/Templates.ssl": tplPending,
				"Core/Entry.ssl":     ":PROCEDURE Run;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Worker.DoWork\");\n:ENDPROC;\n",
				"Core/Worker.ssl":    ":PROCEDURE DoWork;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n:PROCEDURE Fallback;\n\t:BEGININLINECODE PendingQry;\n\t\tSELECT 1\n\t:ENDINLINECODE;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 2, 2, "sNewStatus", true, 0,
		},
		{
			"P1_2_G3_6_top_ownDef_3part_entry_skipped",
			map[string]string{
				"Core/Templates.ssl": tplPending,
				"Core/Entry.ssl":     ":PROCEDURE Run;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Worker.DoWork\");\n:ENDPROC;\n",
				"Core/Worker.ssl":    ":BEGININLINECODE PendingQry;\n\tSELECT 1\n:ENDINLINECODE;\n:PROCEDURE DoWork;\n\t:DECLARE sStatus;\n\tsStatus := \"A\";\n\tSQLExecute(GetInlineCode(\"PendingQry\"));\n\t:RETURN sStatus;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 5, 2, "sNewStatus", true, 0,
		},
		// P1-3: 3-file Entry -> Owner(?GetByName(sKey)?) + Entry -> Worker(sKey) old, new, and :PUBLIC keeper.
		{
			"P1_3_P2A2_entry_passes_key_to_worker_inline_old",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Worker.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(GetInlineCode(\"DynQry\"));\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"P1_3_P2A2_entry_passes_key_to_worker_inline_new",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Worker.DoWork\", {\"nOther\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(GetInlineCode(\"DynQry\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		// P1-4 & P2-1: cross-file Outer -> Inner scriptCalls (nested ExecUdf, SQL, :REGION, bottom inline, and D23 unfetched control).
		{
			"P1_4_scriptCalls_execudf_nested_doproc",
			map[string]string{
				"Core/Outer.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 1;\n\tExecFunction(\"Core.Inner\", {\"Read\"});\n:ENDPROC;\n",
				"Core/Inner.ssl": ":PARAMETERS sP;\nExecUdf(\"DoProc(sP)\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 5, 9, "xSum", true, 0,
		},
		{
			"P2_1_G3_1_d23_unfetched_inline_above_declare_allowed",
			map[string]string{
				"Core/Outer.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 1;\n\tExecFunction(\"Core.Inner\");\n:ENDPROC;\n",
				"Core/Inner.ssl": ":BEGININLINECODE Unused;\n\tDoProc(\"Read\");\n:ENDINLINECODE;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 6, 9, "xSum", false, 3,
		},
		// P1-5: hasUnnamed in variableNameTakenByInclude checks InlineBlocksWithUnnamedRuns (3-file & :INCLUDE).
		{
			"P1_5_P2E_hasUnnamed_external_inline_unnamed",
			map[string]string{
				"Core/RunnerTpl.ssl": ":BEGININLINECODE DynRun;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Fetcher.ssl":   ":PROCEDURE DoWork;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n",
				"Core/Owner.ssl":     ":BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tExecFunction(\"Core.RunnerTpl.Init\");\n\tSQLExecute(GetInlineCode(\"DynRun\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Owner.ssl", 5, 2, "nOther", true, 0,
		},
		{
			"P1_5_G3_8_hasUnnamed_include_inline_unnamed",
			map[string]string{
				"Core/Lib.ssl":     ":BEGININLINECODE DynRun;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n",
				"Core/Fetcher.ssl": ":PROCEDURE DoWork;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n",
				"Core/Owner.ssl":   ":INCLUDE Core.Lib;\n:BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tSQLExecute(GetInlineCode(\"DynRun\"));\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Owner.ssl", 6, 2, "nOther", true, 0,
		},
		// P1-6: Sibling Entry -> Fetcher.GetTpl() + Worker(sSql) SQLExecute(sSql) (raw SQL & inline SQL, old & new, + non-RunsPassedCode control).
		{
			"P1_6_G3_4_sibling_fetcher_raw_sql_old",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?oObj:DoWork()?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", true, 0,
		},
		{
			"P1_6_P2C_sibling_fetcher_inline_sql_old",
			map[string]string{
				"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"Qry\");\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"P1_6_P2C_sibling_fetcher_inline_sql_new",
			map[string]string{
				"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?oObj:DoWork()?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"Qry\");\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "nTotal", true, 0,
		},
		{
			"P1_6_ctrl_sibling_worker_not_running_sql_allowed",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?oObj:DoWork()?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", false, 3,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}
}

// TestDecisionPass_Round40AllFiveP1Server verifies end-to-end server rename
// handling for all 5 confirmed P1 defects from Round 40 QA sign-off plus controls.
func TestDecisionPass_Round40AllFiveP1Server(t *testing.T) {
	const outerCallsInner = ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Inner\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		// Defect 1: scriptCallsDepth multi-token DoProc/ExecFunction/ExecUdf before :DECLARE.
		{
			"A1a_scriptCalls_doproc_concat",
			map[string]string{
				"Core/Outer.ssl": outerCallsInner,
				"Core/Inner.ssl": "DoProc(\"Re\" + \"ad\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 4, 9, "xSum", true, 0,
		},
		{
			"A19_scriptCalls_doproc_concat_var",
			map[string]string{
				"Core/Outer.ssl": ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Inner\", {\"ad\"});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Inner.ssl": ":PARAMETERS sEnd;\nDoProc(\"Re\" + sEnd);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 5, 9, "xSum", true, 0,
		},
		{
			"A1b_scriptCalls_execudf_concat",
			map[string]string{
				"Core/Outer.ssl": ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Inner\", {\"Read\"});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Inner.ssl": ":PARAMETERS sP;\nExecUdf(\"DoProc(\" + \"sP)\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 5, 9, "xSum", true, 0,
		},
		{
			"A1c_scriptCalls_execfunction_split",
			map[string]string{
				"Core/Outer.ssl": outerCallsInner,
				"Core/Inner.ssl": "ExecFunction(\"Core.Inner.Re\" + \"ad\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 4, 9, "xSum", true, 0,
		},
		{
			"A20_ctrl_doproc_safe_allowed",
			map[string]string{
				"Core/Outer.ssl": outerCallsInner,
				"Core/Inner.ssl": "DoProc(\"Safe\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Safe;\n\t:RETURN 1;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 4, 9, "xSum", false, 3,
		},
		// Defect 2: scriptCallsDepth TokenCodeBlock retains fileTokens for :REGION/:BEGININLINECODE.
		{
			"A2a_scriptCalls_block_getregion",
			map[string]string{
				"Core/Outer.ssl": outerCallsInner,
				"Core/Inner.ssl": ":REGION R1;\nSELECT ?DoProc(\"Read\")?\n:ENDREGION;\nEval({|| SQLExecute(GetRegion(\"R1\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"A2b_scriptCalls_block_getinlinecode",
			map[string]string{
				"Core/Outer.ssl": outerCallsInner,
				"Core/Inner.ssl": "Eval({|| SQLExecute(GetInlineCode(\"RunIt\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n",
			},
			"Core/Inner.ssl", 4, 9, "xSum", true, 0,
		},
		// Defect 3: scriptCallsDepth external GetInlineCode & passed SQL/code-block execution before :DECLARE.
		{
			"A12_scriptCalls_external_inline_block",
			map[string]string{
				"Core/Templates.ssl": ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Outer.ssl":     ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Inner\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Inner.ssl":     "SQLExecute(GetInlineCode(\"RunIt\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 4, 9, "xSum", true, 0,
		},
		{
			"A16a_scriptCalls_sqlexecute_param",
			map[string]string{
				"Core/Outer.ssl": ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Inner\", {\"SELECT ?DoProc('Read')?\"});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Inner.ssl": ":PARAMETERS sSql;\nSQLExecute(sSql);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 5, 9, "xSum", true, 0,
		},
		{
			"A16b_scriptCalls_eval_param",
			map[string]string{
				"Core/Outer.ssl": ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Inner\", {{|| DoProc(\"Read\")}});\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Inner.ssl": ":PARAMETERS fnBlk;\nEval(fnBlk);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 5, 9, "xSum", true, 0,
		},
		// Defect 4: sibling RunsPassedCode widening across readByAFileRun, nameTakenBySiblingFiles, hasUnnamed, and unnamedProc.
		{
			"A15a_sibling_fetcher_static_sql_old",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", true, 0,
		},
		{
			"A15b_sibling_fetcher_static_sql_new",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "nTotal", true, 0,
		},
		{
			"A15c_sibling_fetcher_codeblock_static_old",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetBlk;\n\t:RETURN {|| ExecFunction(\"Core.Reader.DoWork\")};\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Fetcher.GetBlk\");\n\tDoProc(\"Worker\", {fnBlk});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval(fnBlk);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", true, 0,
		},
		{
			"A6_sibling_samefile_unnamed_sql_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:DECLARE sTarget, sSql;\n\tsTarget := \"Core.Reader.Run\";\n\tsSql := \"SELECT ?ExecFunction(sTarget)?\";\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"A6b_sibling_samefile_unnamed_sql_new",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:DECLARE sTarget, sSql;\n\tsTarget := \"Core.Reader.Run\";\n\tsSql := \"SELECT ?ExecFunction(sTarget)?\";\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "nTotal", true, 0,
		},
		{
			"A6_samefile_oobj_unnamed_sql_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := \"SELECT ?oObj:DoWork()?\";\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", true, 0,
		},
		{
			"A6b_samefile_oobj_unnamed_sql_new",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := \"SELECT ?oObj:DoWork()?\";\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "nTotal", true, 0,
		},
		{
			"A5_hasUnnamed_sibling_runsPassed_owner_tpl",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?oObj:DoWork()?\";\n:ENDPROC;\n",
				"Core/DoWork.ssl":  ":PROCEDURE DoWork;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n",
				"Core/Owner.ssl":   ":BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\n:PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Owner.ssl", 11, 2, "nOther", true, 0,
		},
		{
			"A5_samefile_hasUnnamed_sibling_runsPassed_owner_tpl",
			map[string]string{
				"Core/DoWork.ssl": ":PROCEDURE DoWork;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n",
				"Core/Owner.ssl":  ":BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\n:PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := \"SELECT ?oObj:DoWork()?\";\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Owner.ssl", 11, 2, "nOther", true, 0,
		},
		{
			"A21_ctrl_sibling_worker_not_running_static_sql_allowed",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", false, 3,
		},
		{
			"A15d_sibling_fetcher_inline_naming_new",
			map[string]string{
				"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?nOther?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"Qry\");\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "nOther", true, 0,
		},
		{
			"A21b_ctrl_sibling_worker_not_running_inline_naming_allowed",
			map[string]string{
				"Core/Owner.ssl":   ":BEGININLINECODE Qry;\n\tSELECT ?nTotal?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Fetcher.ssl": ":PROCEDURE Run;\n\t:RETURN SQLExecute(GetInlineCode(\"Qry\"));\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Fetcher.Run\");\n:ENDPROC;\n:PROCEDURE Worker;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 6, 2, "xSum", false, 3,
		},
		// Defect 5: textRunWhereSeen & fetchesInlineBuildingTextWhereSeen via :INCLUDE and called procedures.
		{
			"A8a_include_fetches_external_dynqry_old",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN SQLExecute(GetInlineCode(\"DynQry\"));\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Worker.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"RunQry\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		{
			"A8a_new_include_fetches_external_dynqry_new",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN SQLExecute(GetInlineCode(\"DynQry\"));\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Worker.DoWork\", {\"nOther\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tDoProc(\"RunQry\");\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "nOther", true, 0,
		},
		{
			"A8b_include_direct_getbyname_old",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Worker.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"RunQry\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		{
			"A8c_called_lib_fetches_external_dynqry_old",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN SQLExecute(GetInlineCode(\"DynQry\"));\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Owner.Init\");\n\tExecFunction(\"Core.Worker.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.RunQry\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"A8d_called_lib_direct_getbyname_old",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Worker.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.RunQry\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"A8_ctrl_include_clean_lib_allowed",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Worker.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"RunQry\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", false, 3,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}
}

// TestDecisionPass_Round41AllSixDefectsServer verifies end-to-end server rename
// handling for all 5 P1 + 1 P2 D23 defects from Round 41 QA sign-off plus controls.
func TestDecisionPass_Round41AllSixDefectsServer(t *testing.T) {
	const tplRunIt = ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
	const outerWithTpl = ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Inner\");\n\t:RETURN nTotal;\n:ENDPROC;\n"
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		// Defect 1: ExecUdf/LimsType/LCase/code-block inner heldTargets & givenInFile.
		{
			"D1a_execudf_inner_held_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"D1b_execudf_inner_held_new",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\");\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "nTotal", true, 0,
		},
		{
			"N1c_limstype_inner_held_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLimsType(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"N1d_lcase_inner_held_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tLCase(.T., \"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\", \"1\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"N1g_outer_plus_inner_held_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Reader.\";\n\tExecUdf(\"sTarget += 'Run'; ExecFunction(sTarget);\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"D1c_block_assign_outer_exec_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tEval({|x| sTarget := \"Core.Reader.Run\"}, 1);\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"D1d_execudf_aadd_unnamed_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"aT := {}; AAdd(aT, 'Core.Reader.Run'); ExecFunction(aT[1]);\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"N1_ctrl_execudf_inner_safe_allowed",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecUdf(\"sTarget := 'Core.Safe.Run'; ExecFunction(sTarget);\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", false, 3,
		},
		// Defect 2: scriptCallsDepth (depth > 0) & scriptCallsBlockRefs inlineRegisteredAt + clobber.
		{
			"D2a_if_false_inline_before_eval",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":IF .F.;\n\t:BEGININLINECODE RunIt;\n\t\tSELECT 1\n\t:ENDINLINECODE;\n:ENDIF;\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, 1);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 9, 9, "xSum", true, 0,
		},
		{
			"D2c_clobbered_top_inline_before_eval",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecFunction(\"Core.Templates.Init\");\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, 1);\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 8, 9, "xSum", true, 0,
		},
		{
			"D2d_execudf_bottom_inline",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     "ExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n",
			},
			"Core/Inner.ssl", 4, 9, "xSum", true, 0,
		},
		{
			"N2_d24_nested_inline_in_execudf_refused",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"SQLExecute(GetInlineCode('LocalSafe'));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"N2_ctrl_top_direct_own_inline_allowed",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"LocalSafe\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", false, 3,
		},
		// Defect 3: Sibling passedRunWhereSeen via :INCLUDEd and called SQLExecute/Eval helpers.
		{
			"N3a_called_lib_sqlexecute_sibling_static_sql_old",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", true, 0,
		},
		{
			"D3a_called_lib_sqlexecute_sibling_static_sql_new",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql});\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "nTotal", true, 0,
		},
		{
			"N3b_include_lib_sqlexecute_sibling_static_sql_old",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":INCLUDE Core.Lib;\n:PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"ExecIt\", {sSql});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"N3c_include_lib_sqlexecute_samefile_oobj_unnamed_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Lib.ssl":    ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Caller.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := \"SELECT ?oObj:DoWork()?\";\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\tDoProc(\"ExecIt\", {sSql});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"N3d_called_lib_sqlexecute_owner_hasUnnamed_new",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?oObj:DoWork()?\";\n:ENDPROC;\n",
				"Core/DoWork.ssl":  ":PROCEDURE DoWork;\n\t:RETURN ExecUdf(GetInlineCode(\"Tpl\"));\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Owner.ssl":   ":BEGININLINECODE Tpl;\n\t:RETURN nOther;\n:ENDINLINECODE;\n:PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal, oObj;\n\txVal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql});\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Owner.ssl", 11, 2, "nOther", true, 0,
		},
		{
			"N3e_called_lib_eval_sibling_codeblock_old",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetBlk;\n\t:RETURN {|| ExecFunction(\"Core.Reader.DoWork\")};\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS fnBlk;\n\t:RETURN Eval(fnBlk);\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Fetcher.GetBlk\");\n\tDoProc(\"Worker\", {fnBlk});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {fnBlk});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", true, 0,
		},
		{
			"N3f_called_lib_sqlexecute_sibling_textRunWhereSeen_old",
			map[string]string{
				"Core/Lookup.ssl":  ":PROCEDURE Find;\n\t:PARAMETERS sKey;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Lookup.Find', {sKey})?\";\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql, sKey;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Entry.ssl":   ":PROCEDURE Start;\n\tExecFunction(\"Core.Caller.Entry\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql, sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql, sKey});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"N3_ctrl_called_clean_lib_allowed",
			map[string]string{
				"Core/Fetcher.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?ExecFunction('Core.Reader.DoWork')?\";\n:ENDPROC;\n",
				"Core/Reader.ssl":  ":PROCEDURE DoWork;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Lib.ssl":     ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Caller.ssl":  ":PROCEDURE Entry;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Fetcher.GetTpl\");\n\tDoProc(\"Worker\", {sSql});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 8, 2, "xSum", false, 3,
		},
		// Defect 4: Callers entering via an :INCLUDEr (Core.Host.DoWork / Core.Host.Start / Core.Host.ReadIt).
		{
			"D4a_textReaching_via_includer_old",
			map[string]string{
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Host.ssl":   ":INCLUDE Core.Worker;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"D4b_textReaching_via_includer_new",
			map[string]string{
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Host.ssl":   ":INCLUDE Core.Worker;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {\"nOther\"});\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"N4b_textReaching_via_includer_plus_inline_lib",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Lib.ssl":    ":PROCEDURE RunQry;\n\t:RETURN SQLExecute(GetInlineCode(\"DynQry\"));\n:ENDPROC;\n",
				"Core/Worker.ssl": ":INCLUDE Core.Lib;\n:PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tDoProc(\"RunQry\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Host.ssl":   ":INCLUDE Core.Worker;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\tExecFunction(\"Core.Owner.Init\");\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		{
			"N4d_textReaching_via_includer_start_proc",
			map[string]string{
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Host.ssl":   ":INCLUDE Core.Worker;\n:PROCEDURE Start;\n\t:PARAMETERS sKey;\n\t:RETURN DoProc(\"DoWork\", {sKey});\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.Start\", {\"nTotal\"});\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"D4c_unbound_read_before_declare_via_includer",
			map[string]string{
				"Core/Worker.ssl": ":PROCEDURE ReadIt;\n\t:DECLARE nOut;\n\tnOut := nTotal;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nOut + nTotal;\n:ENDPROC;\n",
				"Core/Host.ssl":   ":INCLUDE Core.Worker;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\t:RETURN ExecFunction(\"Core.Host.ReadIt\");\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 2, 10, "xSum", true, 0,
		},
		{
			"N4_ctrl_includer_unrelated_key_allowed",
			map[string]string{
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
				"Core/Host.ssl":   ":INCLUDE Core.Worker;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {\"sUnrelated\"});\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", false, 2,
		},
		// Defect 5: Direct caller passing dynamic-lookup SQL/block/inline + key to RunsPassedCode callee.
		{
			"D5a_caller_passes_sql_getbyname_and_key_old",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {\"SELECT ?GetByName(sKey)?\", \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"N5a_caller_passes_sql_getbyname_and_key_new",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {\"SELECT ?GetByName(sKey)?\", \"nOther\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"D5b_caller_passes_block_getbyname_and_key_old",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {{|k| GetByName(k)}, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS fnBlk, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval(fnBlk, sKey);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"N5b_caller_passes_block_getbyname_and_key_new",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {{|k| GetByName(k)}, \"nOther\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS fnBlk, sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tEval(fnBlk, sKey);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"N5c_caller_passes_inline_dynqry_and_key_old",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := GetInlineCode(\"DynQry\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"N5_ctrl_caller_passes_static_sql_with_key_allowed",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {\"SELECT 1\", \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", false, 3,
		},
		// Defect 6 (D23): Unfetched :BEGININLINECODE must not leak into heldTargets or givenInFile.
		{
			"D6a_d23_unfetched_inline_held_allowed",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":BEGININLINECODE UnusedDoc;\n\tsTarget := \"Core.Reader.Run\";\n:ENDINLINECODE;\n:PROCEDURE Worker;\n\t:PARAMETERS sTarget;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 6, 2, "xSum", false, 3,
		},
		{
			"D6b_d23_unfetched_inline_given_allowed",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":BEGININLINECODE UnusedDoc;\n\tAAdd(sTarget, \"Core.Reader.Run\");\n:ENDINLINECODE;\n:PROCEDURE Worker;\n\t:PARAMETERS sTarget;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 6, 2, "xSum", false, 3,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}
}

// TestDecisionPass_Round42AllSixP1Server verifies end-to-end server rename and
// definition handling for all 6 confirmed P1 defects from Round 42 QA sign-off.
func TestDecisionPass_Round42AllSixP1Server(t *testing.T) {
	const tplRunIt = ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
	const outerWithTpl = ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Inner\");\n\t:RETURN nTotal;\n:ENDPROC;\n"

	// 1. Static-workspace cases for Defects 1, 2, 3, 5, 6.
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		// Defect 1: Same-file sibling dynamic-lookup builders with called/included helper.
		{
			"P3a_samefile_sibling_sql_getbyname_called_lib_old",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql, sKey;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Start;\n\t:RETURN ExecFunction(\"Core.Caller.Entry\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\t:DECLARE sSql;\n\tsSql := \"SELECT ?GetByName(sKey)?\";\n\tDoProc(\"Worker\", {sSql, sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql, sKey});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"P3b_samefile_sibling_sql_getbyname_called_lib_new",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql, sKey;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Start;\n\t:RETURN ExecFunction(\"Core.Caller.Entry\", {\"nOther\"});\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\t:DECLARE sSql;\n\tsSql := \"SELECT ?GetByName(sKey)?\";\n\tDoProc(\"Worker\", {sSql, sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql, sKey});\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "nOther", true, 0,
		},
		{
			"P3c_samefile_sibling_block_getbyname_called_lib_old",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE ExecIt;\n\t:PARAMETERS fnBlk, sKey;\n\t:RETURN Eval(fnBlk, sKey);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Start;\n\t:RETURN ExecFunction(\"Core.Caller.Entry\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\t:DECLARE fnBlk;\n\tfnBlk := {|k| GetByName(k)};\n\tDoProc(\"Worker\", {fnBlk, sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS fnBlk, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {fnBlk, sKey});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"P3d_samefile_sibling_inline_dynqry_called_lib_old",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Lib.ssl":    ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql, sKey;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Start;\n\tExecFunction(\"Core.Owner.Init\");\n\t:RETURN ExecFunction(\"Core.Caller.Entry\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\t:DECLARE sSql;\n\tsSql := GetInlineCode(\"DynQry\");\n\tDoProc(\"Worker\", {sSql, sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql, sKey});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", true, 0,
		},
		{
			"P3_ctrl_samefile_sibling_static_sql_allowed",
			map[string]string{
				"Core/Lib.ssl":    ":PROCEDURE ExecIt;\n\t:PARAMETERS sSql, sKey;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Start;\n\t:RETURN ExecFunction(\"Core.Caller.Entry\", {\"nTotal\"});\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Entry;\n\t:PARAMETERS sKey;\n\t:DECLARE sSql;\n\tsSql := \"SELECT 1\";\n\tDoProc(\"Worker\", {sSql, sKey});\n:ENDPROC;\n:PROCEDURE Worker;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.ExecIt\", {sSql, sKey});\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 9, 2, "xSum", false, 3,
		},
		// Defect 2: Clobber tracking bypasses before top-level :DECLARE.
		{
			"P2a_sequential_sql_marker_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?ExecFunction('Core.Templates.Init')?, ?SQLExecute(GetInlineCode('RunIt'))?\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"P2b_eval_trailing_arg_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, ExecFunction(\"Core.Templates.Init\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"P2d_for_loop_backedge_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\n:DECLARE i;\n:FOR i := 1 :TO 2;\n\tExecUdf(\"SQLExecute(GetInlineCode('RunIt'));\");\n\tExecFunction(\"Core.Templates.Init\");\n:NEXT;\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 11, 9, "xSum", true, 0,
		},
		{
			"P2f_direct_sql_property_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":PARAMETERS oObj;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(\"SELECT ?oObj:Trigger?\");\nSQLExecute(GetInlineCode(\"RunIt\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 9, 9, "xSum", true, 0,
		},
		// Defect 3: Outer held shadowing + SQL/concat/fetched-inline heldTargets & givenInFile.
		{
			"P1a_outer_shadow_sql_execudf_old",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\tSQLExecute([SELECT ?ExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\")?]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"P1a_outer_shadow_sql_execudf_new",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE xVal, sTarget;\n\txVal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\tSQLExecute([SELECT ?ExecUdf(\"sTarget := 'Core.Reader.Run'; ExecFunction(sTarget);\")?]);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "nTotal", true, 0,
		},
		{
			"P1b_sql_execudf_assign_outer_exec",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tSQLExecute([SELECT ?ExecUdf(\"sTarget := 'Core.Reader.Run';\")?]);\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"P1c_sql_aadd_unnamed",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:PARAMETERS aT;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(\"SELECT ?AAdd(aT, 'Core.Reader.Run')?\");\n\tExecFunction(aT[1]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 2, 10, "xSum", true, 0,
		},
		{
			"P1d_concat_execudf_assign_outer_exec",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tExecUdf(\"sTarget := \" + \"'Core.Reader.Run';\");\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"P1e_fetched_inline_assign_outer_exec",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":BEGININLINECODE SetTarget;\n\tsTarget := \"Core.Reader.Run\";\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tExecUdf(GetInlineCode(\"SetTarget\"));\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 4, 10, "xSum", true, 0,
		},
		// Defect 5: 3-file common-caller factory pattern (Helper -> Entry -> Worker).
		{
			"P5c_factory_sql_getbyname_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName(sKey)?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"P5c_factory_sql_getbyname_new",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName(sKey)?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql, \"nOther\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"P5d_factory_block_getbyname_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetBlk;\n\t:RETURN {|k| GetByName(k)};\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Helper.GetBlk\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {fnBlk, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS fnBlk, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval(fnBlk, sKey);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"P5e_factory_inline_dynqry_old",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"DynQry\");\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"P5_factory_passerReaching_block_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetBlk;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Helper.GetBlk\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {fnBlk});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval(fnBlk);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"P5_factory_passerReaching_block_new",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetBlk;\n\t:RETURN {|| nOther};\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Helper.GetBlk\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {fnBlk});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS fnBlk;\n\t:DECLARE xVal;\n\txVal := 10;\n\tEval(fnBlk);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"P5c_ctrl_factory_static_sql_allowed",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT 1\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", false, 3,
		},
		// Defect 6: Multi-segment & basename degradation prefixes on flat/unanchored scripts.
		{
			"P1f_flat_multisegment_prefix_old",
			map[string]string{
				"App/Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"App/Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"App.Core.Reader.\";\n\tExecUdf(\"sTarget += 'Run'; ExecFunction(sTarget);\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"App/Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"P1g_flat_basename_degrade_prefix_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:PARAMETERS sProc;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Legacy.Reader.\" + sProc);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 2, 10, "xSum", true, 0,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}

	// 2. Defect 4: Unsaved :INCLUDE in open buffer (didChange) synced for rename & definition.
	{
		w := newClassWorkspace(t, map[string]string{
			"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n:PROCEDURE ReadIt;\n\t:DECLARE nOut;\n\tnOut := nTotal;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN nOut + nTotal;\n:ENDPROC;\n",
			"Core/Host.ssl":   "/* empty;\n",
			"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Host.DoWork\", {\"nTotal\"});\n\t:RETURN ExecFunction(\"Core.Host.ReadIt\");\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Worker.ssl"], w.text["Core/Worker.ssl"])
		openDocument(w.s, w.uri["Core/Host.ssl"], "/* empty;\n")
		openDocument(w.s, w.uri["Core/Entry.ssl"], w.text["Core/Entry.ssl"])
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: ":INCLUDE Core.Worker;\n"}},
		}); err != nil {
			t.Fatalf("P6a didChange failed: %v", err)
		}
		// P6a: textReaching via unsaved :INCLUDE.
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Worker.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("P6a_unsaved_include_textReaching: accepted (%+v), want refusal", edit)
		}
		// P6a3: unbound read via unsaved :INCLUDE.
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Worker.ssl"])},
				Position:     protocol.Position{Line: 8, Character: 10},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("P6a3_unsaved_include_unbound_read: accepted (%+v), want refusal", edit)
		}
		// Live textDocument/definition on "Core.Host.DoWork" in Entry.ssl.
		defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Entry.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 25},
			},
		})
		if err != nil || defRes == nil {
			t.Errorf("P6a_live_definition: got (%+v, %v), want definition in Core/Worker.ssl", defRes, err)
		}
	}
}

// TestDecisionPass_Round43AllSixP1Server verifies end-to-end server rename and
// definition handling for all 6 confirmed P1 defects from Round 43 QA sign-off.
func TestDecisionPass_Round43AllSixP1Server(t *testing.T) {
	const tplRunIt = ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
	const outerWithTpl = ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Templates.Init\");\n\tExecFunction(\"Core.Inner\");\n\t:RETURN nTotal;\n:ENDPROC;\n"

	// 1. Static-workspace cases for Defects 1, 2, 3, 4, 5.
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		// Defect 1: GetInlineCode own-arg clobbers, nested loops, nested trailing call args.
		{
			"A1a_top_getinlinecode_arg_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"RunIt\", {ExecFunction(\"Core.Templates.Init\")}));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"A1b_top_getinlinecode_arg_property_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":PARAMETERS oObj;\n:BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"RunIt\", {oObj:Trigger}));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 8, 9, "xSum", true, 0,
		},
		{
			"A1c_nested_execudf_getinlinecode_arg_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\"SQLExecute(GetInlineCode('RunIt', {ExecFunction('Core.Templates.Init')}));\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"A1d_fetchesInline_external_template_rename_refused",
			map[string]string{
				"Core/Templates.ssl": ":BEGININLINECODE RunIt;\n\tx nA y\n:ENDINLINECODE;\n:DECLARE nA;\nnA := 1;\n:PROCEDURE Init;\n\t:RETURN nA;\n:ENDPROC;\n",
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nGetInlineCode(\"RunIt\", {ExecFunction(\"Core.Templates.Init\")});\n",
			},
			"Core/Templates.ssl", 4, 0, "nB", true, 0,
		},
		{
			"A1_ctrl_getinlinecode_clean_args_allowed",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"LocalSafe\", {\"nOther\"}));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", false, 3,
		},
		{
			"A2a_nested_for_loop_backedge_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nExecUdf(\":DECLARE i; :FOR i := 1 :TO 2; SQLExecute(GetInlineCode('RunIt')); ExecFunction('Core.Templates.Init'); :NEXT;\");\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"A3a_nested_eval_trailing_arg_clobber",
			map[string]string{
				"Core/Templates.ssl": tplRunIt,
				"Core/Outer.ssl":     outerWithTpl,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| Eval({|x| SQLExecute(GetInlineCode(\"RunIt\"))}, ExecFunction(\"Core.Templates.Init\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		// Defect 2: UnnamedRuns mutated targets + concatStringLiterals + runsUnspelledCode.
		{
			"B1a_aadd_initial_literal_refused",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tAAdd(aT, \"Core.Reader.Run\");\n\tExecFunction(aT[2]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B1b_sql_aadd_initial_literal_refused",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tSQLExecute(\"SELECT ?AAdd(aT, 'Core.Reader.Run')?\");\n\tExecFunction(aT[2]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B1c_setbyname_initial_literal_refused",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\tSetByName(\"sTarget\", \"Core.Reader.Run\");\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B1a_ctrl_initial_literal_no_aadd_allowed",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tExecFunction(aT[1]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", false, 3,
		},
		{
			"B2a_parenthesized_execudf_refused",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tExecUdf((\"sTarget := 'Core.Reader.Run';\"));\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B2b_dash_concat_execudf_refused",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tExecUdf(\"sTarget := \" - \"'Core.Reader.Run';\");\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B3a_unspelled_scode_assign_refused",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sCode, sTarget;\n\tnTotal := 10;\n\tsCode := \"sTarget := 'Core.Reader.Run';\";\n\tExecUdf(sCode);\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B3b_region_execudf_assign_refused",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":REGION SetTarget;\n\tsTarget := \"Core.Reader.Run\";\n:ENDREGION;\n:PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tExecUdf(GetRegion(\"SetTarget\"));\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 4, 10, "xSum", true, 0,
		},
		// Defect 3: callersReaching / runFromElsewhere on unsettled :CLASS receiver & ExecInternal.
		{
			"C1a_factory_class_unsettled_method_sql_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName(sKey)?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN oObj:DoWork(sSql, \"nTotal\");\n:ENDPROC;\n",
				"Core/Worker.ssl": ":CLASS Worker;\n:PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		{
			"C1a_factory_class_unsettled_method_sql_new",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName(sKey)?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN oObj:DoWork(sSql, \"nOther\");\n:ENDPROC;\n",
				"Core/Worker.ssl": ":CLASS Worker;\n:PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "nOther", true, 0,
		},
		{
			"C1b_factory_class_unsettled_method_block_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetBlk;\n\t:RETURN {|| nTotal};\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:DECLARE fnBlk;\n\tfnBlk := ExecFunction(\"Core.Helper.GetBlk\");\n\t:RETURN oObj:DoWork(fnBlk);\n:ENDPROC;\n",
				"Core/Worker.ssl": ":CLASS Worker;\n:PROCEDURE DoWork;\n\t:PARAMETERS fnBlk;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tEval(fnBlk);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		{
			"C1d_factory_class_execinternal_sql_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName(sKey)?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecInternal(oObj, \"DoWork\", {sSql, \"nTotal\"});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":CLASS Worker;\n:PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		{
			"C1_2file_class_unsettled_method_getbyname_old",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:PARAMETERS oObj;\n\t:RETURN oObj:DoWork(\"nTotal\");\n:ENDPROC;\n",
				"Core/Worker.ssl": ":CLASS Worker;\n:PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tGetByName(sKey);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 4, 2, "xSum", true, 0,
		},
		// Defect 4: Multi-builder factory (C2a) and external unfetched inline templates (C2c).
		{
			"C2a_two_builders_second_fetches_owner_inline",
			map[string]string{
				"Core/Owner.ssl":   ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN \"nTotal\";\n:ENDPROC;\n",
				"Core/HelperA.ssl": ":PROCEDURE Other;\n\t:PARAMETERS sX;\n\t:RETURN GetByName(sX);\n:ENDPROC;\n",
				"Core/HelperB.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"DynQry\");\n:ENDPROC;\n",
				"Core/Entry.ssl":   ":PROCEDURE Run;\n\t:DECLARE sSql, sA;\n\tsA := ExecFunction(\"Core.HelperA.Other\", {\"sDummy\"});\n\tsSql := ExecFunction(\"Core.HelperB.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql, sA});\n:ENDPROC;\n",
				"Core/Worker.ssl":  ":PROCEDURE DoWork;\n\t:PARAMETERS sSql, sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"C2c_plain_marker_in_owner_inline_2file",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?nTotal?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := GetInlineCode(\"DynQry\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"C2c_plain_marker_in_owner_inline_3file",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?nTotal?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"DynQry\");\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"C2c_built_key_getbyname_in_owner_inline_2file",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(\"n\" + \"Total\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := GetInlineCode(\"DynQry\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"C2c_built_key_getbyname_in_owner_inline_3file_new",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(\"n\" + \"Other\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN GetInlineCode(\"DynQry\");\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tExecFunction(\"Core.Owner.Init\");\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"C2c_direct_worker_fetches_owner_inline_built_key",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(\"n\" + \"Total\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:DECLARE nTotal, sSql;\n\tnTotal := 10;\n\tsSql := GetInlineCode(\"DynQry\");\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 2, 2, "xSum", true, 0,
		},
		{
			"C2c_direct_worker_fetches_owner_inline_key_in_owner_init",
			map[string]string{
				"Core/Owner.ssl":  ":BEGININLINECODE DynQry;\n\tSELECT ?GetByName(sKey)?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN \"nTotal\";\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal, sSql;\n\tnTotal := 10;\n\tsSql := GetInlineCode(\"DynQry\");\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		// Defect 5: textReaching must still run passedTextReaching when Worker has unrelated BuildsText proc.
		{
			"C3_worker_with_unrelated_buildstext_proc_factory_old",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName('n' + 'Total')?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tSQLExecute(sSql);\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE Other;\n\t:PARAMETERS sX;\n\t:RETURN GetByName(sX);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"C3_worker_with_unrelated_buildstext_proc_factory_new",
			map[string]string{
				"Core/Helper.ssl": ":PROCEDURE GetTpl;\n\t:RETURN \"SELECT ?GetByName('n' + 'Other')?\";\n:ENDPROC;\n",
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sSql;\n\tsSql := ExecFunction(\"Core.Helper.GetTpl\");\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sSql});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sSql;\n\t:DECLARE xVal;\n\txVal := 10;\n\tSQLExecute(sSql);\n\t:RETURN xVal;\n:ENDPROC;\n:PROCEDURE Other;\n\t:PARAMETERS sX;\n\t:RETURN GetByName(sX);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}

	// 2. Defect 6: Synchronous RevertLive on handleDidClose (zero sleep!).
	{
		var bigHost strings.Builder
		bigHost.WriteString(":INCLUDE Core.Worker;\n")
		for i := 0; i < 1500; i++ {
			bigHost.WriteString("/* padding line;\n")
		}
		w := newClassWorkspace(t, map[string]string{
			"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			"Core/Host.ssl":   bigHost.String(),
			"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Worker.ssl"], w.text["Core/Worker.ssl"])
		openDocument(w.s, w.uri["Core/Host.ssl"], bigHost.String())
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: "/* deleted;\n"}},
		}); err != nil {
			t.Fatalf("E1_reverse_big didChange failed: %v", err)
		}
		if err := w.s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
		}); err != nil {
			t.Fatalf("E1_reverse_big didClose failed: %v", err)
		}
		// Immediately (no sleep) request rename on Worker.nTotal: disk :INCLUDE must be restored.
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Worker.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("E1_reverse_big: accepted (%+v) immediately after didClose, want refusal", edit)
		}
	}
	{
		w := newClassWorkspace(t, map[string]string{
			"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:RETURN 1;\n:ENDPROC;\n",
			"Core/Host.ssl":   "/* empty;\n",
			"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.DoWork\");\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Entry.ssl"], w.text["Core/Entry.ssl"])
		openDocument(w.s, w.uri["Core/Host.ssl"], "/* empty;\n")
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: ":INCLUDE Core.Worker;\n"}},
		}); err != nil {
			t.Fatalf("E1_add_close didChange failed: %v", err)
		}
		if err := w.s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
		}); err != nil {
			t.Fatalf("E1_add_close didClose failed: %v", err)
		}
		// Immediately (no sleep) request definition on Core.Host.DoWork: unsaved :INCLUDE must be reverted.
		if defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Entry.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 25},
			},
		}); err != nil || defRes != nil {
			t.Errorf("E1_add_close: got (%+v, %v) immediately after didClose, want nil", defRes, err)
		}
	}
	{
		// E1_save_then_close: saving an added :INCLUDE via handleDidSave commits live state so
		// an immediate handleDidClose before ReindexAsync finishes does not revert to pre-save disk state.
		var bigSaved strings.Builder
		bigSaved.WriteString(":INCLUDE Core.Worker;\n")
		for i := 0; i < 1500; i++ {
			bigSaved.WriteString("/* saved padding;\n")
		}
		w := newClassWorkspace(t, map[string]string{
			"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			"Core/Host.ssl":   "/* empty;\n",
			"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {\"nTotal\"});\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Worker.ssl"], w.text["Core/Worker.ssl"])
		openDocument(w.s, w.uri["Core/Host.ssl"], "/* empty;\n")
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: bigSaved.String()}},
		}); err != nil {
			t.Fatalf("E1_save_then_close didChange failed: %v", err)
		}
		if err := os.WriteFile(uriToPath(w.uri["Core/Host.ssl"]), []byte(bigSaved.String()), 0644); err != nil {
			t.Fatalf("E1_save_then_close write failed: %v", err)
		}
		if err := w.s.handleDidSave(nopContext, &protocol.DidSaveTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
		}); err != nil {
			t.Fatalf("E1_save_then_close didSave failed: %v", err)
		}
		if err := w.s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Host.ssl"])},
		}); err != nil {
			t.Fatalf("E1_save_then_close didClose failed: %v", err)
		}
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Worker.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 2},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("E1_save_then_close: accepted (%+v) immediately after didSave+didClose, want refusal", edit)
		}
	}
}

// TestDecisionPass_Round44AllFourP1Server verifies end-to-end server behavior
// for all 4 confirmed P1 defect families from Round 44 QA sign-off.
func TestDecisionPass_Round44AllFourP1Server(t *testing.T) {
	const tplEval = ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:PARAMETERS fnCb;\n\t:RETURN Eval(fnCb);\n:ENDPROC;\n"
	const tplSQL = ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:PARAMETERS sSql;\n\t:RETURN SQLExecute(sSql);\n:ENDPROC;\n"
	const tplSimple = ":BEGININLINECODE RunIt;\n\tSELECT ?DoProc(\"Read\")?\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n"
	const outerRun = ":PROCEDURE Run;\n\t:DECLARE nTotal;\n\tnTotal := 99;\n\tExecFunction(\"Core.Inner\");\n\t:RETURN nTotal;\n:ENDPROC;\n"

	// 1. Static-workspace cases for Defects 2, 3, 4.
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		// Defect 2: '-' / '-=' concat, non-literal AAdd, dynamic SetByName, unfoldable StrTran.
		{
			"B_P3d_dash_execfunction_old",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Reader.\" - \"Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P3d_dash_execfunction_new",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nOther;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE xVal;\n\txVal := 10;\n\tExecFunction(\"Core.Reader.\" - \"Run\");\n\t:RETURN xVal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "nOther", true, 0,
		},
		{
			"B_P3e_dash_createudobject",
			map[string]string{
				"Core/MyCls.ssl":  ":CLASS MyCls;\n:PROCEDURE Constructor;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, oObj;\n\tnTotal := 10;\n\toObj := CreateUdObject(\"Core.\" - \"MyCls\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P3f_dash_prefix_execfunction",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:PARAMETERS sRest;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.\" - sRest);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 2, 10, "xSum", true, 0,
		},
		{
			"B_P3a_dash_reassign_after_safe",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\tsTarget := \"Core.Reader.\" - \"Run\";\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P3b_minuseq_trim_concat",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Reader. \";\n\tsTarget -= \"Run\";\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P1a_aadd_var_old",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT, sNext;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tsNext := \"Core.Reader.Run\";\n\tAAdd(aT, sNext);\n\tExecFunction(aT[2]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P1b_aadd_paren_lit",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tAAdd(aT, (\"Core.Reader.Run\"));\n\tExecFunction(aT[2]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P1c_aadd_upper_lit",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tAAdd(aT, Upper(\"Core.Reader.Run\"));\n\tExecFunction(aT[2]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P1d_sql_aadd_var",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, aT, sNext;\n\tnTotal := 10;\n\taT := {\"Core.Safe.Run\"};\n\tsNext := \"Core.Reader.Run\";\n\tSQLExecute(\"SELECT ?AAdd(aT, sNext)?\");\n\tExecFunction(aT[2]);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P2_dynamic_setbyname",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget, sVar;\n\tnTotal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\tsVar := \"sTarget\";\n\tSetByName(sVar, \"Core.Reader.Run\");\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		{
			"B_P3c_strtran_after_safe",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\tsTarget := StrTran(\"Core.X.Run\", \"X\", \"Reader\");\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "xSum", true, 0,
		},
		// Defect 3: stored/deferred top-level code blocks & SQL strings with GetInlineCode.
		{
			"A_P1_stored_block_execfunction",
			map[string]string{
				"Core/Templates.ssl": tplEval,
				"Core/Outer.ssl":     outerRun,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nfnRun := {|| SQLExecute(GetInlineCode(\"RunIt\"))};\nExecFunction(\"Core.Templates.Init\", {fnRun});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 8, 9, "xSum", true, 0,
		},
		{
			"A_P1b_stored_block_doproc",
			map[string]string{
				"Core/Templates.ssl": tplSimple,
				"Core/Outer.ssl":     outerRun,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nfnRun := {|| SQLExecute(GetInlineCode(\"RunIt\"))};\nDoProc(\"RunWithInit\", {fnRun});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE RunWithInit;\n\t:PARAMETERS fnCb;\n\tExecFunction(\"Core.Templates.Init\");\n\t:RETURN Eval(fnCb);\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 8, 9, "xSum", true, 0,
		},
		{
			"A_P2_stored_sql_execfunction",
			map[string]string{
				"Core/Templates.ssl": tplSQL,
				"Core/Outer.ssl":     outerRun,
				"Core/Inner.ssl":     ":BEGININLINECODE RunIt;\n\tSELECT 1\n:ENDINLINECODE;\nsSql := \"SELECT ?SQLExecute(GetInlineCode('RunIt'))?\";\nExecFunction(\"Core.Templates.Init\", {sSql});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 8, 9, "xSum", true, 0,
		},
		{
			"A_d24_nested_eval_inline_refused",
			map[string]string{
				"Core/Templates.ssl": tplSimple,
				"Core/Outer.ssl":     outerRun,
				"Core/Inner.ssl":     ":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nEval({|| SQLExecute(GetInlineCode(\"LocalSafe\"))});\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", true, 0,
		},
		{
			"A_ctrl_top_direct_own_inline_allowed",
			map[string]string{
				"Core/Templates.ssl": tplSimple,
				"Core/Outer.ssl":     outerRun,
				"Core/Inner.ssl":     ":BEGININLINECODE LocalSafe;\n\tSELECT 1\n:ENDINLINECODE;\nSQLExecute(GetInlineCode(\"LocalSafe\"));\n:DECLARE nTotal;\nnTotal := 10;\n:PROCEDURE Read;\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Inner.ssl", 7, 9, "xSum", false, 3,
		},
		// Defect 4: direct callers fetching key names from external :BEGININLINECODE blocks.
		{
			"D_P1_caller_fetches_key_inline_old",
			map[string]string{
				"Core/KeyOwner.ssl": ":BEGININLINECODE KeyName;\n\tnTotal\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":    ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tExecFunction(\"Core.KeyOwner.Init\");\n\tsKey := AllTrim(GetInlineCode(\"KeyName\"));\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sKey});\n:ENDPROC;\n",
				"Core/Worker.ssl":   ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"D_P1_caller_fetches_key_inline_new",
			map[string]string{
				"Core/KeyOwner.ssl": ":BEGININLINECODE KeyName;\n\tnOther\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":    ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tExecFunction(\"Core.KeyOwner.Init\");\n\tsKey := AllTrim(GetInlineCode(\"KeyName\"));\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sKey});\n:ENDPROC;\n",
				"Core/Worker.ssl":   ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE xVal;\n\txVal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "nOther", true, 0,
		},
		{
			"D_P1_caller_fetches_key_inline_included",
			map[string]string{
				"Core/KeyOwner.ssl": ":BEGININLINECODE KeyName;\n\tnTotal\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Host.ssl":     ":INCLUDE Core.Worker;\n",
				"Core/Entry.ssl":    ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tExecFunction(\"Core.KeyOwner.Init\");\n\tsKey := AllTrim(GetInlineCode(\"KeyName\"));\n\t:RETURN ExecFunction(\"Core.Host.DoWork\", {sKey});\n:ENDPROC;\n",
				"Core/Worker.ssl":   ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", true, 0,
		},
		{
			"D_P1_ctrl_caller_fetches_unrelated_key_allowed",
			map[string]string{
				"Core/KeyOwner.ssl": ":BEGININLINECODE KeyName;\n\tsOther\n:ENDINLINECODE;\n:PROCEDURE Init;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Entry.ssl":    ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tExecFunction(\"Core.KeyOwner.Init\");\n\tsKey := AllTrim(GetInlineCode(\"KeyName\"));\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sKey});\n:ENDPROC;\n",
				"Core/Worker.ssl":   ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 3, 2, "xSum", false, 2,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}

	// 2. Defect 1: didSave + immediate didClose keeps saved procedures & real NameRange (zero sleep!).
	{
		var pad strings.Builder
		for i := 0; i < 1500; i++ {
			pad.WriteString("/* padding line;\n")
		}
		origLib := ":PROCEDURE ReadIt;\n\t:RETURN nTotal;\n:ENDPROC;\n" + pad.String()
		savedLib := ":PROCEDURE ReadIt;\n\t:RETURN nTotal;\n:ENDPROC;\n:PROCEDURE AddedProc;\n\t:RETURN DoProc(\"ReadIt\");\n:ENDPROC;\n" + pad.String()
		w := newClassWorkspace(t, map[string]string{
			"Core/Lib.ssl":    origLib,
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.AddedProc\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		openDocument(w.s, w.uri["Core/Lib.ssl"], origLib)
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: savedLib}},
		}); err != nil {
			t.Fatalf("E_P1 didChange failed: %v", err)
		}
		// Live SyncLiveProcedures must populate real NameRange (line 3, not 0:0) even before save.
		w.s.syncLiveProcedures()
		if res := w.s.workspaceIndex.ResolveDispatchTarget("Core.Lib.AddedProc"); len(res) != 1 || res[0].Range.Start.Line != 3 {
			t.Errorf("E_P1_live_unsaved_proc_name_range: got %+v, want line 3 NameRange", res)
		}
		if err := os.WriteFile(uriToPath(w.uri["Core/Lib.ssl"]), []byte(savedLib), 0644); err != nil {
			t.Fatalf("E_P1 write failed: %v", err)
		}
		if err := w.s.handleDidSave(nopContext, &protocol.DidSaveTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
		}); err != nil {
			t.Fatalf("E_P1 didSave failed: %v", err)
		}
		// Add a 2nd UNSAVED procedure after didSave, then close without saving the 2nd edit.
		unsaved2 := savedLib + ":PROCEDURE AddedProc2;\n\t:RETURN 2;\n:ENDPROC;\n"
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
				Version:                3,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: unsaved2}},
		}); err != nil {
			t.Fatalf("E_P1 didChange 2nd edit failed: %v", err)
		}
		if err := w.s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
		}); err != nil {
			t.Fatalf("E_P1 didClose failed: %v", err)
		}
		// Immediately (zero sleep): rename on Caller.nTotal must be REFUSED.
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("E_P1_save_close_added_proc_rename: accepted (%+v), want refusal", edit)
		}
		// Immediately (zero sleep): definition on Core.Lib.AddedProc must resolve to line 3 (not nil, not 0:0).
		defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 25},
			},
		})
		loc, ok := defRes.(protocol.Location)
		if err != nil || !ok || loc.Range.Start.Line != 3 {
			t.Errorf("E_P1_save_close_added_proc_definition: got (%+v, %v), want Location on line 3", defRes, err)
		}
		// Unsaved AddedProc2 must NOT linger after didClose.
		if res := w.s.workspaceIndex.ResolveDispatchTarget("Core.Lib.AddedProc2"); len(res) != 0 {
			t.Errorf("E_P1_unsaved_2nd_edit_reverted: AddedProc2 still resolves: %+v", res)
		}
	}
	{
		// Newly saved unbound read in a previously empty file must refuse rename immediately after didSave+didClose.
		savedLib := ":PROCEDURE AddedProc;\n\t:RETURN nTotal;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Lib.ssl":    "/* empty;\n",
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.AddedProc\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		openDocument(w.s, w.uri["Core/Lib.ssl"], "/* empty;\n")
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: savedLib}},
		}); err != nil {
			t.Fatalf("E_P1_unbound didChange failed: %v", err)
		}
		if err := os.WriteFile(uriToPath(w.uri["Core/Lib.ssl"]), []byte(savedLib), 0644); err != nil {
			t.Fatalf("E_P1_unbound write failed: %v", err)
		}
		if err := w.s.handleDidSave(nopContext, &protocol.DidSaveTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
		}); err != nil {
			t.Fatalf("E_P1_unbound didSave failed: %v", err)
		}
		if err := w.s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
		}); err != nil {
			t.Fatalf("E_P1_unbound didClose failed: %v", err)
		}
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("E_P1_save_close_new_unbound_read_rename: accepted (%+v), want refusal", edit)
		}
	}
}

// TestDecisionPass_Round45ServerIndexSyncAndOpenNewName verifies:
//   - 4a: variableNameTakenByInclude refuses newName read/declared :PUBLIC by an open unsaved/unindexed file;
//   - 4b: handleDidSave on a brand-new open unindexed file synchronously indexes it (zero sleep);
//   - 4c: handleDidChangeWatchedFiles marks open files diskDirtyOpen so immediate didClose synchronously
//     indexes the external disk change without racing ReindexAsync (zero sleep);
//   - End-to-end server verification of Round 45 P2 false-refusal fix (oDict:SetByName) and StringNames '-'/'-='.
func TestDecisionPass_Round45ServerIndexSyncAndOpenNewName(t *testing.T) {
	// 1. 4a: Open unsaved/unindexed file reading newName unbound refuses rename; local-only newName allowed.
	{
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nOld;\n\tnOld := 10;\n\tExecFunction(\"Core.NewReader.Run\");\n\t:RETURN nOld;\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		newReaderURI := pathToURI(filepath.Join(w.dir, "Core", "NewReader.ssl"))
		openDocument(w.s, newReaderURI, ":PROCEDURE Run;\n\t:RETURN nNew;\n:ENDPROC;\n")
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "nNew",
		}); err == nil {
			t.Errorf("4a_open_unindexed_newName_unbound_read: accepted (%+v), want refusal", edit)
		}
		// Control: open unsaved file with ONLY local :DECLARE nNew must NOT refuse.
		openDocument(w.s, newReaderURI, ":PROCEDURE Run;\n\t:DECLARE nNew;\n\tnNew := 1;\n\t:RETURN nNew;\n:ENDPROC;\n")
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "nNew",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Caller.ssl"])]) != 3 {
			t.Errorf("4a_ctrl_open_unindexed_local_only: got (%+v, %v), want 3 edits", edit, err)
		}
	}

	// 2. 4b: Brand-new file written to disk + didSave while STILL OPEN is immediately indexed (zero sleep!).
	{
		var pad strings.Builder
		for i := 0; i < 1500; i++ {
			pad.WriteString("/* padding line;\n")
		}
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.BrandNew.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		brandNewPath := filepath.Join(w.dir, "Core", "BrandNew.ssl")
		brandNewURI := pathToURI(brandNewPath)
		brandNewSrc := ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n" + pad.String()
		openDocument(w.s, brandNewURI, brandNewSrc)
		if err := os.WriteFile(brandNewPath, []byte(brandNewSrc), 0644); err != nil {
			t.Fatalf("4b write failed: %v", err)
		}
		if err := w.s.handleDidSave(nopContext, &protocol.DidSaveTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(brandNewURI)},
		}); err != nil {
			t.Fatalf("4b didSave failed: %v", err)
		}
		// Immediately (still open, zero sleep): definition must jump to BrandNew.Run line 0.
		defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 20},
			},
		})
		loc, ok := defRes.(protocol.Location)
		if err != nil || !ok || canonicalURI(loc.URI) != canonicalURI(brandNewURI) || loc.Range.Start.Line != 0 {
			t.Errorf("4b_brand_new_didSave_still_open_definition: got (%+v, %v), want Location in BrandNew.ssl line 0", defRes, err)
		}
	}

	// 3. 4c: External disk write + didChangeWatchedFiles while open unchanged + immediate didClose (zero sleep!).
	{
		var pad strings.Builder
		for i := 0; i < 1500; i++ {
			pad.WriteString("/* padding line;\n")
		}
		origLib := ":PROCEDURE Safe;\n\t:RETURN 1;\n:ENDPROC;\n" + pad.String()
		extLib := ":PROCEDURE Safe;\n\t:RETURN 1;\n:ENDPROC;\n:PROCEDURE AddedExt;\n\t:RETURN nTotal;\n:ENDPROC;\n" + pad.String()
		w := newClassWorkspace(t, map[string]string{
			"Core/Lib.ssl":    origLib,
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Lib.AddedExt\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		openDocument(w.s, w.uri["Core/Lib.ssl"], origLib)
		if err := os.WriteFile(uriToPath(w.uri["Core/Lib.ssl"]), []byte(extLib), 0644); err != nil {
			t.Fatalf("4c external write failed: %v", err)
		}
		if err := w.s.handleDidChangeWatchedFiles(nopContext, &protocol.DidChangeWatchedFilesParams{
			Changes: []protocol.FileEvent{{
				URI:  protocol.DocumentUri(w.uri["Core/Lib.ssl"]),
				Type: protocol.FileChangeTypeChanged,
			}},
		}); err != nil {
			t.Fatalf("4c didChangeWatchedFiles failed: %v", err)
		}
		if err := w.s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
		}); err != nil {
			t.Fatalf("4c didClose failed: %v", err)
		}
		// Immediately (zero sleep): AddedExt must be in the index and refuse rename.
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "xSum",
		}); err == nil {
			t.Errorf("4c_watched_while_open_then_close_rename: accepted (%+v), want refusal", edit)
		}
		defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 3, Character: 20},
			},
		})
		loc, ok := defRes.(protocol.Location)
		if err != nil || !ok || loc.Range.Start.Line != 3 {
			t.Errorf("4c_watched_while_open_then_close_definition: got (%+v, %v), want Location line 3", defRes, err)
		}
	}

	// 4. End-to-end server checks for P2 oDict:SetByName false-refusal fix & StringNames '-' / '-='.
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		{
			"p2_member_setbyname_no_false_refusal",
			map[string]string{
				"Core/Safe.ssl":   ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:PARAMETERS oDict, sKey;\n\t:DECLARE nTotal, sTarget;\n\tnTotal := 10;\n\tsTarget := \"Core.Safe.Run\";\n\toDict:SetByName(sKey, 1);\n\tExecFunction(sTarget);\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 2, 10, "xSum", false, 3,
		},
		{
			"dash_trim_key_getbyname_refused",
			map[string]string{
				"Core/Entry.ssl":  ":PROCEDURE Run;\n\t:DECLARE sKey;\n\tsKey := \"nTo  \" - \"tal\";\n\t:RETURN ExecFunction(\"Core.Worker.DoWork\", {sKey});\n:ENDPROC;\n",
				"Core/Worker.ssl": ":PROCEDURE DoWork;\n\t:PARAMETERS sKey;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\t:RETURN GetByName(sKey);\n:ENDPROC;\n",
			},
			"Core/Worker.ssl", 2, 10, "xSum", true, 0,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}
}

// TestDecisionPass_Round46EverydayRenameAndOpenInlineIsolation ratchets the 5
// genuine everyday-SSL & D23 defects found by independent D24 sign-off:
//   - F1: Same-file / inline :PROCEDURE sharing a variable's spelling must NOT
//     bypass cross-file or :INCLUDE variable rename safety checks (oldName & newName);
//   - F2: Open unsaved/unindexed workspace file declaring :PUBLIC oldName must
//     refuse rename symmetrically with indexed files and newName;
//   - F3: Renaming a cross-file procedure from a dotted dispatch call site must
//     NOT be falsely refused by caller-side variable checks;
//   - F4: Open-file overlayResolutions, renderResolutionHover, and fileProceduresOf
//     must ignore :PROCEDURE declarations inside :BEGININLINECODE (D23).
func TestDecisionPass_Round46EverydayRenameAndOpenInlineIsolation(t *testing.T) {
	// 1. Finding 1: same-named :PROCEDURE (real or inside :BEGININLINECODE) must not bypass variable checks.
	for _, tc := range []struct {
		name      string
		files     map[string]string
		editURI   string
		line      uint32
		col       uint32
		newName   string
		wantErr   bool
		wantEdits int
	}{
		{
			"F1a_same_named_proc_called_unbound_read",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Reader.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n\n:PROCEDURE nTotal;\n\t:RETURN 1;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "nNew", true, 0,
		},
		{
			"F1b_same_named_proc_include_shared_var",
			map[string]string{
				"Core/Consts.ssl": ":PUBLIC gLimit;\ngLimit := 10;\n",
				"Core/Use.ssl":    ":INCLUDE Core.Consts;\nnOut := gLimit + 1;\n:PROCEDURE gLimit;\n\t:RETURN 1;\n:ENDPROC;\n",
			},
			"Core/Use.ssl", 1, 8, "gNew", true, 0,
		},
		{
			"F1c_inline_proc_same_name_called_unbound_read",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":BEGININLINECODE Tpl;\n:PROCEDURE nTotal;\n\t:RETURN 1;\n:ENDPROC;\n:ENDINLINECODE;\n:PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Reader.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 6, 10, "nNew", true, 0,
		},
		{
			"F1d_same_named_proc_newName_capture",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nNew;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nOld;\n\tnOld := 10;\n\tExecFunction(\"Core.Reader.Run\");\n\t:RETURN nOld;\n:ENDPROC;\n\n:PROCEDURE nOld;\n\t:RETURN 1;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 1, 10, "nNew", true, 0,
		},
		{
			"F1_ctrl_rename_proc_header_still_works",
			map[string]string{
				"Core/Reader.ssl": ":PROCEDURE Run;\n\t:RETURN nTotal;\n:ENDPROC;\n",
				"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nTotal;\n\tnTotal := 10;\n\tExecFunction(\"Core.Reader.Run\");\n\t:RETURN nTotal;\n:ENDPROC;\n\n:PROCEDURE nTotal;\n\t:RETURN 1;\n:ENDPROC;\n",
			},
			"Core/Caller.ssl", 7, 12, "RenamedProc", false, 1,
		},
	} {
		w := newClassWorkspace(t, tc.files)
		openDocument(w.s, w.uri[tc.editURI], tc.files[tc.editURI])
		edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri[tc.editURI])},
				Position:     protocol.Position{Line: tc.line, Character: tc.col},
			},
			NewName: tc.newName,
		})
		if tc.wantErr && err == nil {
			t.Errorf("%s: accepted (%+v), want refusal", tc.name, edit)
		}
		if !tc.wantErr && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri[tc.editURI])]) != tc.wantEdits) {
			t.Errorf("%s: got (%+v, %v), want %d edits", tc.name, edit, err, tc.wantEdits)
		}
	}

	// 2. Finding 2: open unsaved/unindexed file declaring :PUBLIC oldName must refuse; local-only :DECLARE allowed.
	{
		w := newClassWorkspace(t, map[string]string{
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:DECLARE nOld;\n\tnOld := 10;\n\tExecFunction(\"Core.NewPub\");\n\t:RETURN nOld;\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		newPubURI := pathToURI(filepath.Join(w.dir, "Core", "NewPub.ssl"))
		openDocument(w.s, newPubURI, ":PUBLIC nOld;\nnOld := 42;\n")
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "nNew",
		}); err == nil {
			t.Errorf("F2_open_unsaved_public_oldName: accepted (%+v), want refusal", edit)
		}
		// Control: local-only :DECLARE nOld must still allow rename.
		openDocument(w.s, newPubURI, ":PROCEDURE Run;\n\t:DECLARE nOld;\n\tnOld := 1;\n\t:RETURN nOld;\n:ENDPROC;\n")
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 10},
			},
			NewName: "nNew",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Caller.ssl"])]) != 3 {
			t.Errorf("F2_ctrl_open_unsaved_local_only: got (%+v, %v), want 3 edits", edit, err)
		}
	}

	// 3. Finding 3: cross-file procedure rename from dotted dispatch call site not blocked by caller-side variables.
	{
		// 3a: :INCLUDE declares :PUBLIC Run, NewRun.
		w := newClassWorkspace(t, map[string]string{
			"Core/Consts.ssl": ":PUBLIC Run, NewRun;\n",
			"Core/Lib.ssl":    ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
			"Core/Caller.ssl": ":INCLUDE Core.Consts;\n:PROCEDURE Main;\n\t:RETURN ExecFunction(\"Core.Lib.Run\");\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		if prep, err := w.s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 33},
			},
		}); err != nil || prep == nil {
			t.Errorf("F3a_prepareRename_dispatch_with_include_var: got (%+v, %v), want non-nil range", prep, err)
		}
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 2, Character: 33},
			},
			NewName: "NewRun",
		}); err != nil || edit == nil || len(edit.Changes) != 2 {
			t.Errorf("F3a_rename_dispatch_with_include_var: got (%+v, %v), want 2-file WorkspaceEdit", edit, err)
		}
	}
	{
		// 3b: open unsaved Scratch.ssl reads Run unbound (no :INCLUDE).
		w := newClassWorkspace(t, map[string]string{
			"Core/Lib.ssl":    ":PROCEDURE Run;\n\t:RETURN 1;\n:ENDPROC;\n",
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:RETURN ExecFunction(\"Core.Lib.Run\");\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		scratchURI := pathToURI(filepath.Join(w.dir, "Core", "Scratch.ssl"))
		openDocument(w.s, scratchURI, ":PROCEDURE Tmp;\n\t:RETURN Run;\n:ENDPROC;\n")
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 33},
			},
			NewName: "NewRun",
		}); err != nil || edit == nil || len(edit.Changes) != 2 {
			t.Errorf("F3b_rename_dispatch_with_unsaved_reader: got (%+v, %v), want 2-file WorkspaceEdit", edit, err)
		}
	}

	// 4. Finding 4 (D23): open-file overlayResolutions, renderResolutionHover, and fileProceduresOf ignore :BEGININLINECODE.
	{
		libSrc := ":BEGININLINECODE Snippet;\n:PROCEDURE Run;\n\t:PARAMETERS sFake;\n\t:RETURN 99;\n:ENDPROC;\n:ENDINLINECODE;\n\n:PROCEDURE Run;\n\t:PARAMETERS sReal;\n\t:RETURN 1;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Lib.ssl":    libSrc,
			"Core/Caller.ssl": ":PROCEDURE Main;\n\t:RETURN ExecFunction(\"Core.Lib.Run\");\n:ENDPROC;\n",
		})
		openDocument(w.s, w.uri["Core/Caller.ssl"], w.text["Core/Caller.ssl"])
		openDocument(w.s, w.uri["Core/Lib.ssl"], libSrc)

		defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 33},
			},
		})
		loc, ok := defRes.(protocol.Location)
		if err != nil || !ok || loc.Range.Start.Line != 7 {
			t.Errorf("F4a_open_definition_skips_inline_proc: got (%+v, %v), want Location line 7", defRes, err)
		}

		hov, err := w.s.handleHover(nopContext, &protocol.HoverParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 33},
			},
		})
		if err != nil || hov == nil {
			t.Fatalf("F4b_open_hover_skips_inline_proc: got (%+v, %v), want hover", hov, err)
		}
		mc, _ := hov.Contents.(protocol.MarkupContent)
		if !strings.Contains(mc.Value, "sReal") || strings.Contains(mc.Value, "sFake") {
			t.Errorf("F4b_open_hover_skips_inline_proc: got %q, want sReal and not sFake", mc.Value)
		}

		// Unsaved edit wrapping real Run into :BEGININLINECODE must return nil definition.
		wrapped := ":BEGININLINECODE Snippet;\n:PROCEDURE Run;\n\t:PARAMETERS sFake;\n\t:RETURN 99;\n:ENDPROC;\n:ENDINLINECODE;\n"
		if err := w.s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
			TextDocument: protocol.VersionedTextDocumentIdentifier{
				TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Lib.ssl"])},
				Version:                2,
			},
			ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: wrapped}},
		}); err != nil {
			t.Fatalf("F4a_wrap didChange failed: %v", err)
		}
		if defRes, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Caller.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 33},
			},
		}); err != nil || defRes != nil {
			t.Errorf("F4a_open_wrapped_into_inline_returns_nil: got (%+v, %v), want nil", defRes, err)
		}
	}
	{
		// F4c: open :INCLUDEd file with :PROCEDURE Ghost only inside :BEGININLINECODE must not refuse rename RealProc -> Ghost.
		libSrc := ":BEGININLINECODE Snippet;\n:PROCEDURE Ghost;\n\t:RETURN 1;\n:ENDPROC;\n:ENDINLINECODE;\n"
		mainSrc := ":INCLUDE Core.Lib;\n:PROCEDURE RealProc;\n\t:RETURN 1;\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			"Core/Lib.ssl":  libSrc,
			"Core/Main.ssl": mainSrc,
		})
		openDocument(w.s, w.uri["Core/Lib.ssl"], libSrc)
		openDocument(w.s, w.uri["Core/Main.ssl"], mainSrc)
		if edit, err := w.s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(w.uri["Core/Main.ssl"])},
				Position:     protocol.Position{Line: 1, Character: 12},
			},
			NewName: "Ghost",
		}); err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(w.uri["Core/Main.ssl"])]) != 1 {
			t.Errorf("F4c_open_include_inline_proc_no_duplicate_refusal: got (%+v, %v), want 1 edit", edit, err)
		}
	}
}

func TestHolisticQA_FlatUnknownProcSQLDSRenameAndDiagCache(t *testing.T) {
	// C1: 3-part ExecFunction("FlatCat.Helpers.Missing", {1}) in a flat
	// (non-canonical, unanchored) workspace must report unknown_procedure,
	// while existing procedures and scripts in other folders stay silent.
	{
		dir := t.TempDir()
		flatCatDir := filepath.Join(dir, "FlatCat")
		otherCatDir := filepath.Join(dir, "OtherCat")
		if err := os.MkdirAll(flatCatDir, 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.MkdirAll(otherCatDir, 0o755); err != nil {
			t.Fatal(err)
		}
		helpersPath := filepath.Join(flatCatDir, "Helpers.ssl")
		callerPath := filepath.Join(flatCatDir, "Caller.ssl")
		helpersSrc := ":PROCEDURE Present;\n\t:PARAMETERS nX;\n\t:RETURN nX;\n:ENDPROC;\n"
		callerSrc := ":PROCEDURE Run;\n\tExecFunction(\"FlatCat.Helpers.Missing\", {1});\n\tExecFunction(\"FlatCat.Helpers.Present\", {1});\n\tExecFunction(\"OtherCat.Helpers.Missing\", {1});\n:ENDPROC;\n"
		if err := os.WriteFile(helpersPath, []byte(helpersSrc), 0o644); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(callerPath, []byte(callerSrc), 0o644); err != nil {
			t.Fatal(err)
		}
		s := NewSSLServer()
		wi := NewWorkspaceIndex([]string{pathToURI(dir)})
		if err := wi.IndexFile(pathToURI(helpersPath)); err != nil {
			t.Fatal(err)
		}
		if err := wi.IndexFile(pathToURI(callerPath)); err != nil {
			t.Fatal(err)
		}
		s.workspaceIndex = wi
		callerURI := canonicalURI(pathToURI(callerPath))
		openDocument(s, callerURI, callerSrc)
		_, _, diags, _, ok := s.computeDiagnostics(callerURI)
		if !ok {
			t.Fatal("computeDiagnostics failed")
		}
		var unknownLines []int
		for _, d := range diags {
			if d.Code == "unknown_procedure" {
				unknownLines = append(unknownLines, d.Range.Start.Line)
			}
		}
		if len(unknownLines) != 1 || unknownLines[0] != 1 {
			t.Errorf("C1 flat unknown_procedure lines = %v, want [1] (all diags: %+v)", unknownLines, diags)
		}

		// S4: verify diagnostic cache invalidation when workspace index or settings change.
		if err := os.WriteFile(helpersPath, []byte(helpersSrc+":PROCEDURE Missing;\n\t:PARAMETERS nX;\n\t:RETURN nX;\n:ENDPROC;\n"), 0o644); err != nil {
			t.Fatal(err)
		}
		if err := wi.IndexFile(pathToURI(helpersPath)); err != nil {
			t.Fatal(err)
		}
		_, _, diagsAfterIndex, _, _ := s.computeDiagnostics(callerURI)
		for _, d := range diagsAfterIndex {
			if d.Code == "unknown_procedure" {
				t.Errorf("S4 diag cache failed to invalidate after workspaceIndex.IndexFile: %+v", d)
			}
		}
		s.settings.Diagnostics.RuleOverrides = map[string]string{"keyword_uppercase": "off"}
		_, _, _, _, _ = s.computeDiagnostics(callerURI)
	}

	// C3: renaming a local variable used in `SQLExecute(sSql)` with `?sStatus?`
	// must succeed when the script calls `RunDS` on a SQL-mode data source whose
	// `:PARAMETERS` happens to declare `sStatus`, while still refusing for an
	// SSL-mode data source that declares `sStatus`.
	{
		dir := t.TempDir()
		dsDir := filepath.Join(dir, "Data Sources", "Orders")
		scDir := filepath.Join(dir, "Server Scripts", "Orders")
		if err := os.MkdirAll(dsDir, 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.MkdirAll(scDir, 0o755); err != nil {
			t.Fatal(err)
		}
		sqlDSPath := filepath.Join(dsDir, "GetPending.ds")
		sslDSPath := filepath.Join(dsDir, "RunDynamic.ds")
		callerSQLPath := filepath.Join(scDir, "CallerSQL.ssl")
		callerSSLPath := filepath.Join(scDir, "CallerSSL.ssl")

		sqlDSSrc := ":PARAMETERS sStatus;\nSELECT ORDER_ID FROM ORDERS WHERE STATUS = ?sStatus?\n"
		sslDSSrc := ":PARAMETERS sStatus;\n:DECLARE aRows;\naRows := {};\n:RETURN aRows;\n"
		callerSQLSrc := ":PROCEDURE Run;\n\t:DECLARE sStatus, sSql, aRows;\n\tsStatus := \"OPEN\";\n\tsSql := \"SELECT * FROM ORDERS WHERE STATUS = ?sStatus?\";\n\taRows := SQLExecute(sSql);\n\tRunDS(\"Orders.GetPending\", {sStatus});\n\t:RETURN aRows;\n:ENDPROC;\n"
		callerSSLSrc := ":PROCEDURE Run;\n\t:DECLARE sStatus, sSql, aRows;\n\tsStatus := \"OPEN\";\n\tsSql := \"SELECT * FROM ORDERS WHERE STATUS = ?sStatus?\";\n\taRows := SQLExecute(sSql);\n\tRunDS(\"Orders.RunDynamic\", {sStatus});\n\t:RETURN aRows;\n:ENDPROC;\n"
		for p, src := range map[string]string{
			sqlDSPath:     sqlDSSrc,
			sslDSPath:     sslDSSrc,
			callerSQLPath: callerSQLSrc,
			callerSSLPath: callerSSLSrc,
		} {
			if err := os.WriteFile(p, []byte(src), 0o644); err != nil {
				t.Fatal(err)
			}
		}

		s := NewSSLServer()
		wi := NewWorkspaceIndex([]string{pathToURI(dir)})
		for _, p := range []string{sqlDSPath, sslDSPath, callerSQLPath, callerSSLPath} {
			if err := wi.IndexFile(pathToURI(p)); err != nil {
				t.Fatal(err)
			}
		}
		s.workspaceIndex = wi

		callerSQLURI := canonicalURI(pathToURI(callerSQLPath))
		openDocument(s, callerSQLURI, callerSQLSrc)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(callerSQLURI)},
				Position:     protocol.Position{Line: 2, Character: 3},
			},
			NewName: "sOrderStatus",
		})
		if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(callerSQLURI)]) != 4 {
			t.Errorf("C3 SQL-mode DS rename should succeed with 4 edits, got (%+v, %v)", edit, err)
		}

		// Also verify when the SQL-mode DS is open in the editor.
		openDocument(s, canonicalURI(pathToURI(sqlDSPath)), sqlDSSrc)
		editOpen, errOpen := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(callerSQLURI)},
				Position:     protocol.Position{Line: 2, Character: 3},
			},
			NewName: "sOrderStatus",
		})
		if errOpen != nil || editOpen == nil || len(editOpen.Changes[protocol.DocumentUri(callerSQLURI)]) != 4 {
			t.Errorf("C3 open SQL-mode DS rename should succeed with 4 edits, got (%+v, %v)", editOpen, errOpen)
		}

		// Control: SSL-mode DS still refuses conservatively.
		callerSSLURI := canonicalURI(pathToURI(callerSSLPath))
		openDocument(s, callerSSLURI, callerSSLSrc)
		if editSSL, errSSL := s.handleRename(nopContext, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{
				TextDocument: protocol.TextDocumentIdentifier{URI: protocol.DocumentUri(callerSSLURI)},
				Position:     protocol.Position{Line: 2, Character: 3},
			},
			NewName: "sOrderStatus",
		}); errSSL == nil || editSSL != nil {
			t.Errorf("C3 SSL-mode DS control should refuse rename, got (%+v, %v)", editSSL, errSSL)
		}
	}
}
