package server

import (
	"slices"
	"strings"
	"testing"

	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.code_actions/A1]
func TestInitialize_AdvertisesCodeActionKinds(t *testing.T) {
	s := NewSSLServer()
	res, err := s.handleInitialize(&glsp.Context{}, &protocol.InitializeParams{})
	if err != nil {
		t.Fatalf("handleInitialize failed: %v", err)
	}
	initRes, ok := res.(ExtendedInitializeResult)
	if !ok {
		t.Fatalf("expected ExtendedInitializeResult, got %T", res)
	}
	opts, ok := initRes.Capabilities.CodeActionProvider.(*protocol.CodeActionOptions)
	if !ok || opts == nil {
		t.Fatalf("expected *protocol.CodeActionOptions, got %#v", initRes.Capabilities.CodeActionProvider)
	}
	if !slices.Contains(opts.CodeActionKinds, protocol.CodeActionKind(providers.CodeActionKindQuickFix)) {
		t.Errorf("codeActionKinds missing %q: %v", providers.CodeActionKindQuickFix, opts.CodeActionKinds)
	}
	if !slices.Contains(opts.CodeActionKinds, protocol.CodeActionKind(providers.CodeActionKindSourceFixAll)) {
		t.Errorf("codeActionKinds missing %q: %v", providers.CodeActionKindSourceFixAll, opts.CodeActionKinds)
	}
}

// [spec feature.code_actions/A6]
// [spec feature.code_actions/A7]
func TestHandleCodeAction_QuickFixAndSourceFixAllEndToEnd(t *testing.T) {
	src := strings.Join([]string{
		":DECLARE bA, sX, bEq;",
		"bA := .T.;",
		"sX := \"ok\";",
		":if bA;",
		"    bEq := sX = \"o\";",
		"    bA := sX <> \"z\";",
		":ENDIF;",
		"",
	}, "\n")
	s := newTestServerWithDocument(src)
	s.settings.Diagnostics.IncludeInfoDiagnostics = true

	// 1. source.fixAll returns a single WorkspaceEdit fixing `:if` and `<>` while
	// leaving explicit-intent `=` untouched.
	raw, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: testURI},
		Range:        protocol.Range{},
		Context: protocol.CodeActionContext{
			Only: []protocol.CodeActionKind{protocol.CodeActionKind(providers.CodeActionKindSourceFixAll)},
		},
	})
	if err != nil {
		t.Fatalf("handleCodeAction failed: %v", err)
	}
	actions, ok := raw.([]protocol.CodeAction)
	if !ok || len(actions) != 1 {
		t.Fatalf("expected 1 source.fixAll action, got %#v", raw)
	}
	if actions[0].Edit == nil || len(actions[0].Edit.Changes[testURI]) != 2 {
		t.Fatalf("expected 2 edits in WorkspaceEdit for %s, got %#v", testURI, actions[0].Edit)
	}

	// Apply edits in reverse order through the server's UTF-16 applyChange.
	updated := applyProtocolEdits(src, actions[0].Edit.Changes[testURI])
	if !strings.Contains(updated, ":IF bA;") || !strings.Contains(updated, `sX != "z";`) {
		t.Fatalf("expected :IF and != in updated doc, got:\n%s", updated)
	}
	if !strings.Contains(updated, `bEq := sX = "o";`) {
		t.Fatalf("source.fixAll must leave explicit-intent = untouched, got:\n%s", updated)
	}

	// 2. Unopened URI returns nil safely.
	unopened, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: "file:///missing.ssl"},
	})
	if err != nil || unopened != nil {
		t.Fatalf("expected nil, nil for unopened URI, got %#v, %v", unopened, err)
	}
}

// [spec feature.code_actions/A8]
func TestHandleCodeAction_UTF16AstralEditAndPlainSQLDataSource(t *testing.T) {
	// 1. Astral emoji before `<>` on line 1 shifts UTF-16 column by +1 vs rune column.
	line := `sX := "` + emoji + `"; bDiff := sX <> "z";`
	src := ":DECLARE sX, bDiff;\n" + line + "\n"
	s := newTestServerWithDocument(src)
	s.settings.Diagnostics.IncludeInfoDiagnostics = true

	wantCol := utf16At(t, line, "<>", 1)
	raw, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: testURI},
		Range: protocol.Range{
			Start: protocol.Position{Line: 1, Character: wantCol},
			End:   protocol.Position{Line: 1, Character: wantCol + 2},
		},
		Context: protocol.CodeActionContext{
			Only: []protocol.CodeActionKind{protocol.CodeActionKind(providers.CodeActionKindQuickFix)},
		},
	})
	if err != nil {
		t.Fatalf("handleCodeAction failed: %v", err)
	}
	actions := raw.([]protocol.CodeAction)
	var pref *protocol.CodeAction
	for i := range actions {
		if actions[i].IsPreferred != nil && *actions[i].IsPreferred {
			pref = &actions[i]
			break
		}
	}
	if pref == nil || pref.Edit == nil {
		t.Fatalf("expected preferred quickfix with edit, got %#v", actions)
	}
	edits := pref.Edit.Changes[testURI]
	if len(edits) != 1 {
		t.Fatalf("expected 1 edit, got %+v", edits)
	}
	if edits[0].Range.Start.Character != wantCol || edits[0].Range.End.Character != wantCol+2 {
		t.Fatalf("UTF-16 edit range = %d-%d, want %d-%d",
			edits[0].Range.Start.Character, edits[0].Range.End.Character, wantCol, wantCol+2)
	}
	updated := applyProtocolEdits(src, edits)
	if !strings.Contains(updated, `sX != "z";`) {
		t.Fatalf("UTF-16 edit misaligned:\n%s", updated)
	}

	// 2. Plain SQL data source (.ds) produces no SSL actions.
	const dsURI = "file:///project/query.ds"
	s.documents.SetDocument(dsURI, "SELECT t.ID FROM ORDERS t WHERE t.STATUS <> 'X'\n", 1)
	s.documentVersion[dsURI] = 1
	dsRaw, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: dsURI},
		Range:        protocol.Range{Start: protocol.Position{Line: 0, Character: 0}, End: protocol.Position{Line: 0, Character: 45}},
	})
	if err != nil {
		t.Fatalf("handleCodeAction on .ds failed: %v", err)
	}
	if dsActions, ok := dsRaw.([]protocol.CodeAction); ok && len(dsActions) != 0 {
		t.Fatalf("expected no actions for plain SQL .ds, got %#v", dsActions)
	}

	// 3. Hybrid data source (.ds with SSL header + SQL body): SQL-body diagnostic
	// must NOT receive an SSL suppression action.
	const hybridURI = "file:///project/hybrid.ds"
	hybridSrc := ":PARAMETERS sId := \"1\";\nSELECT * FROM ORDERS WHERE ID = ?\n"
	s.documents.SetDocument(hybridURI, hybridSrc, 1)
	s.documentVersion[hybridURI] = 1
	hybridRaw, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: hybridURI},
		Range:        protocol.Range{Start: protocol.Position{Line: 1, Character: 0}, End: protocol.Position{Line: 1, Character: 33}},
	})
	if err != nil {
		t.Fatalf("handleCodeAction on hybrid .ds failed: %v", err)
	}
	if hybridActions, ok := hybridRaw.([]protocol.CodeAction); ok && len(hybridActions) != 0 {
		t.Fatalf("expected no SSL actions on SQL body of hybrid .ds, got %#v", hybridActions)
	}

	// 4. Hybrid .ds with a leading SQL `/* ... */` banner: header quickfix MUST work
	// even though cache.Tokens were lexed from raw unmasked text, and NO SSL
	// suppression comment may be emitted for SQL-mode .ds headers.
	const bannerURI = "file:///project/banner.ds"
	bannerSrc := "/* Header comment */\n:parameters sID;\nSELECT * FROM Samples WHERE ID = @sID\n"
	s.documents.SetDocument(bannerURI, bannerSrc, 1)
	s.documentVersion[bannerURI] = 1
	bannerRaw, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: bannerURI},
		Range:        protocol.Range{Start: protocol.Position{Line: 1, Character: 0}, End: protocol.Position{Line: 1, Character: 11}},
		Context: protocol.CodeActionContext{
			Only: []protocol.CodeActionKind{protocol.CodeActionKind(providers.CodeActionKindQuickFix)},
		},
	})
	if err != nil {
		t.Fatalf("handleCodeAction on banner hybrid .ds failed: %v", err)
	}
	bannerActions := bannerRaw.([]protocol.CodeAction)
	var bannerPref *protocol.CodeAction
	for i := range bannerActions {
		if strings.Contains(bannerActions[i].Title, "Suppress") {
			t.Fatalf("must NOT emit @ssl-disable-next-line suppression in hybrid .ds header: %#v", bannerActions[i])
		}
		if bannerActions[i].IsPreferred != nil && *bannerActions[i].IsPreferred {
			bannerPref = &bannerActions[i]
		}
	}
	if bannerPref == nil || bannerPref.Edit == nil {
		t.Fatalf("expected preferred :PARAMETERS quickfix in banner hybrid .ds, got %#v", bannerActions)
	}
	bannerFixed := applyProtocolEdits(bannerSrc, bannerPref.Edit.Changes[bannerURI])
	if !strings.Contains(bannerFixed, ":PARAMETERS sID;") {
		t.Fatalf("expected :PARAMETERS sID;, got:\n%s", bannerFixed)
	}

	// 5. Header-only .ds without trailing newline (single-line and banner+directive).
	for _, tc := range []struct {
		uri  string
		src  string
		line uint32
	}{
		{"file:///project/one_line_no_nl.ds", ":parameters sID;", 0},
		{"file:///project/banner_no_nl.ds", "/* Banner */\n:parameters sID;", 1},
	} {
		s.documents.SetDocument(tc.uri, tc.src, 1)
		s.documentVersion[tc.uri] = 1
		rawNoNL, err := s.handleCodeAction(&glsp.Context{}, &protocol.CodeActionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: tc.uri},
			Range:        protocol.Range{Start: protocol.Position{Line: tc.line, Character: 0}, End: protocol.Position{Line: tc.line, Character: 11}},
		})
		if err != nil {
			t.Fatalf("handleCodeAction(%s) failed: %v", tc.uri, err)
		}
		actsNoNL := rawNoNL.([]protocol.CodeAction)
		hasPref := false
		for _, a := range actsNoNL {
			if a.IsPreferred != nil && *a.IsPreferred {
				hasPref = true
			}
		}
		if !hasPref {
			t.Fatalf("expected preferred :PARAMETERS quickfix for %s without trailing newline, got %#v", tc.uri, actsNoNL)
		}
	}
}

func applyProtocolEdits(content string, edits []protocol.TextEdit) string {
	// Sort descending by UTF-16 position so earlier edits keep valid offsets.
	ordered := slices.Clone(edits)
	slices.SortFunc(ordered, func(a, b protocol.TextEdit) int {
		if a.Range.Start.Line != b.Range.Start.Line {
			if a.Range.Start.Line > b.Range.Start.Line {
				return -1
			}
			return 1
		}
		if a.Range.Start.Character > b.Range.Start.Character {
			return -1
		}
		if a.Range.Start.Character < b.Range.Start.Character {
			return 1
		}
		return 0
	})
	out := content
	for _, ed := range ordered {
		r := ed.Range
		out = applyChange(out, protocol.TextDocumentContentChangeEvent{
			Range: &r,
			Text:  ed.NewText,
		})
	}
	return out
}
