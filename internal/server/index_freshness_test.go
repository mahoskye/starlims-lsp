package server

import (
	"os"
	"path/filepath"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// callersEdited renames the procedure on line 2 of the definition file and
// reports how many edits reach the caller file.
func callersEdited(t *testing.T, s *SSLServer, defURI, callerURI, newName string) int {
	t.Helper()
	edit, err := s.handleRename(nopContext, renameParamsAt(defURI, 1, 12, newName))
	if err != nil {
		t.Fatal(err)
	}
	if edit == nil {
		return 0
	}
	return len(edit.Changes[callerURI])
}

func changeClientDoc(t *testing.T, s *SSLServer, uri string, version int32, text string) {
	t.Helper()
	if err := s.handleDidChange(nopContext, &protocol.DidChangeTextDocumentParams{
		TextDocument: protocol.VersionedTextDocumentIdentifier{
			TextDocumentIdentifier: protocol.TextDocumentIdentifier{URI: uri}, Version: version,
		},
		ContentChanges: []any{protocol.TextDocumentContentChangeEventWhole{Text: text}},
	}); err != nil {
		t.Fatal(err)
	}
}

// [spec feature.rename/A31]
// [spec feature.cross_file_resolution/A25]
func TestRename_AgainBeforeAndAfterSave(t *testing.T) {
	s, defURI, callerURI := escapedWorkspace(t)
	openClientDoc(t, s, defURI, renameDefScript)
	openClientDoc(t, s, callerURI, renameCallerScript)

	rename := func(text, to string) string { return strings.ReplaceAll(text, "CalcTotal", to) }
	if n := callersEdited(t, s, defURI, callerURI, "SumTotal"); n != 1 {
		t.Fatalf("first rename: %d caller edits, want 1", n)
	}
	changeClientDoc(t, s, defURI, 2, rename(renameDefScript, "SumTotal"))
	changeClientDoc(t, s, callerURI, 2, rename(renameCallerScript, "SumTotal"))
	if n := callersEdited(t, s, defURI, callerURI, "AddTotal"); n != 1 {
		t.Errorf("second rename, unsaved: %d caller edits, want 1", n)
	}

	// A name the buffer had for a moment does not linger.
	changeClientDoc(t, s, defURI, 3, rename(renameDefScript, "AddTotal"))
	s.syncLiveProcedures()
	if res := s.workspaceIndex.ResolveDispatchTarget("LIMS_UTILS.HELPERS.SumTotal"); len(res) != 0 {
		t.Errorf("the dropped name still resolves: %+v", res)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("LIMS_UTILS.HELPERS.AddTotal"); len(res) != 1 {
		t.Errorf("the buffer's name must resolve once, got %+v", res)
	}
}

// [spec feature.workspace_symbols/A9]
func TestDidSave_ReindexesOpenDocument(t *testing.T) {
	s, defURI, _ := escapedWorkspace(t)
	text := strings.ReplaceAll(renameDefScript, "CalcTotal", "SumTotal")
	openClientDoc(t, s, defURI, text)
	if err := os.WriteFile(uriToPath(defURI), []byte(text), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := s.handleDidSave(nopContext, &protocol.DidSaveTextDocumentParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: defURI},
	}); err != nil {
		t.Fatal(err)
	}
	s.workspaceIndex.pending.Wait()
	if n := calcTotalEntries(s); n != 0 {
		t.Errorf("the index still has the old name %d time(s)", n)
	}
	if res := s.workspaceIndex.ResolveDispatchTarget("LIMS_UTILS.HELPERS.SumTotal"); len(res) != 1 {
		t.Errorf("the saved name must resolve, got %+v", res)
	}
}

// [spec feature.workspace_symbols/A9]
// [spec feature.rename/A31]
func TestSaveAndClose_CopiesStayOutOfTheIndex(t *testing.T) {
	s, defURI, callerURI := escapedWorkspace(t)
	root := filepath.Dir(filepath.Dir(filepath.Dir(uriToPath(defURI))))
	for _, dir := range []string{filepath.Join(root, ".history"), filepath.Join(filepath.Dir(root), "Other Checkout")} {
		path := filepath.Join(dir, "Server Scripts", "LIMS_UTILS", "HELPERS.srvscr")
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(renameDefScript), 0o644); err != nil {
			t.Fatal(err)
		}
		uri := clientURI(t, path)
		openClientDoc(t, s, uri, renameDefScript)
		id := protocol.TextDocumentIdentifier{URI: uri}
		if err := s.handleDidSave(nopContext, &protocol.DidSaveTextDocumentParams{TextDocument: id}); err != nil {
			t.Fatal(err)
		}
		if err := s.handleDidClose(nopContext, &protocol.DidCloseTextDocumentParams{TextDocument: id}); err != nil {
			t.Fatal(err)
		}
	}
	s.workspaceIndex.pending.Wait()
	if n := s.workspaceIndex.FileCount(); n != 2 {
		t.Errorf("expected the 2 workspace files in the index, got %d", n)
	}
	openClientDoc(t, s, defURI, renameDefScript)
	if n := callersEdited(t, s, defURI, callerURI, "SumTotal"); n != 1 {
		t.Errorf("%d caller edits, want 1", n)
	}
}

// [spec feature.rename/A30]
func TestRename_NameInUseAnswersAnError(t *testing.T) {
	s, defURI, _ := escapedWorkspace(t)
	openClientDoc(t, s, defURI, renameDefScript)
	edit, err := s.handleRename(nopContext, renameParamsAt(defURI, 1, 12, "Wrapper"))
	if edit != nil || err == nil || !strings.Contains(err.Error(), "Wrapper") {
		t.Errorf("expected an error naming the conflict, got edit %+v, err %v", edit, err)
	}
}

// [spec feature.rename/A34] A rename the server will not do says why: a
// null answer looks to the developer like a rename that did nothing.
func TestRename_ClassFieldAnswersAnError(t *testing.T) {
	const uri = "file:///project/Counter.ssl"
	const class = ":CLASS Counter;\n:DECLARE nCount;\n\n:PROCEDURE Next;\nMe:nCount := Me:nCount + 1;\n:RETURN Me:nCount;\n:ENDPROC;\n"
	s := NewSSLServer()
	openClientDoc(t, s, uri, class)

	edit, err := s.handleRename(nopContext, renameParamsAt(uri, 1, 10, "nTotal"))
	if edit != nil || err == nil || !strings.Contains(err.Error(), "nCount") || !strings.Contains(err.Error(), "field") {
		t.Errorf("expected an error naming the field, got edit %+v, err %v", edit, err)
	}
	prepared, err := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: uri},
			Position:     protocol.Position{Line: 1, Character: 10},
		},
	})
	if prepared != nil || err != nil {
		t.Errorf("prepare on a field must answer null, got %+v, %v", prepared, err)
	}
}
