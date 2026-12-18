package server

import (
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.rename/A41] `RunDS` gives a data source its values by
// position, in the order of its `:PARAMETERS`: a caller never writes a
// parameter's name. So a rename of the parameter edits the data source
// alone, and a string in the caller's array that spells the parameter is a
// value: `{{"nLab", 2}}` passes the array `{"nLab", 2}` as the first
// value. (Asked of the SSL runner, which is built from compiler source and
// is not STARLIMS itself.)
func TestHandleRename_DataSourceParameterLeavesCallersAsTheyAre(t *testing.T) {
	const caller = "aA := RunDS(\"Lab.Orders\", {2});\n" +
		"aB := RunDS(\"Lab.Orders\", {{\"nLab\", 2}});\n" +
		"aC := RunDS(\"Lab.Orders\", {\"nLab\"});\n"
	for name, source := range map[string]string{
		"SQL": ":DSN := LIMS;\n:PARAMETERS nLab := 1;\nSELECT ORDNO FROM ORDERS WHERE LAB = @nLab\n",
		"SSL": ":PARAMETERS nLab := 1;\n:RETURN SQLExecute(\"SELECT ORDNO FROM ORDERS WHERE LAB = ?nLab?\");\n",
	} {
		for _, open := range []bool{false, true} {
			s := NewSSLServer()
			wi, dir := newResolverIndex(t)
			s.workspaceIndex = wi
			dsURI := writeAndIndex(t, wi, dir, "Data Sources/Lab/Orders.ds", source)
			callerURI := writeAndIndex(t, wi, dir, "Server Scripts/Lab/Caller.srvscr", caller)
			openDocument(s, dsURI, source)
			if open {
				openDocument(s, callerURI, caller)
			}
			onParameter := placeOf(dsURI, source, strings.Index(source, "nLab")+1)

			var told messages
			edit, err := s.handleRename(told.context(), &protocol.RenameParams{TextDocumentPositionParams: onParameter, NewName: "nSite"})
			if err != nil || edit == nil {
				t.Fatalf("%s: rename: got %+v, err %v", name, edit, err)
			}
			if len(edit.Changes) != 1 || applyProtocolEdits(source, edit.Changes[dsURI]) != strings.ReplaceAll(source, "nLab", "nSite") {
				t.Errorf("%s, caller open %v: want the data source alone edited, every nLab in it; got %+v", name, open, edit.Changes)
			}
			if len(told.shown) != 0 {
				t.Errorf("%s: nothing is left to tell of, got %+v", name, told.shown)
			}

			refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: onParameter, Context: protocol.ReferenceContext{IncludeDeclaration: true}})
			for _, r := range refs {
				if r.URI != dsURI {
					t.Errorf("%s: a reference of the parameter in %s: %+v", name, r.URI, r.Range)
				}
			}

			// The string in the caller is a value, and no symbol.
			if !open {
				continue
			}
			for nth, from := 0, 0; ; nth++ {
				i := strings.Index(caller[from:], "\"nLab\"")
				if i < 0 {
					break
				}
				from += i + 2
				if got := askAt(t, s, callerURI, caller, from); got != nothing {
					t.Errorf("%s: on the %d. \"nLab\" of the caller: got %+v, want nothing", name, nth+1, got)
				}
			}
		}
	}
}
