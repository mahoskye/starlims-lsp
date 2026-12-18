package server

import (
	"os"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.definition/A26] Going to a procedure in another file lands
// on its name, as in the same file: from the open buffer for a file that
// is open, from the index and the text on disk for one that is not. The
// range counts UTF-16 units of the target file's own text, and in a file
// that has a byte-order mark on disk it counts from after the mark.
// References, highlight and rename answer at the landing place.
func TestHandleDefinition_CrossFileProcedureLandsOnItsName(t *testing.T) {
	const caller = "nA := ExecFunction(\"Orders.Helpers.Total\", {1});\n"
	for name, c := range map[string]struct {
		onDisk string // the target file
		opened string // its open buffer; "" leaves it closed
		header string // the header in the text the client has, name included
	}{
		"closed":                     {onDisk: ":PROCEDURE First;\n:ENDPROC;\n:PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"closed, indented":           {onDisk: "\t:PROCEDURE   Total;\n\t:RETURN 1;\n\t:ENDPROC;\n", header: ":PROCEDURE   Total"},
		"closed, longer letters":     {onDisk: "/* Größe;\n/* 😀😀; :PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"closed, CR LF":              {onDisk: ":PROCEDURE First;\r\n:ENDPROC;\r\n:PROCEDURE Total;\r\n:RETURN 1;\r\n:ENDPROC;\r\n", header: ":PROCEDURE Total"},
		"closed, a byte-order mark":  {onDisk: "\uFEFF:PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"closed, name on next line":  {onDisk: ":PROCEDURE\n  Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE\n  Total"},
		"closed, another case":       {onDisk: ":procedure TOTAL;\n:RETURN 1;\n:ENDPROC;\n", header: ":procedure TOTAL"},
		"closed, a class file":       {onDisk: ":CLASS Helpers;\n:PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"open":                       {onDisk: ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", opened: ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"open, moved and not saved":  {onDisk: ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", opened: "/* 😀 moved;\n\n   :PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"open, added and not saved":  {onDisk: ":PROCEDURE First;\n:ENDPROC;\n", opened: ":PROCEDURE First;\n:ENDPROC;\n/* 😀; :PROCEDURE Total;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"open, with a kept mark":     {onDisk: "\uFEFF:PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", opened: "\uFEFF:PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"open, the mark not kept":    {onDisk: "\uFEFF:PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", opened: ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
		"open, name on next line":    {onDisk: ":PROCEDURE Total;\n:ENDPROC;\n", opened: ":PROCEDURE\n\tTotal;\n:ENDPROC;\n", header: ":PROCEDURE\n\tTotal"},
		"closed, flat, no canonical": {onDisk: "/* 😀; :PROCEDURE Total;\n:ENDPROC;\n", header: ":PROCEDURE Total"},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		rel := "Server Scripts/Orders/Helpers.srvscr"
		if strings.Contains(name, "flat") {
			rel = "Orders/Helpers.ssl"
		}
		targetURI := writeAndIndex(t, wi, dir, rel, c.onDisk)
		callerURI := writeAndIndex(t, wi, dir, "Server Scripts/Orders/Caller.srvscr", caller)
		openDocument(s, callerURI, caller)

		// The text as the client has it: its buffer, or the file as an
		// editor reads it, without the mark.
		client := strings.TrimPrefix(c.onDisk, "\uFEFF")
		if c.opened != "" {
			openDocument(s, targetURI, c.opened)
			client = c.opened
		}
		nameAt := strings.Index(client, c.header) + len(c.header) - len("Total")
		want := protocol.Range{Start: positionAt(client, nameAt), End: positionAt(client, nameAt+len("Total"))}

		def, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{
			TextDocumentPositionParams: placeOf(callerURI, caller, strings.Index(caller, "Total")+1)})
		loc, ok := def.(protocol.Location)
		if err != nil || !ok {
			t.Errorf("%s: want one location, got %+v, err %v", name, def, err)
			continue
		}
		if loc.URI != targetURI || loc.Range != want {
			t.Errorf("%s: definition lands at %+v, want the name at %+v", name, loc.Range, want)
			continue
		}

		// A workspace symbol goes to the same place.
		// [spec feature.workspace_symbols/A12]
		symbols, _ := s.handleWorkspaceSymbol(nopContext, &protocol.WorkspaceSymbolParams{Query: "total"})
		if len(symbols) != 1 || symbols[0].Location.URI != targetURI || symbols[0].Location.Range != want {
			t.Errorf("%s: the workspace symbol is at %+v, want the name at %+v", name, symbols, want)
		}

		// At the landing place the features that follow a symbol answer.
		// An editor opens the file to show it.
		if c.opened == "" {
			onDisk, _ := os.ReadFile(uriToPath(targetURI))
			if err := s.handleDidOpen(nopContext, &protocol.DidOpenTextDocumentParams{TextDocument: protocol.TextDocumentItem{URI: targetURI, Version: 1, Text: strings.TrimPrefix(string(onDisk), "\uFEFF")}}); err != nil {
				t.Fatal(err)
			}
		}
		landing := protocol.TextDocumentPositionParams{TextDocument: protocol.TextDocumentIdentifier{URI: targetURI}, Position: loc.Range.Start}
		refs, _ := s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: landing, Context: protocol.ReferenceContext{IncludeDeclaration: true}})
		if len(refs) != 2 {
			t.Errorf("%s: references at the landing place: want the header and the caller, got %+v", name, refs)
		}
		if marks, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{TextDocumentPositionParams: landing}); len(marks) != 1 || marks[0].Range != want {
			t.Errorf("%s: highlight at the landing place: want the name, got %+v", name, marks)
		}
		prepared, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: landing})
		if got, ok := prepared.(protocol.RangeWithPlaceholder); !ok || got.Range != want || !strings.EqualFold(got.Placeholder, "Total") {
			t.Errorf("%s: prepare rename at the landing place: want the name, got %+v", name, prepared)
		}
	}
}

// [spec feature.definition/A26] Where a target is a script and not a
// procedure there is no name to land on: the entry stays at the start of
// its line.
func TestHandleDefinition_CrossFileEntryStaysAtTheLineStart(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	scriptURI := writeAndIndex(t, wi, dir, "Server Scripts/Orders/Helpers.srvscr", "/* 😀;\n  :PARAMETERS nA;\n:RETURN nA;\n")
	dsURI := writeAndIndex(t, wi, dir, "Data Sources/Lab/Orders.ds", ":DSN := LIMS;\n  :PARAMETERS nLab := 1;\nSELECT A FROM T WHERE L = @nLab\n")
	const caller = "nA := ExecFunction(\"Orders.Helpers\", {1});\naB := RunDS(\"Lab.Orders\", {{\"nLab\", 2}});\n:INCLUDE Orders.Helpers;\n"
	const callerURI = "file:///ws/Caller.ssl"
	openDocument(s, callerURI, caller)
	for on, want := range map[string]protocol.Location{
		"Helpers\", {1}":   {URI: scriptURI, Range: protocol.Range{Start: protocol.Position{Line: 1}, End: protocol.Position{Line: 1}}},
		"Lab.Orders":       {URI: dsURI, Range: protocol.Range{Start: protocol.Position{Line: 1}, End: protocol.Position{Line: 1}}},
		"Orders.Helpers;":  {URI: scriptURI},
		"INCLUDE Orders.H": {URI: scriptURI},
	} {
		def, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: placeOf(callerURI, caller, strings.Index(caller, on)+1)})
		if loc, ok := def.(protocol.Location); !ok || loc != want {
			t.Errorf("definition on %q: got %+v, want %+v", on, def, want)
		}
	}
}
