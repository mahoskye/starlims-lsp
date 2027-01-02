package server

import (
	"encoding/json"
	"strings"
	"testing"

	"github.com/tliron/glsp"
)

// requestOfCapability names, for each capability the server advertises on
// initialize, the requests a client then sends. A client that is told the
// server formats sends textDocument/formatting; when the handler is not
// registered the client gets "method not found" and the feature is gone
// from the editor, though every handler function still passes its own
// tests.
var requestOfCapability = map[string][]string{
	"completionProvider":              {"textDocument/completion"},
	"hoverProvider":                   {"textDocument/hover"},
	"signatureHelpProvider":           {"textDocument/signatureHelp"},
	"definitionProvider":              {"textDocument/definition"},
	"referencesProvider":              {"textDocument/references"},
	"documentHighlightProvider":       {"textDocument/documentHighlight"},
	"documentSymbolProvider":          {"textDocument/documentSymbol"},
	"codeActionProvider":              {"textDocument/codeAction"},
	"documentFormattingProvider":      {"textDocument/formatting"},
	"documentRangeFormattingProvider": {"textDocument/rangeFormatting"},
	"renameProvider":                  {"textDocument/rename", "textDocument/prepareRename"},
	"foldingRangeProvider":            {"textDocument/foldingRange"},
	"selectionRangeProvider":          {"textDocument/selectionRange"},
	"semanticTokensProvider":          {"textDocument/semanticTokens/full", "textDocument/semanticTokens/range"},
	"workspaceSymbolProvider":         {"workspace/symbol"},
	"inlayHintProvider":               {MethodTextDocumentInlayHint},
}

// The server's own requests are not capabilities of the protocol; an
// editor that knows the server sends them all the same.
var ownRequests = []string{MethodSyntaxTree, MethodLexicalTokens, MethodCallGraph, MethodWorkspaceDiagnostics}

// Every request the server says it answers reaches a handler, asked the
// way a client asks: by method name, through the dispatcher.
func TestEveryAdvertisedRequestIsAnswered(t *testing.T) {
	c := newTestClient(t)
	result, err := c.send("initialize", map[string]any{"capabilities": map[string]any{}})
	if err != nil {
		t.Fatal(err)
	}
	if _, err := c.send("initialized", map[string]any{}); err != nil {
		t.Fatal(err)
	}
	uri := "file:///advertised.ssl"
	c.open(uri, ":PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA + 1;\n:ENDPROC;\n")

	raw, err := json.Marshal(result)
	if err != nil {
		t.Fatal(err)
	}
	var initialized struct {
		Capabilities map[string]json.RawMessage `json:"capabilities"`
	}
	if err := json.Unmarshal(raw, &initialized); err != nil {
		t.Fatal(err)
	}

	methods := append([]string{}, ownRequests...)
	for name, value := range initialized.Capabilities {
		if !strings.HasSuffix(name, "Provider") || string(value) == "false" || string(value) == "null" {
			continue
		}
		requests, known := requestOfCapability[name]
		if !known {
			t.Errorf("the server advertises %s and this test does not know which request it promises; add it to requestOfCapability", name)
			continue
		}
		methods = append(methods, requests...)
	}
	if len(methods) < len(ownRequests)+10 {
		t.Fatalf("only %d requests found to ask; the capabilities were not read: %s", len(methods), raw)
	}

	// One set of parameters every one of these requests can be read from.
	at := map[string]any{"line": 0, "character": 12}
	params, err := json.Marshal(map[string]any{
		"textDocument": map[string]any{"uri": uri},
		"position":     at,
		"positions":    []any{at},
		"range":        map[string]any{"start": at, "end": at},
		"context":      map[string]any{"diagnostics": []any{}, "includeDeclaration": true},
		"options":      map[string]any{"tabSize": 4, "insertSpaces": false},
		"newName":      "Sum",
		"query":        "Total",
	})
	if err != nil {
		t.Fatal(err)
	}
	for _, method := range methods {
		_, validMethod, validParams, err := c.w.Handle(&glsp.Context{
			Method: method,
			Params: params,
			Call:   func(string, any, any) {},
			Notify: func(string, any) {},
		})
		if !validMethod {
			t.Errorf("%s is advertised and no handler answers it", method)
			continue
		}
		if !validParams || err != nil {
			t.Errorf("%s did not take an ordinary request: valid parameters %v, error %v", method, validParams, err)
		}
	}
}
