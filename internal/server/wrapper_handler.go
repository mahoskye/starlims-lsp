// Package server provides LSP server implementation.
// This file implements a wrapper handler to support LSP 3.17 methods.
package server

import (
	"bytes"
	"encoding/json"
	"errors"
	"fmt"
	"os"
	"runtime/debug"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// WrapperHandler wraps the standard protocol.Handler to add LSP 3.17 support.
// It intercepts methods not supported by glsp and handles them directly.
type WrapperHandler struct {
	inner  *protocol.Handler
	server *SSLServer
}

// NewWrapperHandler creates a new wrapper handler.
func NewWrapperHandler(inner *protocol.Handler, server *SSLServer) *WrapperHandler {
	return &WrapperHandler{
		inner:  inner,
		server: server,
	}
}

// Handle implements the glsp.Handler interface.
// It intercepts LSP 3.17 methods and delegates others to the wrapped handler.
//
// Every request and notification passes through here, so this is the one
// place a panic in any handler or provider is contained: glsp does not
// recover, and an unrecovered panic would end the server process, taking
// every open document's features down with it (issue #258). The panic is
// logged with its stack to stderr (the editor's LSP output channel) and
// the request fails with an error response instead.
func (w *WrapperHandler) Handle(context *glsp.Context) (r any, validMethod bool, validParams bool, err error) {
	defer func() {
		if rec := recover(); rec != nil {
			fmt.Fprintf(os.Stderr, "ssl-lsp: panic handling %s: %v\n%s\n", context.Method, rec, debug.Stack())
			r, validMethod, validParams = nil, true, true
			err = fmt.Errorf("ssl-lsp internal error handling %s: %v", context.Method, rec)
		}
	}()

	// Handlers share the server's state with scheduleRefresh. Released
	// on a panic too.
	w.server.mu.Lock()
	defer w.server.mu.Unlock()

	// What leaves the server names an open document as the client spells
	// it (client_spelling.go): the answer here, and what a handler sends on
	// the way through the context it is given.
	spelled := *context
	spelled.Notify = w.server.notifyInClientSpelling(context.Notify)
	r, validMethod, validParams, err = w.handle(&spelled)
	if err == nil {
		r = w.server.inClientSpelling(r)
	}
	return r, validMethod, validParams, err
}

// handle answers one message: the methods of LSP 3.17 and the server's own
// here, every other through the wrapped handler.
func (w *WrapperHandler) handle(context *glsp.Context) (r any, validMethod bool, validParams bool, err error) {
	switch context.Method {
	case protocol.MethodInitialize:
		// The capabilities of LSP 3.17 are not in the params glsp decodes.
		// A client that sends none of them, or params glsp will refuse,
		// leaves this as it was.
		var client clientCapabilities317
		if json.Unmarshal(context.Params, &client) == nil {
			w.server.inlayHintRefresh = client.Capabilities.Workspace.InlayHint.RefreshSupport
		}
	case protocol.MethodExit:
		// glsp drops `exit` outside the initialized state, which is where
		// a correct client sends it: after `shutdown`.
		return nil, true, true, w.server.handleExit(context)
	case MethodTextDocumentInlayHint, MethodLexicalTokens, MethodSyntaxTree, MethodCallGraph, MethodWorkspaceDiagnostics:
		// glsp answers this for the methods it knows.
		if !w.inner.IsInitialized() {
			return nil, true, true, errors.New("server not initialized")
		}
	}

	// Intercept inlayHint requests (LSP 3.17)
	if context.Method == MethodTextDocumentInlayHint {
		var params InlayHintParams
		if err = json.Unmarshal(context.Params, &params); err != nil {
			return nil, true, false, err
		}
		result, err := w.server.handleInlayHint(context, &params)
		return result, true, true, err
	}

	// The custom requests of feature.syntax_tree, feature.call_graph and
	// feature.lexical_tokens.
	switch context.Method {
	case MethodLexicalTokens:
		var params LexicalTokensParams
		raw := bytes.TrimSpace(context.Params)
		if len(raw) == 0 || raw[0] != '{' {
			return nil, true, false, errors.New("ssl/lexicalTokens params must be a JSON object")
		}
		if err = json.Unmarshal(raw, &params); err != nil {
			return nil, true, false, err
		}
		if canonicalURI(params.TextDocument.URI) == "" {
			return nil, true, false, errors.New("ssl/lexicalTokens params missing required textDocument.uri")
		}
		result, err := w.server.handleLexicalTokens(&params)
		return result, true, true, err
	case MethodSyntaxTree:
		var params SyntaxTreeParams
		raw := bytes.TrimSpace(context.Params)
		if len(raw) == 0 || raw[0] != '{' {
			return nil, true, false, errors.New("ssl/syntaxTree params must be a JSON object")
		}
		if err = json.Unmarshal(raw, &params); err != nil {
			return nil, true, false, err
		}
		if canonicalURI(params.TextDocument.URI) == "" {
			return nil, true, false, errors.New("ssl/syntaxTree params missing required textDocument.uri")
		}
		result, err := w.server.handleSyntaxTree(&params)
		return result, true, true, err
	case MethodCallGraph:
		var params CallGraphParams
		raw := bytes.TrimSpace(context.Params)
		if len(raw) > 0 {
			if raw[0] != '{' {
				return nil, true, false, errors.New("ssl/callGraph params must be a JSON object")
			}
			if err = json.Unmarshal(raw, &params); err != nil {
				return nil, true, false, err
			}
		}
		result, err := w.server.handleCallGraph(&params)
		return result, true, true, err
	case MethodWorkspaceDiagnostics:
		var params WorkspaceDiagnosticsParams
		raw := bytes.TrimSpace(context.Params)
		if len(raw) > 0 {
			if raw[0] != '{' {
				return nil, true, false, errors.New("ssl/workspaceDiagnostics params must be a JSON object")
			}
			if err = json.Unmarshal(raw, &params); err != nil {
				return nil, true, false, err
			}
		}
		return w.server.handleWorkspaceDiagnostics(&params), true, true, nil
	}

	// Delegate to standard handler for all other methods
	return w.inner.Handle(context)
}
