package server

import (
	"fmt"
	"reflect"
	"runtime/debug"
	"time"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
)

// Some diagnostics of a document depend on other files: what its :INCLUDE
// targets declare, and which of its dispatch targets are class files. They
// go out of date without an edit to the document, so the server checks the
// open documents again when the workspace changes (feature.diagnostics_pipeline
// A35).

// workspaceInputs is what a document's diagnostics take from other files.
type workspaceInputs struct {
	includeDeclared  []string
	includesResolved bool
	classTargets     []string
	// What the document reaches and what the workspace says of its calls
	// (diag.unknown_method, diag.unknown_procedure).
	reached *providers.ReachedProcedures
	calls   providers.WorkspaceCalls
}

// workspaceInputsFor resolves the document's workspace inputs now.
func (s *SSLServer) workspaceInputsFor(uri string, tokens []lexer.Token) workspaceInputs {
	var in workspaceInputs
	resolver := liveResolver{s}
	in.includeDeclared, in.includesResolved = resolver.includeClosure(tokens, uri)
	if !isDataSourceURI(uri) {
		in.classTargets = resolver.classFileDispatchTargets(tokens)
	}
	in.reached = s.reachedProcedures(uri, tokens)
	in.calls = s.workspaceCalls(uri, tokens)
	return in
}

// refreshDelay is how long the server waits after a workspace change before
// it checks the open documents, so that a burst of changes (a checkout)
// costs one check.
var refreshDelay = 200 * time.Millisecond

// scheduleRefresh arranges one refreshOpenDocuments after refreshDelay,
// however often it is called in between. It is safe from any goroutine.
func (s *SSLServer) scheduleRefresh() {
	if s.refreshPending.Swap(true) {
		return
	}
	time.AfterFunc(refreshDelay, func() {
		s.refreshPending.Store(false)
		s.mu.Lock()
		defer s.mu.Unlock()
		defer func() {
			if rec := recover(); rec != nil {
				fmt.Fprintf(serverLog, "ssl-lsp: panic refreshing diagnostics: %v\n%s\n", rec, debug.Stack())
			}
		}()
		s.refreshOpenDocuments()
	})
}

// refreshOpenDocuments publishes diagnostics again for each open document
// whose workspace inputs are no longer those it was last checked with. The
// caller holds s.mu.
func (s *SSLServer) refreshOpenDocuments() {
	if s.notify == nil || s.shutdown {
		return
	}
	for _, uri := range s.documents.URIs() {
		tokens := s.documents.ParseDocument(uri, s.documentVersion[uri]).Tokens
		if !reflect.DeepEqual(s.workspaceInputsFor(uri, tokens), s.checkedInputs[uri]) {
			s.validateDocument(&glsp.Context{Notify: s.notify}, uri)
		}
	}
}
