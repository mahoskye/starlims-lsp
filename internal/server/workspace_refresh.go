package server

import (
	"fmt"
	"reflect"
	"runtime/debug"
	"strings"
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
	includedProcs    map[string]string
	// What the document reaches and what the workspace says of its calls
	// (diag.unknown_method, diag.unknown_procedure).
	reached *providers.ReachedProcedures
	calls   providers.WorkspaceCalls
}

// workspaceInputsFor resolves the document's workspace inputs now.
func (s *SSLServer) workspaceInputsFor(uri string, tokens []lexer.Token) workspaceInputs {
	s.syncLiveProcedures()
	var in workspaceInputs
	resolver := liveResolver{s}
	in.includeDeclared, in.includesResolved = resolver.includeClosure(tokens, uri)
	// An SSL data source brings scripts in as a script does (the SSL
	// runner: "Duplicate procedure" through RunDS).
	in.includedProcs = resolver.includedProcedures(tokens, uri)
	if !isDataSourceURI(uri) {
		in.classTargets = resolver.classFileDispatchTargets(tokens)
	}
	in.reached = s.reachedProcedures(uri, tokens)
	in.calls = s.workspaceCalls(uri, tokens)
	return in
}

// sharedFactsOf is what other documents' problems read from an open
// document: its procedures (what a call or a class reaches), its variables
// (what an :INCLUDE declares), its :INCLUDE targets, whether it is a
// class, and the class it inherits. Positions are left out.
func (s *SSLServer) sharedFactsOf(uri string) string {
	cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
	var b strings.Builder
	for _, p := range cache.Procedures {
		fmt.Fprintf(&b, "p %s %t\n", p.Name, p.IsPrivate)
	}
	for _, v := range cache.Variables {
		fmt.Fprintf(&b, "v %s\n", v.Name)
	}
	fmt.Fprintf(&b, "i %q\nc %t %s\n", providers.ExtractIncludeTargets(cache.Tokens),
		providers.IsClassFile(cache.Tokens), inheritTarget(providers.ExtractClassSites(cache.Tokens)))
	return b.String()
}

// refreshDelay is how long the server waits after a workspace change before
// it checks the open documents, so that a burst of changes (a checkout)
// costs one check.
var refreshDelay = 200 * time.Millisecond

// scheduleRefresh arranges one refreshOpenDocuments after refreshDelay,
// however often it is called in between. It is safe from any goroutine.
func (s *SSLServer) scheduleRefresh() {
	s.inputsEpoch.Add(1)
	if s.refreshPending.Swap(true) {
		return
	}
	time.AfterFunc(refreshDelay, func() {
		s.refreshPending.Store(false)
		s.refreshOpenDocuments()
	})
}

// refreshOpenDocuments publishes diagnostics again for each open document
// whose workspace inputs are no longer those it was last checked with. It
// holds s.mu for one document at a time: with hundreds open, the whole
// refresh held every request for a second a keystroke.
func (s *SSLServer) refreshOpenDocuments() {
	epoch := s.inputsEpoch.Load()
	s.mu.Lock()
	uris := s.documents.URIs()
	s.mu.Unlock()
	for _, uri := range uris {
		s.refreshOne(uri, epoch)
	}
	s.refreshHints()
}

// refreshOne is refreshOpenDocuments for the document at uri (which
// validateDocument skips if it closed meanwhile).
func (s *SSLServer) refreshOne(uri string, epoch int64) {
	s.mu.Lock()
	defer s.mu.Unlock()
	defer func() {
		if rec := recover(); rec != nil {
			fmt.Fprintf(serverLog, "ssl-lsp: panic refreshing diagnostics: %v\n%s\n", rec, debug.Stack())
		}
	}()
	if s.notify == nil || s.shutdown || s.checkedEpoch[uri] == epoch {
		return // checked since the last change, with these inputs
	}
	tokens := s.documents.ParseDocument(uri, s.documentVersion[uri]).Tokens
	if !reflect.DeepEqual(s.workspaceInputsFor(uri, tokens), s.checkedInputs[uri]) {
		s.validateDocument(&glsp.Context{Notify: s.notify}, uri)
	}
}
