package server

import (
	"fmt"
	"os"
	"runtime/debug"
	"slices"
	"strings"
	"sync"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"
)

// DocumentCache stores parsed document information.
type DocumentCache struct {
	Version    int
	Tokens     []lexer.Token
	AST        *parser.Node
	Procedures []parser.ProcedureInfo
	Variables  []parser.VariableInfo

	// summary is what other files' requests read of this version
	// (fileProceduresOf), worked out once: a check of each dispatch site
	// read it again, and a script calling itself thousands of times
	// took seconds a keystroke.
	summaryOnce sync.Once
	summary     fileProcedures

	unboundOnce sync.Once
	unbound     map[string]providers.Unbound
	topNames    map[string]bool
	buildsText  bool
	unnamed     []int // providers.UnnamedRuns
	runsPassed  bool
	strings     providers.StringNames

	// What the document runs (runSites), worked out once a version.
	runOnce  sync.Once
	runCalls []IndexedCallSite
	runLoose []providers.LooseTarget
	runClass []providers.ClassSite
}

// DocumentManager manages documents and their caches.
type DocumentManager struct {
	documents map[string]string         // URI -> content
	cache     map[string]*DocumentCache // URI -> cache
	// marked holds the documents whose client keeps a byte-order mark as
	// the first character of the text (see SetDocument).
	marked map[string]bool
	// keepsMarks is set once the client has sent a document with its
	// byte-order mark: such a client counts the mark in every file it
	// opens (ClientKeepsMarks).
	keepsMarks bool
	// raw holds the client's own text of a document that has a line end
	// of CR alone; the stored text has LF there (see SetDocument).
	raw map[string]string
	mu  sync.RWMutex
}

// markPlace is what the server holds where the client holds a byte-order
// mark: a no-break space. Like the mark it is one character and one
// UTF-16 unit. The lexer reads it as white space, and so does everything
// that skips white space before the first statement; it is not a blank or
// a tab, so nothing that copies a line's indentation copies it.
const markPlace = "\u00a0"

// leadingMarks returns how much of the stored text of a document whose
// client keeps a byte-order mark is marks: the place held for the client's
// own, and every mark that follows it on line 0 (directly or separated only
// by horizontal whitespace, feature.diagnostics_pipeline A46). places counts
// characters, which are UTF-16 units too.
func leadingMarks(content string) (places, bytes int) {
	places, bytes = 1, len(markPlace)
	curPlaces, curBytes := places, bytes
	for curBytes < len(content) {
		r, size := utf8.DecodeRuneInString(content[curBytes:])
		switch {
		case r == '\uFEFF':
			curPlaces++
			curBytes += size
			places, bytes = curPlaces, curBytes
		case r == '\n' || r == '\r':
			return places, bytes
		case unicode.IsSpace(r):
			curPlaces++
			curBytes += size
		default:
			return places, bytes
		}
	}
	return places, bytes
}

// NewDocumentManager creates a new DocumentManager.
func NewDocumentManager() *DocumentManager {
	return &DocumentManager{
		documents: make(map[string]string),
		cache:     make(map[string]*DocumentCache),
		marked:    make(map[string]bool),
		raw:       make(map[string]string),
	}
}

// SetDocument stores or updates a document.
//
// Most editors take a byte-order mark out of the text before they send it.
// One that leaves it in counts it as the first character of the first
// line, so every position it sends and expects on that line is one place
// further right than in the text without the mark. The mark is an encoding
// marker and no part of the code: the server keeps white space in its
// place (markPlace). White space before the first statement changes
// nothing the server says, and it takes the one place the client counts,
// so every feature names the client's positions without knowing of the
// mark. HasMark tells the few
// places that write edits, which must not write over it (keepMark), and
// ClientText gives the text as the client holds it.
func (dm *DocumentManager) SetDocument(uri string, content string, version int) {
	dm.mu.Lock()
	defer dm.mu.Unlock()

	// A CR that no LF follows ends a line for the client. The server
	// counts lines by LF, so it holds LF there: the same offsets, and the
	// client's lines in every feature. The client's own text is kept for
	// its changes and for formatting (ClientText).
	if providers.HasBareCR(content) {
		dm.raw[uri] = content
	} else {
		delete(dm.raw, uri)
	}
	content = providers.LineEndsAsLF(content)

	if strings.HasPrefix(content, providers.ByteOrderMark) {
		content = markPlace + content[len(providers.ByteOrderMark):]
		dm.marked[uri] = true
		dm.keepsMarks = true
	} else {
		delete(dm.marked, uri)
	}

	// Drop the parse of the old text. The version alone does not tell: a
	// client may send new text under a version it already used.
	if cached, ok := dm.cache[uri]; ok && (cached.Version != version || dm.documents[uri] != content) {
		delete(dm.cache, uri)
	}
	dm.documents[uri] = content
}

// GetDocument returns the content of a document.
func (dm *DocumentManager) GetDocument(uri string) (string, bool) {
	dm.mu.RLock()
	defer dm.mu.RUnlock()

	content, ok := dm.documents[uri]
	return content, ok
}

// HasMark reports whether the client's text of uri starts with a
// byte-order mark, which the stored text holds markPlace for.
func (dm *DocumentManager) HasMark(uri string) bool {
	dm.mu.RLock()
	defer dm.mu.RUnlock()
	return dm.marked[uri]
}

// ClientKeepsMarks reports whether the client has sent a document that
// starts with a byte-order mark. A client either takes the mark out of
// what it reads or keeps it, for every file alike, so one such document
// tells that it will count the mark of any file it opens.
func (dm *DocumentManager) ClientKeepsMarks() bool {
	dm.mu.RLock()
	defer dm.mu.RUnlock()
	return dm.keepsMarks
}

// ClientText returns the content of a document as the client holds it:
// with its byte-order mark when the client sent one. Changes the client
// sends are applied to this text.
func (dm *DocumentManager) ClientText(uri string) (string, bool) {
	dm.mu.RLock()
	defer dm.mu.RUnlock()

	content, ok := dm.documents[uri]
	if raw, kept := dm.raw[uri]; ok && kept {
		return raw, true
	}
	if ok && dm.marked[uri] {
		content = providers.ByteOrderMark + content[len(markPlace):]
	}
	return content, ok
}

// HasBareCR reports whether the client's text of uri has a line end of CR
// alone, for which the stored text holds LF.
func (dm *DocumentManager) HasBareCR(uri string) bool {
	dm.mu.RLock()
	defer dm.mu.RUnlock()
	_, kept := dm.raw[uri]
	return kept
}

// URIs returns the URI of every open document, sorted.
func (dm *DocumentManager) URIs() []string {
	dm.mu.RLock()
	defer dm.mu.RUnlock()

	uris := make([]string, 0, len(dm.documents))
	for uri := range dm.documents {
		uris = append(uris, uri)
	}
	slices.Sort(uris)
	return uris
}

// RemoveDocument removes a document and its cache.
func (dm *DocumentManager) RemoveDocument(uri string) {
	dm.mu.Lock()
	defer dm.mu.Unlock()

	delete(dm.documents, uri)
	delete(dm.cache, uri)
	delete(dm.marked, uri)
	delete(dm.raw, uri)
}

// GetCache returns the cached parse results for a document.
func (dm *DocumentManager) GetCache(uri string, version int) (*DocumentCache, bool) {
	dm.mu.RLock()
	cached, ok := dm.cache[uri]
	dm.mu.RUnlock()

	if ok && cached.Version == version {
		return cached, true
	}
	return nil, false
}

// SetCache stores parsed results for a document.
func (dm *DocumentManager) SetCache(uri string, cache *DocumentCache) {
	dm.mu.Lock()
	defer dm.mu.Unlock()

	dm.cache[uri] = cache
}

// ParseDocument parses a document and returns cached results.
func (dm *DocumentManager) ParseDocument(uri string, version int) *DocumentCache {
	// Check cache first
	if cached, ok := dm.GetCache(uri, version); ok {
		return cached
	}

	// Get document content
	content, ok := dm.GetDocument(uri)
	if !ok {
		return &DocumentCache{Version: version}
	}

	cache := parseContent(uri, version, content)
	dm.SetCache(uri, cache)
	return cache
}

// parseContent lexes and parses content into a cache entry. A panic in the
// lexer or parser is contained here (issue #258): it is logged with its
// stack, and the document gets a degraded entry — the tokens when lexing
// completed, an empty program node, and no procedures or variables — so
// every feature keeps answering, from less information, instead of the
// same panic recurring in each request against this version.
func parseContent(uri string, version int, content string) (cache *DocumentCache) {
	var tokens []lexer.Token
	defer func() {
		if r := recover(); r != nil {
			fmt.Fprintf(os.Stderr, "ssl-lsp: panic parsing %s: %v\n%s\n", uri, r, debug.Stack())
			cache = &DocumentCache{
				Version: version,
				Tokens:  tokens,
				AST:     &parser.Node{Type: parser.NodeProgram},
			}
		}
	}()

	lex := lexer.NewLexer(content)
	tokens = lex.Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()

	return &DocumentCache{
		Version:    version,
		Tokens:     tokens,
		AST:        ast,
		Procedures: p.ExtractProcedures(ast),
		Variables:  p.ExtractVariables(),
	}
}

// OpenURIs returns the set of currently open document URIs.
func (dm *DocumentManager) OpenURIs() map[string]struct{} {
	dm.mu.RLock()
	defer dm.mu.RUnlock()

	uris := make(map[string]struct{}, len(dm.documents))
	for uri := range dm.documents {
		uris[uri] = struct{}{}
	}
	return uris
}

// IsOpen reports whether the document at uri is open, without the copy
// OpenURIs makes.
func (dm *DocumentManager) IsOpen(uri string) bool {
	dm.mu.RLock()
	defer dm.mu.RUnlock()
	_, open := dm.documents[uri]
	return open
}

// AllDocuments returns all document URIs.
func (dm *DocumentManager) AllDocuments() []string {
	dm.mu.RLock()
	defer dm.mu.RUnlock()

	uris := make([]string, 0, len(dm.documents))
	for uri := range dm.documents {
		uris = append(uris, uri)
	}
	return uris
}

// symbolView returns the text and the parse that hover, definition,
// references and rename read for a document, and the column they read a
// cursor at line and column from. For a SQL-mode data source the text is
// its header and the names of its `@name` placeholders
// (providers.DataSourceSymbolText): the SQL is not SSL, and read as SSL a
// comment hid the :PARAMETERS line or the rest of the query. The view
// keeps every position, so the caller converts positions against the
// stored text as before; dataSource says the view is in force. A cursor on
// the `@` of a placeholder is read on the name the `@` belongs to. For any
// other document it is the stored text, its cached parse and the column
// as given.
func (s *SSLServer) symbolView(uri string, version int, content string, line, column int) (text string, cache *DocumentCache, dataSource bool, at int) {
	if isDataSourceURI(uri) {
		if view, ok := providers.DataSourceSymbolText(content); ok {
			return view, parseContent(uri, version, view), true, providers.DataSourcePlaceholderColumn(content, view, line, column)
		}
	}
	return content, s.documents.ParseDocument(uri, version), false, column
}
