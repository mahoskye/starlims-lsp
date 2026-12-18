package server

import (
	"fmt"
	"os"
	"runtime/debug"
	"slices"
	"sync"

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
}

// DocumentManager manages documents and their caches.
type DocumentManager struct {
	documents map[string]string         // URI -> content
	cache     map[string]*DocumentCache // URI -> cache
	mu        sync.RWMutex
}

// NewDocumentManager creates a new DocumentManager.
func NewDocumentManager() *DocumentManager {
	return &DocumentManager{
		documents: make(map[string]string),
		cache:     make(map[string]*DocumentCache),
	}
}

// SetDocument stores or updates a document.
func (dm *DocumentManager) SetDocument(uri string, content string, version int) {
	dm.mu.Lock()
	defer dm.mu.Unlock()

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
// references and rename read for a document. For a SQL-mode data source
// that is its header and the names of its `@name` placeholders
// (providers.DataSourceSymbolText): the SQL is not SSL, and read as SSL a
// comment hid the :PARAMETERS line or the rest of the query. The view
// keeps every position, so the caller converts positions against the
// stored text as before; dataSource says the view is in force. For any
// other document it is the stored text and its cached parse.
func (s *SSLServer) symbolView(uri string, version int, content string) (text string, cache *DocumentCache, dataSource bool) {
	if isDataSourceURI(uri) {
		if view, ok := providers.DataSourceSymbolText(content); ok {
			return view, parseContent(uri, version, view), true
		}
	}
	return content, s.documents.ParseDocument(uri, version), false
}
