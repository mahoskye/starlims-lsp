package server

import (
	"fmt"
	"io"
	"os"
	"path/filepath"
	"runtime/debug"
	"slices"
	"sort"
	"strings"
	"sync"
	"sync/atomic"
	"time"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"
)

// sslFileExtensions are the file extensions to index.
var sslFileExtensions = []string{".srvscr", ".ssl", ".ssl.txt", ".ds", ".ds.txt"}

// maxSymbolResults caps the number of results returned by SearchSymbols.
const maxSymbolResults = 500

// IndexedProcedure is a lightweight procedure representation for the workspace index.
type IndexedProcedure struct {
	Name       string
	Parameters []string
	StartLine  int
	EndLine    int
	// NameRange is where the name stands on the header, in characters of
	// the file as read from disk (readSource): where a jump to the
	// procedure lands while its file is not open. Zero for a procedure
	// that only an open buffer has, whose place is read from the buffer.
	NameRange providers.Range
	// Doc carries the parsed docblock for cross-file hover/completion.
	// Raw is zeroed at index time to avoid retaining full comment text.
	Doc parser.ProcedureDoc
	// IsPrivate marks /*@private; or /*@protected; annotated procedures —
	// unreachable via DoProc/ExecFunction, excluded from cross-file
	// completion (navigation still resolves them).
	IsPrivate bool
	// unsaved marks a procedure that only the open buffer has
	// (SyncLiveProcedures).
	unsaved bool
}

// FileSymbols stores the indexed symbols for a single file.
type FileSymbols struct {
	URI          string
	Procedures   []IndexedProcedure
	IsClass      bool
	IsDataSource bool
	ModTime      time.Time
	// Script identity (spec feature.cross_file_resolution/A1-A3):
	// ScriptName is the basename minus SSL extension; Category comes from
	// a canonical export-tree anchor ("" without one); HasLayoutAnchor
	// records whether an anchor was found.
	ScriptName      string
	Category        string
	HasLayoutAnchor bool
	// ParentFolder names the folder that holds the file. Without an anchor
	// it stands in for the category in a 2-part dispatch target (A26); it
	// is never part of the file's identity or display name.
	ParentFolder string
	// EntryParameters/EntryParamsLine describe the script's top-level
	// :PARAMETERS (the 2-part ExecFunction entry-point signature).
	// EntryParamsLine is 1-based; -1 when the script has none.
	EntryParameters []string
	EntryParamsLine int
	// DeclaredVars are all variable names declared anywhere in the file
	// (:DECLARE/:PUBLIC/:PARAMETERS, deduplicated) — what an :INCLUDE of
	// this file splices into the including script. IncludeTargets are the
	// file's own :INCLUDE targets, for the transitive closure walk
	// (spec feature.cross_file_resolution/A18-A19).
	DeclaredVars   []string
	IncludeTargets []string
	// ClassFields are the fields a class file declares: the names declared
	// outside every procedure, each where it stands in its :DECLARE, in
	// characters of the file as read from disk. Empty for a file that is
	// not a class. With Procedures they are the members `Me:` and `Base:`
	// completion offer from a class that is not open (feature.completion,
	// issue #380), and where a jump to a field lands.
	ClassFields []providers.ClassFieldDecl
	// ClassName is the name a class file's :CLASS statement declares, and
	// ClassNameRange where it stands, as NameRange does for a procedure:
	// where a jump to the class lands while its file is not open.
	ClassName      string
	ClassNameRange providers.Range
	// CallSites are the file's dispatch/RunDS/:INCLUDE call sites
	// (issue #125). Candidate discovery only: reference locations and
	// rename edits are always recomputed from current content at request
	// time, never emitted from these indexed positions.
	CallSites []IndexedCallSite
	// ClassSites are where the file creates an object of a user-defined
	// class, calls a method on one, or inherits one: the call graph's
	// class edges (issue #369).
	ClassSites []providers.ClassSite
	// FieldSites are where the file reads or writes a member without
	// calling it, on Me, Base or a variable whose class is settled
	// (providers.ClassField): what references to a class field look
	// through in a file that is not open.
	FieldSites []providers.ClassSite
	// Regions are the file's comment regions, for the region path of each
	// call-graph node (feature.call_graph). HasAstral records whether the
	// text holds a character outside the Basic Multilingual Plane, so the
	// call graph reads a file again only when its positions need
	// converting to UTF-16.
	Regions   []providers.RegionInfo
	HasAstral bool
}

// IndexedCallSite is one call site stored in the index. Kind mirrors
// providers.CallSiteKind; positions are 0-based and cover the string
// content (or include path).
type IndexedCallSite struct {
	Kind      providers.CallSiteKind
	Raw       string
	IsDoProc  bool
	Line      int
	StartChar int
	EndChar   int
}

// indexedCallSites converts extracted call sites to their indexed form.
func indexedCallSites(sites []providers.CallSite) []IndexedCallSite {
	if len(sites) == 0 {
		return nil
	}
	out := make([]IndexedCallSite, len(sites))
	for i, s := range sites {
		out[i] = IndexedCallSite{
			Kind:      s.Kind,
			Raw:       s.Raw,
			IsDoProc:  s.IsDoProc,
			Line:      s.Range.Start.Line,
			StartChar: s.Range.Start.Character,
			EndChar:   s.Range.End.Character,
		}
	}
	return out
}

// URICallSite pairs an indexed call site with its file.
type URICallSite struct {
	URI  string
	Site IndexedCallSite
}

// IndexResolution is one candidate returned by the resolver methods.
type IndexResolution struct {
	URI  string
	Line int // 0-based target line
	// Range is where a jump to the target lands, in characters: the name
	// of a procedure, or the start of a script's entry line.
	Range    providers.Range
	IsEntry  bool   // script entry point (vs a specific procedure)
	ProcName string // resolved procedure name when !IsEntry
	Anchored bool   // candidate came from a canonical-layout match
}

// maxResolutionCandidates caps ambiguous resolution result sets.
const maxResolutionCandidates = 10

// WorkspaceSymbolResult is returned by SearchSymbols.
type WorkspaceSymbolResult struct {
	Name      string
	Kind      int // 12 = Function, 6 = Method, 5 = Class
	URI       string
	StartLine int
	EndLine   int
	// NameRange is where the name stands on the header, in characters.
	// HasAstral says whether the file holds a character outside the Basic
	// Multilingual Plane: only then do characters and UTF-16 units differ,
	// and the file has to be read to convert the range.
	NameRange providers.Range
	HasAstral bool
}

// WorkspaceIndex is a thread-safe index of symbols across all workspace files.
type WorkspaceIndex struct {
	mu       sync.RWMutex
	files    map[string]*FileSymbols
	rootURIs []string
	indexing atomic.Bool
	stopCh   chan struct{}
	doneCh   chan struct{}

	// sem bounds the parsing goroutines shared by the startup walk and
	// ReindexAsync; pending tracks ReindexAsync work so Stop and tests can
	// wait for it.
	sem     chan struct{}
	pending sync.WaitGroup
	// onChange, when set before indexing starts, is called after the
	// startup walk and after each later change to the index, from any
	// goroutine and with no lock held.
	onChange func()
	// gen counts index mutations per URI, under mu. A parse commits only
	// if its URI's generation is still the one it started with, so an
	// in-flight parse cannot re-add a file removed (or re-queued) after it
	// began (issue #258).
	gen map[string]uint64

	// Secondary lookups, all keyed lowercase, maintained alongside files
	// under mu. Values are URI sets stored as sorted-on-read slices.
	byScriptName map[string][]string            // script name -> URIs
	byCategory   map[string]map[string][]string // category -> script -> URIs
	byProcName   map[string][]string            // procedure name -> URIs
}

// indexWorkers bounds concurrent file parses.
const indexWorkers = 4

// indexFileHook, when set, runs at the start of every file parse. Tests
// use it to inject a panic; it is nil in production.
var indexFileHook func(uri string)

// serverLog receives what the server has to report outside a request's
// answer (a panic in background work, a setting it cannot use): stderr,
// which is the editor's LSP output channel. Tests capture it.
var serverLog io.Writer = os.Stderr

// NewWorkspaceIndex creates a new workspace index for the given root URIs.
func NewWorkspaceIndex(rootURIs []string) *WorkspaceIndex {
	return &WorkspaceIndex{
		files:        make(map[string]*FileSymbols),
		rootURIs:     rootURIs,
		stopCh:       make(chan struct{}),
		doneCh:       make(chan struct{}),
		sem:          make(chan struct{}, indexWorkers),
		gen:          make(map[string]uint64),
		byScriptName: make(map[string][]string),
		byCategory:   make(map[string]map[string][]string),
		byProcName:   make(map[string][]string),
	}
}

// StartBackgroundIndex walks the workspace roots and indexes all SSL files.
func (wi *WorkspaceIndex) StartBackgroundIndex() {
	wi.indexing.Store(true)
	go func() {
		defer close(wi.doneCh)
		defer wi.indexing.Store(false)

		var wg sync.WaitGroup

		for _, rootURI := range wi.rootURIs {
			rootPath := uriToPath(rootURI)
			if rootPath == "" {
				continue
			}

			wi.walkScripts(rootPath, func(path string) {
				uri := pathToURI(path)
				gen := wi.nextGen(uri)
				wg.Add(1)
				wi.sem <- struct{}{} // acquire
				go func() {
					defer wg.Done()
					defer func() { <-wi.sem }() // release

					// Check for cancellation before parsing
					select {
					case <-wi.stopCh:
						return
					default:
					}

					wi.safeIndex(uri, gen)
				}()
			})
		}

		wg.Wait()
		wi.changed()
	}()
}

// walkScripts calls visit with the path of every SSL file below dir, until
// the index is stopped.
func (wi *WorkspaceIndex) walkScripts(dir string, visit func(path string)) {
	// A directory that is a symbolic link is walked through its trailing
	// separator: WalkDir does not follow the link itself, and the paths
	// below it keep the name the client uses.
	walkRoot := dir
	if !os.IsPathSeparator(walkRoot[len(walkRoot)-1]) {
		walkRoot += string(filepath.Separator)
	}

	filepath.WalkDir(walkRoot, func(path string, d os.DirEntry, err error) error {
		if err != nil {
			return nil // skip errors, continue walking
		}

		// Check for cancellation
		select {
		case <-wi.stopCh:
			return filepath.SkipAll
		default:
		}

		if d.IsDir() {
			// Dot-directories (.git, .claude, .history, ...) hold
			// copies of scripts — history snapshots, worktrees —
			// that would index every procedure twice (issue #255).
			if path != walkRoot && strings.HasPrefix(d.Name(), ".") {
				return filepath.SkipDir
			}
			return nil
		}

		if isSSLFile(path) {
			visit(path)
		}
		return nil
	})
}

// IndexFolderAsync indexes the SSL files below uri when it names a folder
// the startup walk covers: a workspace root or a folder below one, outside
// the dot-directories. A client may report a created folder as one event,
// and a folder moved outside the editor arrives so: without this the index
// lost the files under the old name and never read them under the new one.
// The files in skip (the open documents, whose text is the newer one) are
// left as they are. The walk runs on its own goroutine, as every parse
// does: a folder can hold a checkout.
func (wi *WorkspaceIndex) IndexFolderAsync(uri string, skip map[string]struct{}) {
	dir := uriToPath(uri)
	if dir == "" || !wi.walksFolder(dir) {
		return
	}
	wi.pending.Add(1)
	go func() {
		defer wi.pending.Done()
		if info, err := os.Stat(dir); err != nil || !info.IsDir() {
			return
		}
		wi.walkScripts(dir, func(path string) {
			file := pathToURI(path)
			if _, skipped := skip[file]; !skipped {
				wi.ReindexAsync(file)
			}
		})
	}()
}

// walksFolder reports whether the startup walk enters dir: a workspace
// root, or a folder below one with no dot-directory on the way, itself
// included.
func (wi *WorkspaceIndex) walksFolder(dir string) bool {
	for _, rootURI := range wi.rootURIs {
		rootPath := uriToPath(rootURI)
		if rootPath == "" {
			continue
		}
		rel, err := filepath.Rel(rootPath, dir)
		if err != nil || rel == ".." || strings.HasPrefix(rel, ".."+string(filepath.Separator)) {
			continue
		}
		if rel == "." {
			return true
		}
		for _, name := range strings.Split(filepath.ToSlash(rel), "/") {
			if strings.HasPrefix(name, ".") {
				return false
			}
		}
		return true
	}
	return false
}

// changed reports a change to the index to onChange.
func (wi *WorkspaceIndex) changed() {
	if wi.onChange != nil {
		wi.onChange()
	}
}

// InHiddenDir reports whether uri lies inside a dot-directory below one of
// the workspace roots (.git, .claude, .history, ...). The background walk
// skips those directories; file-watcher events for them are ignored too so
// the index never gains the copies (issue #255).
func (wi *WorkspaceIndex) InHiddenDir(uri string) bool {
	path := uriToPath(uri)
	if path == "" {
		return false
	}
	for _, rootURI := range wi.rootURIs {
		rootPath := uriToPath(rootURI)
		if rootPath == "" {
			continue
		}
		rel, err := filepath.Rel(rootPath, path)
		if err != nil || rel == "." || strings.HasPrefix(rel, "..") {
			continue
		}
		comps := strings.Split(filepath.ToSlash(rel), "/")
		for _, c := range comps[:len(comps)-1] {
			if strings.HasPrefix(c, ".") {
				return true
			}
		}
		return false
	}
	return false
}

// Indexable reports whether the index may hold uri: an SSL file inside a
// workspace root and outside its dot-directories, the set the background
// walk covers. A copy opened from anywhere else (`.history`, a second
// checkout) would make every procedure it repeats ambiguous.
func (wi *WorkspaceIndex) Indexable(uri string) bool {
	path := uriToPath(uri)
	if path == "" || !isSSLFile(path) || wi.InHiddenDir(uri) {
		return false
	}
	for _, rootURI := range wi.rootURIs {
		rootPath := uriToPath(rootURI)
		if rootPath == "" {
			continue
		}
		if rel, err := filepath.Rel(rootPath, path); err == nil && rel != ".." && !strings.HasPrefix(rel, ".."+string(filepath.Separator)) {
			return true
		}
	}
	return false
}

// RelativePath names uri as a developer reads it: its path below the
// workspace root that holds it, with forward slashes; the whole path for a
// file outside every root.
func (wi *WorkspaceIndex) RelativePath(uri string) string {
	path := uriToPath(uri)
	if path == "" {
		return uri
	}
	for _, rootURI := range wi.rootURIs {
		rootPath := uriToPath(rootURI)
		if rootPath == "" {
			continue
		}
		if rel, err := filepath.Rel(rootPath, path); err == nil && rel != ".." && !strings.HasPrefix(rel, ".."+string(filepath.Separator)) {
			return filepath.ToSlash(rel)
		}
	}
	return filepath.ToSlash(path)
}

// SyncLiveProcedures sets which procedures of an open document its file on
// disk does not have yet, so a dispatch to a procedure renamed or added in
// the editor resolves before the file is saved. The names on disk stay: a
// write must remain unambiguous against them too (rename's two views). The
// names an earlier state of the buffer added go when the buffer drops them.
func (wi *WorkspaceIndex) SyncLiveProcedures(uri string, procs []parser.ProcedureInfo) {
	wi.mu.Lock()
	defer wi.mu.Unlock()
	fs, ok := wi.files[uri]
	if !ok {
		return
	}
	var synced []IndexedProcedure
	known := make(map[string]bool, len(fs.Procedures))
	var before, after []string
	for _, p := range fs.Procedures {
		if p.unsaved {
			before = append(before, strings.ToLower(p.Name))
			continue
		}
		synced = append(synced, p)
		known[strings.ToLower(p.Name)] = true
	}
	for _, p := range procs {
		if name := strings.ToLower(p.Name); !known[name] {
			known[name] = true
			live := newIndexedProcedure(p, nil)
			live.unsaved = true
			synced = append(synced, live)
			after = append(after, name)
		}
	}
	if slices.Equal(before, after) {
		return
	}
	// Readers may hold the old entry: replace it, never change it.
	live := *fs
	live.Procedures = synced
	wi.removeFromLookupsLocked(fs)
	wi.files[uri] = &live
	wi.addToLookupsLocked(&live)
}

// newIndexedProcedure is the index's record of a parsed procedure. tokens
// are the file's, to find the name on the header; nil for a procedure of
// an open buffer, which is never located from the index.
func newIndexedProcedure(proc parser.ProcedureInfo, tokens []lexer.Token) IndexedProcedure {
	doc := proc.Doc
	doc.Raw = "" // full comment text is not needed at workspace scale
	indexed := IndexedProcedure{
		Name:       proc.Name,
		Parameters: proc.Parameters,
		StartLine:  proc.StartLine,
		EndLine:    proc.EndLine,
		Doc:        doc,
		IsPrivate:  proc.IsPrivate,
	}
	if tokens != nil {
		indexed.NameRange = providers.ProcedureNameRange(tokens, proc)
	}
	return indexed
}

// ReindexAsync queues uri for indexing on the background worker and
// returns at once, so a burst of file-watcher events (a large checkout)
// never holds up request handling. A RemoveFile or a later ReindexAsync
// for the same URI supersedes it, even mid-parse.
func (wi *WorkspaceIndex) ReindexAsync(uri string) {
	uri = canonicalURI(uri)
	gen := wi.nextGen(uri)
	wi.pending.Add(1)
	go func() {
		defer wi.pending.Done()
		select {
		case wi.sem <- struct{}{}:
		case <-wi.stopCh:
			return
		}
		defer func() { <-wi.sem }()
		select {
		case <-wi.stopCh:
			return
		default:
		}
		wi.safeIndex(uri, gen)
		wi.changed()
	}()
}

// nextGen starts a new generation for uri and returns it.
func (wi *WorkspaceIndex) nextGen(uri string) uint64 {
	wi.mu.Lock()
	defer wi.mu.Unlock()
	wi.gen[uri]++
	return wi.gen[uri]
}

// safeIndex indexes one file on a background goroutine. A panic while
// parsing it is logged with its stack and the file is skipped: without
// the recover, one file the parser cannot handle would end the server
// process on every startup (issue #258).
func (wi *WorkspaceIndex) safeIndex(uri string, gen uint64) {
	defer func() {
		if rec := recover(); rec != nil {
			fmt.Fprintf(serverLog, "ssl-lsp: panic indexing %s, file skipped: %v\n%s\n", uri, rec, debug.Stack())
		}
	}()
	_ = wi.indexFile(uri, gen)
}

// IndexFile reads a file from disk and indexes its symbols, synchronously.
func (wi *WorkspaceIndex) IndexFile(uri string) error {
	uri = canonicalURI(uri)
	return wi.indexFile(uri, wi.nextGen(uri))
}

// indexFile parses uri and commits the result only if gen is still the
// URI's current generation.
func (wi *WorkspaceIndex) indexFile(uri string, gen uint64) error {
	if indexFileHook != nil {
		indexFileHook(uri)
	}
	path := uriToPath(uri)
	if path == "" {
		return nil
	}

	content, err := readSource(path)
	if err != nil {
		return err
	}

	info, err := os.Stat(path)
	if err != nil {
		return err
	}

	lex := lexer.NewLexer(content)
	tokens := lex.Tokenize()
	p := parser.NewParser(tokens)
	ast := p.Parse()
	procs := p.ExtractProcedures(ast)

	indexed := make([]IndexedProcedure, len(procs))
	for i, proc := range procs {
		indexed[i] = newIndexedProcedure(proc, tokens)
	}

	category, scriptName, anchored := deriveScriptIdentity(path)
	entryParams, entryLine := entryParameters(uri, content, p, ast)
	variables := p.ExtractVariables()
	className, classNameRange, isClass := providers.ClassStatement(tokens)
	var classFields []providers.ClassFieldDecl
	if isClass {
		classFields = providers.ClassFieldDecls(procs, variables)
	}
	var classSites, fieldSites []providers.ClassSite
	for _, site := range providers.ExtractClassMemberSites(tokens) {
		if site.Kind == providers.ClassField {
			fieldSites = append(fieldSites, site)
		} else {
			classSites = append(classSites, site)
		}
	}

	fs := &FileSymbols{
		URI:             uri,
		Procedures:      indexed,
		IsClass:         isClass,
		ClassFields:     classFields,
		ClassName:       className,
		ClassNameRange:  classNameRange,
		IsDataSource:    isDataSourceURI(uri),
		ModTime:         info.ModTime(),
		ScriptName:      scriptName,
		Category:        category,
		HasLayoutAnchor: anchored,
		ParentFolder:    parentFolderName(path),
		EntryParameters: entryParams,
		EntryParamsLine: entryLine,
		DeclaredVars:    dedupeVariableNames(variables),
		IncludeTargets:  providers.ExtractIncludeTargets(tokens),
		CallSites:       indexedCallSites(providers.ExtractCallSites(tokens)),
		ClassSites:      classSites,
		FieldSites:      fieldSites,
		Regions:         providers.ExtractRegions(tokens),
		HasAstral:       hasAstral(content),
	}

	wi.mu.Lock()
	defer wi.mu.Unlock()
	if wi.gen[uri] != gen {
		// Removed or re-queued while this parse ran: the newer event wins.
		return nil
	}
	if old, ok := wi.files[uri]; ok {
		wi.removeFromLookupsLocked(old)
	}
	wi.files[uri] = fs
	wi.addToLookupsLocked(fs)

	return nil
}

// dedupeVariableNames returns the unique variable names (original casing of
// first occurrence, case-insensitive dedupe) from parsed variable info.
func dedupeVariableNames(vars []parser.VariableInfo) []string {
	if len(vars) == 0 {
		return nil
	}
	seen := make(map[string]bool, len(vars))
	names := make([]string, 0, len(vars))
	for _, v := range vars {
		key := strings.ToLower(v.Name)
		if seen[key] {
			continue
		}
		seen[key] = true
		names = append(names, v.Name)
	}
	return names
}

// RemoveFile removes a file from the index, or every file below uri when it
// names a directory: a client may report a deleted directory as one event.
// It also supersedes any parse of the file still in flight, so that parse
// cannot add it back.
func (wi *WorkspaceIndex) RemoveFile(uri string) {
	uri = canonicalURI(uri)
	wi.mu.Lock()
	wi.removeLocked(uri)
	if !isSSLFile(uriToPath(uri)) {
		prefix := strings.TrimSuffix(uri, "/") + "/"
		// gen holds every URI ever queued, indexed or still in flight.
		for below := range wi.gen {
			if strings.HasPrefix(below, prefix) {
				wi.removeLocked(below)
			}
		}
	}
	wi.mu.Unlock()
	wi.changed()
}

func (wi *WorkspaceIndex) removeLocked(uri string) {
	wi.gen[uri]++
	if old, ok := wi.files[uri]; ok {
		wi.removeFromLookupsLocked(old)
	}
	delete(wi.files, uri)
}

func (wi *WorkspaceIndex) addToLookupsLocked(fs *FileSymbols) {
	script := strings.ToLower(fs.ScriptName)
	if script != "" {
		wi.byScriptName[script] = appendUnique(wi.byScriptName[script], fs.URI)
	}
	if fs.Category != "" {
		cat := strings.ToLower(fs.Category)
		if wi.byCategory[cat] == nil {
			wi.byCategory[cat] = make(map[string][]string)
		}
		wi.byCategory[cat][script] = appendUnique(wi.byCategory[cat][script], fs.URI)
	}
	for _, proc := range fs.Procedures {
		name := strings.ToLower(proc.Name)
		wi.byProcName[name] = appendUnique(wi.byProcName[name], fs.URI)
	}
}

func (wi *WorkspaceIndex) removeFromLookupsLocked(fs *FileSymbols) {
	script := strings.ToLower(fs.ScriptName)
	wi.byScriptName[script] = removeString(wi.byScriptName[script], fs.URI)
	if len(wi.byScriptName[script]) == 0 {
		delete(wi.byScriptName, script)
	}
	if fs.Category != "" {
		cat := strings.ToLower(fs.Category)
		if scripts := wi.byCategory[cat]; scripts != nil {
			scripts[script] = removeString(scripts[script], fs.URI)
			if len(scripts[script]) == 0 {
				delete(scripts, script)
			}
			if len(scripts) == 0 {
				delete(wi.byCategory, cat)
			}
		}
	}
	for _, proc := range fs.Procedures {
		name := strings.ToLower(proc.Name)
		wi.byProcName[name] = removeString(wi.byProcName[name], fs.URI)
		if len(wi.byProcName[name]) == 0 {
			delete(wi.byProcName, name)
		}
	}
}

func appendUnique(list []string, v string) []string {
	for _, s := range list {
		if s == v {
			return list
		}
	}
	return append(list, v)
}

func removeString(list []string, v string) []string {
	for i, s := range list {
		if s == v {
			return append(list[:i], list[i+1:]...)
		}
	}
	return list
}

// SearchSymbols searches the index for symbols matching the query.
// It skips URIs in the openURIs set (those are handled by the caller from open documents).
func (wi *WorkspaceIndex) SearchSymbols(query string, openURIs map[string]struct{}) []WorkspaceSymbolResult {
	wi.mu.RLock()
	defer wi.mu.RUnlock()

	queryLower := strings.ToLower(query)
	var results []WorkspaceSymbolResult

	for uri, fs := range wi.files {
		if _, open := openURIs[uri]; open {
			continue
		}

		for _, proc := range fs.Procedures {
			if query != "" && !strings.Contains(strings.ToLower(proc.Name), queryLower) {
				continue
			}

			kind := 12 // SymbolKindFunction
			if fs.IsClass {
				kind = 6 // SymbolKindMethod
			}

			results = append(results, WorkspaceSymbolResult{
				Name:      proc.Name,
				Kind:      kind,
				URI:       uri,
				StartLine: proc.StartLine,
				EndLine:   proc.EndLine,
				NameRange: proc.NameRange,
				HasAstral: fs.HasAstral,
			})

			if len(results) >= maxSymbolResults {
				return results
			}
		}
	}

	return results
}

// Stop signals the background indexer to stop and waits for it, and for
// any queued re-indexing, to finish.
func (wi *WorkspaceIndex) Stop() {
	close(wi.stopCh)
	<-wi.doneCh
	wi.pending.Wait()
}

// IsIndexing returns whether background indexing is in progress.
func (wi *WorkspaceIndex) IsIndexing() bool {
	return wi.indexing.Load()
}

// FileCount returns the number of indexed files.
func (wi *WorkspaceIndex) FileCount() int {
	wi.mu.RLock()
	defer wi.mu.RUnlock()
	return len(wi.files)
}

// isSSLFile checks if a path has a recognized SSL file extension.
func isSSLFile(path string) bool {
	lower := strings.ToLower(path)
	for _, ext := range sslFileExtensions {
		if strings.HasSuffix(lower, ext) {
			return true
		}
	}
	return false
}

// isClassFileFromTokens checks if tokens represent a class file.
func isClassFileFromTokens(tokens []lexer.Token) bool {
	for _, token := range tokens {
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}
		return token.Type == lexer.TokenKeyword && strings.EqualFold(token.Text, ":CLASS")
	}
	return false
}

// --- Cross-file resolution (spec feature.cross_file_resolution) ---

// entryResolutionLocked builds a script-entry resolution for a file: the
// target line is the file-level :PARAMETERS line when present, else 0.
func entryResolutionLocked(fs *FileSymbols) IndexResolution {
	line := 0
	if fs.EntryParamsLine > 0 {
		line = fs.EntryParamsLine - 1
	}
	return IndexResolution{URI: fs.URI, Line: line, Range: lineStartRange(line), IsEntry: true, Anchored: fs.HasLayoutAnchor}
}

// lineStartRange is the empty range at the start of the 0-based line.
func lineStartRange(line int) providers.Range {
	return providers.Range{Start: providers.Position{Line: line}, End: providers.Position{Line: line}}
}

// procResolutionLocked builds a procedure resolution when the named
// procedure exists in the file; ok is false otherwise. Private procedures
// resolve too — navigation follows author intent; completion filters
// separately.
func procResolutionLocked(fs *FileSymbols, procName string) (IndexResolution, bool) {
	for _, proc := range fs.Procedures {
		if strings.EqualFold(proc.Name, procName) {
			return IndexResolution{
				URI:      fs.URI,
				Line:     proc.StartLine - 1,
				Range:    proc.NameRange,
				ProcName: proc.Name,
				Anchored: fs.HasLayoutAnchor,
			}, true
		}
	}
	return IndexResolution{}, false
}

// orderResolutions applies the normative candidate ordering: anchored
// canonical-layout matches first, then path-lexicographic by URI; the set
// is capped at maxResolutionCandidates.
func orderResolutions(res []IndexResolution) []IndexResolution {
	sort.SliceStable(res, func(i, j int) bool {
		if res[i].Anchored != res[j].Anchored {
			return res[i].Anchored
		}
		return res[i].URI < res[j].URI
	})
	if len(res) > maxResolutionCandidates {
		res = res[:maxResolutionCandidates]
	}
	return res
}

// ResolveDispatchTarget resolves a dotted DoProc/ExecFunction target.
// 1-part targets are same-script by language semantics and return nil.
//
// 2-part "A.B": category A + script B -> entry point; script-basename A
// with procedure B -> procedure (flat form); both rule sets are returned
// when both hit. 3+-part "...Cat.Script.Proc": category chain first, then
// script-basename degradation ignoring the category when the chain found
// no script. Final fallback for either shape: a workspace-unique procedure
// name (last segment) when no rule found the named script — a found script
// lacking the procedure is a truthful null. A 2-part target nothing above
// resolved may still name a folder and a script in it (folderScriptLocked).
func (wi *WorkspaceIndex) ResolveDispatchTarget(target string) []IndexResolution {
	parts := strings.Split(target, ".")
	if len(parts) < 2 {
		return nil
	}
	for _, p := range parts {
		if strings.TrimSpace(p) == "" {
			return nil
		}
	}

	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var results []IndexResolution
	// scriptMatched records whether any rule found the named SCRIPT, with
	// or without the procedure. A found script that lacks the procedure is
	// a truthful null: no later rule may land in a different script
	// (issue #255).
	scriptMatched := false

	if len(parts) == 2 {
		// Rule 1: Category.Script -> entry point.
		for _, uri := range wi.byCategory[strings.ToLower(parts[0])][strings.ToLower(parts[1])] {
			if fs := wi.files[uri]; fs != nil && !fs.IsDataSource {
				scriptMatched = true
				results = append(results, entryResolutionLocked(fs))
			}
		}
		// Rule 2: Script.Procedure (flat form).
		for _, uri := range wi.byScriptName[strings.ToLower(parts[0])] {
			if fs := wi.files[uri]; fs != nil && !fs.IsDataSource {
				scriptMatched = true
				if r, ok := procResolutionLocked(fs, parts[1]); ok {
					results = append(results, r)
				}
			}
		}
	} else {
		category := strings.ToLower(strings.Join(parts[:len(parts)-2], "."))
		script := strings.ToLower(parts[len(parts)-2])
		procName := parts[len(parts)-1]

		// Rule 1: Category.Script.Proc.
		for _, uri := range wi.byCategory[category][script] {
			if fs := wi.files[uri]; fs != nil && !fs.IsDataSource {
				scriptMatched = true
				if r, ok := procResolutionLocked(fs, procName); ok {
					results = append(results, r)
				}
			}
		}
		// Rule 2: degrade to script-basename match, ignoring the category —
		// only when the category chain found no script at all. Where
		// several scripts have the name, a script outside the canonical
		// layout whose folder the target names comes before the others:
		// its folder stands in for the category, as in a 2-part target
		// (folderScriptLocked). Of `Orders/Helpers.ssl` and
		// `Lab/Helpers.ssl`, `Orders.Helpers.Total` means the first.
		if !scriptMatched {
			folder := parts[len(parts)-3]
			var named, inFolder []*FileSymbols
			for _, uri := range wi.byScriptName[script] {
				if fs := wi.files[uri]; fs != nil && !fs.IsDataSource {
					named = append(named, fs)
					if !fs.HasLayoutAnchor && strings.EqualFold(fs.ParentFolder, folder) {
						inFolder = append(inFolder, fs)
					}
				}
			}
			if len(inFolder) > 0 {
				named = inFolder
			}
			for _, fs := range named {
				scriptMatched = true
				if r, ok := procResolutionLocked(fs, procName); ok {
					results = append(results, r)
				}
			}
		}
	}

	// Final fallback: workspace-unique procedure name (uniqueness gate
	// keeps flat-layout guessing from producing noise), only when no rule
	// found the named script.
	if !scriptMatched {
		procName := parts[len(parts)-1]
		if uris := wi.byProcName[strings.ToLower(procName)]; len(uris) == 1 {
			if fs := wi.files[uris[0]]; fs != nil && !fs.IsDataSource {
				if r, ok := procResolutionLocked(fs, procName); ok {
					results = append(results, r)
				}
			}
		}
	}

	// Last, so that it only answers where there was no answer: Folder.Script
	// for a script outside the canonical layout.
	if len(parts) == 2 && !scriptMatched && len(results) == 0 {
		if fs := wi.folderScriptLocked(parts[0], parts[1]); fs != nil {
			results = append(results, entryResolutionLocked(fs))
		}
	}

	return orderResolutions(results)
}

// folderScriptLocked returns the one unanchored script named script whose
// parent folder is named folder, case-insensitively, or nil when there is
// none or more than one: folders of the same name in different places are
// not guessed between.
func (wi *WorkspaceIndex) folderScriptLocked(folder, script string) *FileSymbols {
	var found *FileSymbols
	for _, uri := range wi.byScriptName[strings.ToLower(script)] {
		fs := wi.files[uri]
		if fs == nil || fs.IsDataSource || fs.HasLayoutAnchor || !strings.EqualFold(fs.ParentFolder, folder) {
			continue
		}
		if found != nil {
			return nil
		}
		found = fs
	}
	return found
}

// DispatchResolvesToClassOnly reports whether a dotted dispatch target has
// at least one resolution candidate and every candidate lands in a class
// file (diag.execfunction_class_target, issue #143). The all-candidates
// gate is deliberate: a target that also matches an ordinary script stays
// unflagged, mirroring the conservative write side of #125.
func (wi *WorkspaceIndex) DispatchResolvesToClassOnly(target string) bool {
	resolutions := wi.ResolveDispatchTarget(target)
	if len(resolutions) == 0 {
		return false
	}
	wi.mu.RLock()
	defer wi.mu.RUnlock()
	for _, r := range resolutions {
		fs := wi.files[r.URI]
		if fs == nil || !fs.IsClass {
			return false
		}
	}
	return true
}

// ResolveIncludeTarget resolves an :INCLUDE target ("Name" or
// "Category.Script", already unquoted) to candidate files at line 0.
func (wi *WorkspaceIndex) ResolveIncludeTarget(target string) []IndexResolution {
	parts := strings.Split(target, ".")
	for _, p := range parts {
		if strings.TrimSpace(p) == "" {
			return nil
		}
	}

	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var results []IndexResolution

	if len(parts) >= 2 {
		category := strings.ToLower(strings.Join(parts[:len(parts)-1], "."))
		script := strings.ToLower(parts[len(parts)-1])
		for _, uri := range wi.byCategory[category][script] {
			if fs := wi.files[uri]; fs != nil && !fs.IsDataSource {
				results = append(results, IndexResolution{URI: fs.URI, IsEntry: true, Anchored: fs.HasLayoutAnchor})
			}
		}
	}
	if len(results) == 0 {
		// Bare name, or dotted target degrading to a basename match.
		for _, uri := range wi.byScriptName[strings.ToLower(parts[len(parts)-1])] {
			if fs := wi.files[uri]; fs != nil && !fs.IsDataSource {
				results = append(results, IndexResolution{URI: fs.URI, IsEntry: true, Anchored: fs.HasLayoutAnchor})
			}
		}
	}

	return orderResolutions(results)
}

// ResolveDataSourceTarget resolves a RunDS target ("Category.Name" or bare
// "Name") to data-source files only. 1-part targets resolve by basename —
// unlike dispatch targets, a data source is always a separate file
// (spec feature.cross_file_resolution/A15-A17). Targets resolve to the
// file's entry (its file-level :PARAMETERS line when present).
func (wi *WorkspaceIndex) ResolveDataSourceTarget(target string) []IndexResolution {
	parts := strings.Split(target, ".")
	for _, p := range parts {
		if strings.TrimSpace(p) == "" {
			return nil
		}
	}

	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var results []IndexResolution

	if len(parts) >= 2 {
		category := strings.ToLower(strings.Join(parts[:len(parts)-1], "."))
		name := strings.ToLower(parts[len(parts)-1])
		for _, uri := range wi.byCategory[category][name] {
			if fs := wi.files[uri]; fs != nil && fs.IsDataSource {
				results = append(results, entryResolutionLocked(fs))
			}
		}
	}
	if len(results) == 0 {
		// Bare name, or dotted target degrading to a basename match.
		for _, uri := range wi.byScriptName[strings.ToLower(parts[len(parts)-1])] {
			if fs := wi.files[uri]; fs != nil && fs.IsDataSource {
				results = append(results, entryResolutionLocked(fs))
			}
		}
	}

	return orderResolutions(results)
}

// ResolveClassTarget resolves the class named by CreateUdObject or
// :INHERIT ("Category.Class" or bare "Class") to class files only: the
// category chain, degrading to a basename match, as for an :INCLUDE.
// Targets resolve to the file (line 0).
func (wi *WorkspaceIndex) ResolveClassTarget(target string) []IndexResolution {
	parts := strings.Split(target, ".")
	for _, p := range parts {
		if strings.TrimSpace(p) == "" {
			return nil
		}
	}

	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var results []IndexResolution

	if len(parts) >= 2 {
		category := strings.ToLower(strings.Join(parts[:len(parts)-1], "."))
		name := strings.ToLower(parts[len(parts)-1])
		for _, uri := range wi.byCategory[category][name] {
			if fs := wi.files[uri]; fs != nil && fs.IsClass {
				results = append(results, IndexResolution{URI: fs.URI, IsEntry: true, Anchored: fs.HasLayoutAnchor})
			}
		}
	}
	if len(results) == 0 {
		// Bare name, or dotted target degrading to a basename match.
		for _, uri := range wi.byScriptName[strings.ToLower(parts[len(parts)-1])] {
			if fs := wi.files[uri]; fs != nil && fs.IsClass {
				results = append(results, IndexResolution{URI: fs.URI, IsEntry: true, Anchored: fs.HasLayoutAnchor})
			}
		}
	}

	return orderResolutions(results)
}

// CallSitesFor returns every indexed dispatch call site (skipping URIs in
// skipURIs) whose dotted target's last segment equals lastSeg,
// case-insensitively (issue #125). 1-part targets are excluded — they are
// same-file calls by the resolver's scoping rule
// (feature.cross_file_resolution/A14). Linear scan, SearchSymbols-style.
func (wi *WorkspaceIndex) CallSitesFor(lastSeg string, skipURIs map[string]struct{}) []URICallSite {
	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var out []URICallSite
	for uri, fs := range wi.files {
		if _, skip := skipURIs[uri]; skip {
			continue
		}
		for _, site := range fs.CallSites {
			if site.Kind != providers.CallDispatch {
				continue
			}
			parts := strings.Split(site.Raw, ".")
			if len(parts) < 2 {
				continue
			}
			if !strings.EqualFold(parts[len(parts)-1], lastSeg) {
				continue
			}
			out = append(out, URICallSite{URI: uri, Site: site})
		}
	}
	sort.Slice(out, func(i, j int) bool {
		if out[i].URI != out[j].URI {
			return out[i].URI < out[j].URI
		}
		if out[i].Site.Line != out[j].Site.Line {
			return out[i].Site.Line < out[j].Site.Line
		}
		return out[i].Site.StartChar < out[j].Site.StartChar
	})
	return out
}

// CategoryNames returns all known category names (original casing of the
// first file indexed per category), sorted.
func (wi *WorkspaceIndex) CategoryNames() []string {
	wi.mu.RLock()
	defer wi.mu.RUnlock()

	seen := make(map[string]string, len(wi.byCategory))
	for _, fs := range wi.files {
		if fs.Category != "" {
			key := strings.ToLower(fs.Category)
			if _, ok := seen[key]; !ok {
				seen[key] = fs.Category
			}
		}
	}
	names := make([]string, 0, len(seen))
	for _, display := range seen {
		names = append(names, display)
	}
	sort.Strings(names)
	return names
}

// ScriptsInCategory returns the FileSymbols of every script in a category.
func (wi *WorkspaceIndex) ScriptsInCategory(category string) []*FileSymbols {
	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var out []*FileSymbols
	for _, uris := range wi.byCategory[strings.ToLower(category)] {
		for _, uri := range uris {
			if fs := wi.files[uri]; fs != nil {
				out = append(out, fs)
			}
		}
	}
	sort.Slice(out, func(i, j int) bool { return out[i].URI < out[j].URI })
	return out
}

// ScriptsNamed returns the FileSymbols of every file whose script name
// matches, case-insensitively.
func (wi *WorkspaceIndex) ScriptsNamed(name string) []*FileSymbols {
	wi.mu.RLock()
	defer wi.mu.RUnlock()

	var out []*FileSymbols
	for _, uri := range wi.byScriptName[strings.ToLower(name)] {
		if fs := wi.files[uri]; fs != nil {
			out = append(out, fs)
		}
	}
	sort.Slice(out, func(i, j int) bool { return out[i].URI < out[j].URI })
	return out
}

// Files returns the FileSymbols of every indexed file, sorted by URI.
func (wi *WorkspaceIndex) Files() []*FileSymbols {
	wi.mu.RLock()
	defer wi.mu.RUnlock()

	out := make([]*FileSymbols, 0, len(wi.files))
	for _, fs := range wi.files {
		out = append(out, fs)
	}
	sort.Slice(out, func(i, j int) bool { return out[i].URI < out[j].URI })
	return out
}

// AnyFile reports whether is holds for any indexed file. is runs under the
// index's read lock and must not call back into the index.
func (wi *WorkspaceIndex) AnyFile(is func(*FileSymbols) bool) bool {
	wi.mu.RLock()
	defer wi.mu.RUnlock()
	for _, fs := range wi.files {
		if is(fs) {
			return true
		}
	}
	return false
}

// FileSymbolsFor returns the indexed symbols for a URI. The returned value
// is replaced wholesale on re-index, never mutated in place, so it is safe
// to read after the lock is released.
func (wi *WorkspaceIndex) FileSymbolsFor(uri string) (*FileSymbols, bool) {
	uri = canonicalURI(uri)
	wi.mu.RLock()
	defer wi.mu.RUnlock()
	fs, ok := wi.files[uri]
	return fs, ok
}

// entryParameters returns the names and the 1-based line of a file's
// entry :PARAMETERS statement, -1 when it has none. A SQL data source is
// read as one: its comment and directives above the statement are not SSL
// statements (providers.DataSourceEntryParameters).
func entryParameters(uri, content string, p *parser.Parser, ast *parser.Node) ([]string, int) {
	if isDataSourceURI(uri) {
		if names, line, sqlMode := providers.DataSourceEntryParameters(content); sqlMode {
			return names, line
		}
	}
	return p.ExtractTopLevelParameters(ast)
}
