package server

// The ssl/callGraph request: scripts, procedures and data sources joined
// by their DoProc, ExecFunction, RunDS and :INCLUDE calls, resolved the way
// go to definition resolves them, and classes joined to what creates them,
// calls their methods and inherits them. Normative behavior:
// catalog/features/call_graph.md.

import (
	"fmt"
	"slices"
	"sort"
	"strings"

	"starlims-lsp/internal/providers"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// MethodCallGraph is the custom request for the workspace call graph.
const MethodCallGraph = "ssl/callGraph"

// Call graph node kinds.
const (
	GraphScript     = "script"
	GraphProcedure  = "procedure"
	GraphDataSource = "dataSource"
	GraphUnresolved = "unresolved"
)

// Call graph edge kinds.
const (
	EdgeDoProc       = "DoProc"
	EdgeExecFunction = "ExecFunction"
	EdgeRunDS        = "RunDS"
	EdgeInclude      = "Include"
	// Class edges (issue #369): an object created, a method called, a
	// class inherited.
	EdgeCreateUdObject = "CreateUdObject"
	EdgeMethod         = "Method"
	EdgeInherit        = "Inherit"
)

// CallGraphParams are the parameters of an ssl/callGraph request. With no
// textDocument the result is the whole workspace graph; with one, it is
// the part reachable from that document, or from its procedure when
// procedure names one, within depth calls in the given direction.
type CallGraphParams struct {
	TextDocument *TextDocumentIdentifier `json:"textDocument,omitempty"`
	Procedure    string                  `json:"procedure,omitempty"`
	// Depth bounds the calls followed from the scope; omitted, there is
	// no bound. 0 returns the scope's own nodes and the edges among them.
	Depth *int `json:"depth,omitempty"`
	// Direction is "both" (the default), "outgoing" (what the scope
	// calls) or "incoming" (what calls the scope).
	Direction string `json:"direction,omitempty"`
}

// CallGraphResult is the graph. Indexing is true while the workspace index
// is still being built, so targets in files not yet read show unresolved.
type CallGraphResult struct {
	Nodes    []CallGraphNode `json:"nodes"`
	Edges    []CallGraphEdge `json:"edges"`
	Indexing bool            `json:"indexing"`
}

// CallGraphNode is a script, procedure, data source, or a call target
// that resolved to nothing.
type CallGraphNode struct {
	ID   string `json:"id"`
	Kind string `json:"kind"`
	// Name is the procedure's name, the script's Category.Script (its
	// file name without a canonical layout), or an unresolved target as
	// written.
	Name string `json:"name"`
	// Container is the id of a procedure's script.
	Container string `json:"container,omitempty"`
	// Location is the file for a script or data source, and the lines
	// from :PROCEDURE through :ENDPROC for a procedure. Unresolved nodes
	// have none.
	Location *protocol.Location `json:"location,omitempty"`
	// Regions names the comment regions around a procedure, outermost
	// first.
	Regions []string `json:"regions,omitempty"`
	IsClass bool     `json:"isClass,omitempty"`
}

// CallGraphEdge is one call site, or one class site: a CreateUdObject, a
// method call, an :INHERIT.
type CallGraphEdge struct {
	From string `json:"from"`
	To   string `json:"to"`
	Kind string `json:"kind"`
	// Target is the call's target as written: the target string, or
	// receiver:Method for a method call.
	Target string `json:"target"`
	// Location is the target at the call site.
	Location protocol.Location `json:"location"`
	Resolved bool              `json:"resolved"`
	// Ambiguous is set on each edge of a call that resolved to more than
	// one candidate; there is one edge per candidate.
	Ambiguous bool `json:"ambiguous,omitempty"`
}

// graphFile is what the graph needs from one file: from the open buffer
// when the client holds the file open, from the workspace index otherwise.
type graphFile struct {
	uri          string
	name         string
	isClass      bool
	isDataSource bool
	procedures   []graphProcedure
	regions      []providers.RegionInfo
	sites        []providers.CallSite
	classSites   []providers.ClassSite
	mapper       *utf16Mapper
}

type graphProcedure struct {
	name               string
	startLine, endLine int // 1-based
}

// handleCallGraph answers ssl/callGraph.
func (s *SSLServer) handleCallGraph(params *CallGraphParams) (*CallGraphResult, error) {
	switch params.Direction {
	case "", "both", "incoming", "outgoing":
	default:
		return nil, fmt.Errorf("ssl/callGraph invalid direction %q: expected both, incoming, or outgoing", params.Direction)
	}
	if params.Depth != nil && *params.Depth < 0 {
		return nil, fmt.Errorf("ssl/callGraph depth must be non-negative, got %d", *params.Depth)
	}
	// A call resolves as definition resolves it: against the procedures
	// the open buffers have now, not the ones their files had when read.
	s.syncLiveProcedures()
	indexing := s.workspaceIndex != nil && s.workspaceIndex.IsIndexing()
	key := s.graphKey()
	g := s.lastGraph.g
	if indexing || g == nil || s.lastGraph.key != key {
		g = s.buildCallGraph()
		s.lastGraph.key, s.lastGraph.g = "", nil
		if !indexing {
			s.lastGraph.key, s.lastGraph.g = key, g
		}
	}

	result := &CallGraphResult{
		Nodes:    g.nodes,
		Edges:    g.edges,
		Indexing: indexing,
	}
	if params.TextDocument != nil {
		uri := canonicalURI(params.TextDocument.URI)
		var seeds []string
		if params.Procedure != "" {
			seeds = []string{procedureID(uri, params.Procedure)}
		} else {
			seeds = append(seeds, uri)
			for _, n := range g.nodes {
				if n.Container == uri {
					seeds = append(seeds, n.ID)
				}
			}
		}
		result.Nodes, result.Edges = g.reachable(seeds, params.Depth, params.Direction, params.Procedure == "")
	}
	if result.Nodes == nil {
		result.Nodes = []CallGraphNode{}
	}
	if result.Edges == nil {
		result.Edges = []CallGraphEdge{}
	}
	return result, nil
}

// buildCallGraph reads every indexed or open file into a graph.
func (s *SSLServer) buildCallGraph() *callGraph {
	g := &callGraph{s: s, byID: map[string]int{}, files: map[string]*graphFile{}}
	files := s.graphFiles()
	for i := range files {
		g.files[files[i].uri] = &files[i]
		g.addFile(files[i])
	}
	for _, f := range files {
		g.addCalls(f)
		g.addClassSites(f)
	}
	return g
}

// graphKey names the state a call graph is built from: the count of
// workspace changes and each open document's version. While it stays the
// same, so does the graph, and a request takes the one built last; the
// whole graph of 6,000 files took 1.6 s to build for each request.
func (s *SSLServer) graphKey() string {
	uris := s.documents.URIs()
	sort.Strings(uris)
	var b strings.Builder
	fmt.Fprintf(&b, "%d", s.inputsEpoch.Load())
	for _, uri := range uris {
		fmt.Fprintf(&b, "\n%s %d", uri, s.documentVersion[uri])
	}
	return b.String()
}

// graphFiles returns every indexed or open file, sorted by URI.
func (s *SSLServer) graphFiles() []graphFile {
	var files []graphFile
	open := map[string]bool{}
	for _, uri := range s.documents.URIs() {
		open[uri] = true
		files = append(files, s.openGraphFile(uri))
	}
	if s.workspaceIndex != nil {
		for _, fs := range s.workspaceIndex.Files() {
			if !open[fs.URI] {
				files = append(files, s.indexedGraphFile(fs))
			}
		}
	}
	sort.Slice(files, func(i, j int) bool { return files[i].uri < files[j].uri })
	return files
}

func (s *SSLServer) openGraphFile(uri string) graphFile {
	content, _ := s.documents.GetDocument(uri)
	category, script, _ := deriveScriptIdentity(uriToPath(uri))
	isDS := isDataSourceURI(uri)
	if isDS && providers.IsSQLModeDataSource(content) {
		return graphFile{
			uri:          uri,
			name:         scriptDisplayName(&FileSymbols{Category: category, ScriptName: script}),
			isDataSource: true,
			mapper:       s.mapperFor(uri, content),
		}
	}
	cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
	f := graphFile{
		uri:          uri,
		name:         scriptDisplayName(&FileSymbols{Category: category, ScriptName: script}),
		isClass:      providers.IsClassFile(cache.Tokens),
		isDataSource: isDS,
		regions:      providers.ExtractRegions(cache.Tokens),
		sites:        providers.ExtractCallSites(cache.Tokens),
		classSites:   providers.ExtractClassSites(cache.Tokens),
		mapper:       s.mapperFor(uri, content),
	}
	inline := providers.InlineBodyAt(cache.Tokens)
	for _, p := range cache.Procedures {
		if !inline(providers.ProcedureNameRange(cache.Tokens, p).Start) {
			f.procedures = append(f.procedures, graphProcedure{name: p.Name, startLine: p.StartLine, endLine: p.EndLine})
		}
	}
	return f
}

func (s *SSLServer) indexedGraphFile(fs *FileSymbols) graphFile {
	f := graphFile{
		uri:          fs.URI,
		name:         scriptDisplayName(fs),
		isClass:      fs.IsClass,
		isDataSource: fs.IsDataSource,
		regions:      fs.Regions,
		classSites:   fs.ClassSites,
	}
	if fs.HasAstral || s.documents.HasMark(fs.URI) || s.markOnDisk(fs.URI) {
		f.mapper = s.mapperFor(fs.URI, s.documentText(fs.URI))
	}
	for _, p := range fs.Procedures {
		f.procedures = append(f.procedures, graphProcedure{name: p.Name, startLine: p.StartLine, endLine: p.EndLine})
	}
	for _, site := range fs.CallSites {
		f.sites = append(f.sites, providers.CallSite{
			Kind:     site.Kind,
			Raw:      site.Raw,
			IsDoProc: site.IsDoProc,
			Range: providers.Range{
				Start: providers.Position{Line: site.Line, Character: site.StartChar},
				End:   providers.Position{Line: site.Line, Character: site.EndChar},
			},
		})
	}
	return f
}

// procedureID is the node id of the procedure name in the file uri.
func procedureID(uri, name string) string {
	return uri + "#" + strings.ToLower(name)
}

// unresolvedIDPrefix starts the id of a node for a target that resolved to
// nothing.
const unresolvedIDPrefix = "unresolved:"

type callGraph struct {
	s     *SSLServer
	nodes []CallGraphNode
	edges []CallGraphEdge
	byID  map[string]int // node id -> index in nodes
	files map[string]*graphFile
	// includes is certainIncludes by file, as graphIncluded asks for it.
	includes map[string][]string
}

func (g *callGraph) add(n CallGraphNode) {
	if _, ok := g.byID[n.ID]; ok {
		return
	}
	g.byID[n.ID] = len(g.nodes)
	g.nodes = append(g.nodes, n)
}

// addFile adds the file's node and one node per procedure.
func (g *callGraph) addFile(f graphFile) {
	kind := GraphScript
	if f.isDataSource {
		kind = GraphDataSource
	}
	g.add(CallGraphNode{
		ID:       f.uri,
		Kind:     kind,
		Name:     f.name,
		Location: &protocol.Location{URI: f.uri, Range: f.mapper.rng(providers.Range{})},
		IsClass:  f.isClass,
	})
	for _, p := range f.procedures {
		g.add(CallGraphNode{
			ID:        procedureID(f.uri, p.name),
			Kind:      GraphProcedure,
			Name:      p.name,
			Container: f.uri,
			Location:  f.procedureLocation(p.startLine, p.endLine),
			Regions:   regionPath(f.regions, p.startLine),
		})
	}
}

// procedureLocation covers the lines from :PROCEDURE through :ENDPROC
// (1-based), ending at the start of the line after.
func (f graphFile) procedureLocation(startLine, endLine int) *protocol.Location {
	return &protocol.Location{URI: f.uri, Range: f.mapper.rng(providers.Range{
		Start: providers.Position{Line: startLine - 1},
		End:   providers.Position{Line: endLine},
	})}
}

// regionPath names the regions that hold the 1-based line, outermost
// first.
func regionPath(regions []providers.RegionInfo, line int) []string {
	var around []providers.RegionInfo
	for _, r := range regions {
		if r.StartLine <= line && line <= r.EndLine {
			around = append(around, r)
		}
	}
	slices.SortStableFunc(around, func(a, b providers.RegionInfo) int {
		if a.StartLine != b.StartLine {
			return a.StartLine - b.StartLine
		}
		return b.EndLine - a.EndLine
	})
	var names []string
	for _, r := range around {
		names = append(names, r.Name)
	}
	return names
}

// holder is the node a site of f on the 0-based line starts from: the
// procedure holding it, or the file for code outside every procedure.
func holder(f graphFile, line int) string {
	for _, p := range f.procedures {
		if p.startLine <= line+1 && line+1 <= p.endLine {
			return procedureID(f.uri, p.name)
		}
	}
	return f.uri
}

// addCalls adds one edge per call site of f and resolution candidate.
func (g *callGraph) addCalls(f graphFile) {
	for _, site := range f.sites {
		edge := CallGraphEdge{
			From:     holder(f, site.Range.Start.Line),
			Kind:     edgeKind(site),
			Target:   site.Raw,
			Location: protocol.Location{URI: f.uri, Range: f.mapper.rng(site.Range)},
		}
		targets := g.resolve(f, site)
		if len(targets) == 0 {
			edge.To = g.unresolved(f, site)
			g.edges = append(g.edges, edge)
			continue
		}
		for _, to := range targets {
			e := edge
			e.To, e.Resolved, e.Ambiguous = to, true, len(targets) > 1
			g.edges = append(g.edges, e)
		}
	}
}

// addClassSites adds the class edges of f: one per CreateUdObject and
// :INHERIT and candidate class, and one per method call and method found.
func (g *callGraph) addClassSites(f graphFile) {
	for _, site := range f.classSites {
		edge := CallGraphEdge{
			From:     holder(f, site.Range.Start.Line),
			Target:   site.Raw,
			Location: protocol.Location{URI: f.uri, Range: f.mapper.rng(site.Range)},
		}
		var targets []string
		switch site.Kind {
		case providers.ClassCreate:
			edge.Kind = EdgeCreateUdObject
			targets = g.classes(site.Raw)
		case providers.ClassInherit:
			// Only a class inherits; the edge joins the two files.
			if !f.isClass {
				continue
			}
			edge.Kind, edge.From = EdgeInherit, f.uri
			targets = g.classes(site.Raw)
		case providers.ClassMethod:
			edge.Kind = EdgeMethod
			targets = g.methods(f, site)
			// A method the class and its ancestors do not declare may be
			// one every object has (AddProperty, IsMethod); it is no edge.
			if len(targets) == 0 {
				continue
			}
		}
		if len(targets) == 0 {
			id := "unresolved:class:" + strings.ToLower(site.Raw)
			g.add(CallGraphNode{ID: id, Kind: GraphUnresolved, Name: site.Raw})
			edge.To = id
			g.edges = append(g.edges, edge)
			continue
		}
		for _, to := range targets {
			e := edge
			e.To, e.Resolved, e.Ambiguous = to, true, len(targets) > 1
			g.edges = append(g.edges, e)
		}
	}
}

// classes returns the file ids of the class files a class target names as
// written: one of the name in another category is not it (A27).
func (g *callGraph) classes(target string) []string {
	if g.s.workspaceIndex == nil {
		return nil
	}
	var ids []string
	for _, r := range g.s.workspaceIndex.resolveClass(target, true) {
		if _, ok := g.files[r.URI]; ok && !slices.Contains(ids, r.URI) {
			ids = append(ids, r.URI)
		}
	}
	return ids
}

// parents returns the classes the class file uri inherits.
func (g *callGraph) parents(uri string) []string {
	f := g.files[uri]
	if f == nil || !f.isClass {
		return nil
	}
	for _, site := range f.classSites {
		if site.Kind == providers.ClassInherit {
			return g.classes(site.Raw)
		}
	}
	return nil
}

// methods returns the procedure ids a method call lands on: the method of
// the receiver's class, or of the nearest ancestor that declares it. Me
// starts at the class holding the call, Base at its parent, a variable at
// the class it was created as.
func (g *callGraph) methods(f graphFile, site providers.ClassSite) []string {
	var start []string
	switch {
	case site.Class != "":
		start = g.classes(site.Class)
	case !f.isClass:
		return nil
	case strings.EqualFold(site.Receiver, "Base"):
		start = g.parents(f.uri)
	default:
		start = []string{f.uri}
	}
	var ids []string
	seen := map[string]bool{}
	if site.Class == "" && strings.EqualFold(site.Receiver, "Base") {
		// Base:Method() must never resolve back to the calling class's own
		// method, even in a self-inheriting or cyclic inheritance chain (A16).
		seen[f.uri] = true
	}
	var find func(uri string)
	find = func(uri string) {
		if seen[uri] {
			return
		}
		seen[uri] = true
		class := g.files[uri]
		if class == nil || !class.isClass {
			return
		}
		for _, p := range class.procedures {
			if strings.EqualFold(p.name, site.Method) {
				if id := procedureID(uri, p.name); !slices.Contains(ids, id) {
					ids = append(ids, id)
				}
				return
			}
		}
		for _, parent := range g.parents(uri) {
			find(parent)
		}
	}
	for _, uri := range start {
		find(uri)
	}
	return ids
}

func edgeKind(site providers.CallSite) string {
	switch {
	case site.Kind == providers.CallDataSource:
		return EdgeRunDS
	case site.Kind == providers.CallInclude:
		return EdgeInclude
	case site.IsDoProc:
		return EdgeDoProc
	default:
		return EdgeExecFunction
	}
}

// resolve returns the node ids a call site resolves to: a 1-part DoProc
// target is a procedure of the same file, or of a script it includes (a
// 1-part ExecFunction name is a script's, which the server cannot place),
// anything else goes through the workspace index, which here answers only
// with what the target names as written: an edge to a file found by its last
// name alone is a call that does not exist (A27).
func (g *callGraph) resolve(f graphFile, site providers.CallSite) []string {
	if site.Kind == providers.CallDispatch && !strings.Contains(site.Raw, ".") {
		if !site.IsDoProc {
			return nil
		}
		for _, p := range f.procedures {
			if strings.EqualFold(p.name, site.Raw) {
				return []string{procedureID(f.uri, p.name)}
			}
		}
		return g.graphIncluded(f, site.Raw)
	}
	wi := g.s.workspaceIndex
	if wi == nil {
		if site.Kind == providers.CallDispatch && site.IsDoProc {
			for _, p := range f.procedures {
				if strings.EqualFold(p.name, site.Raw) {
					return []string{procedureID(f.uri, p.name)}
				}
			}
		}
		return nil
	}
	var resolutions []IndexResolution
	switch site.Kind {
	case providers.CallDispatch:
		resolutions = wi.resolveDispatch(site.Raw, true)
	case providers.CallDataSource:
		resolutions = wi.resolveDataSource(site.Raw, true)
	case providers.CallInclude:
		resolutions = wi.resolveInclude(site.Raw, true)
	}
	// The index read each file from disk. A procedure an open buffer no
	// longer has is dropped here, as it is for definition, so the call is
	// drawn unresolved and not to a node the text does not hold (A21).
	resolutions = (liveResolver{g.s}).overlayResolutions(resolutions)
	var ids []string
	for _, r := range resolutions {
		id := r.URI
		if !r.IsEntry {
			id = procedureID(r.URI, r.ProcName)
			// A node for it is there already, from the buffer or the
			// index; this is for a file the graph holds no file for.
			g.add(CallGraphNode{
				ID:        id,
				Kind:      GraphProcedure,
				Name:      r.ProcName,
				Container: r.URI,
				Location:  graphFile{uri: r.URI, mapper: g.s.mapperFor(r.URI, "")}.procedureLocation(r.Line+1, r.Line+1),
			})
		}
		if !slices.Contains(ids, id) {
			ids = append(ids, id)
		}
	}
	if len(ids) == 0 && site.Kind == providers.CallDispatch && site.IsDoProc {
		for _, p := range f.procedures {
			if strings.EqualFold(p.name, site.Raw) {
				return []string{procedureID(f.uri, p.name)}
			}
		}
	}
	return ids
}

// unresolved returns the id of the node for a target that resolved to
// nothing, adding it on first use. A missing same-file procedure is
// missing from that file only; any other target is one node however many
// files call it.
func (g *callGraph) unresolved(f graphFile, site providers.CallSite) string {
	var id string
	switch {
	case site.Kind == providers.CallDispatch && site.IsDoProc && !strings.Contains(site.Raw, "."):
		id = unresolvedIDPrefix + procedureID(f.uri, site.Raw)
	case site.Kind == providers.CallDispatch:
		id = "unresolved:dispatch:" + strings.ToLower(site.Raw)
	case site.Kind == providers.CallDataSource:
		id = "unresolved:dataSource:" + strings.ToLower(site.Raw)
	default:
		id = "unresolved:include:" + strings.ToLower(site.Raw)
	}
	g.add(CallGraphNode{ID: id, Kind: GraphUnresolved, Name: site.Raw})
	return id
}

// reachable returns the nodes reached from seeds within depth edges in
// direction (nil depth: no bound), plus the script of each procedure
// reached, and the edges between reached nodes. When includeFileEdges is
// true (document-scoped queries with no procedure filter), container file
// nodes count as reached before edge filtering so file-level edges such as
// :INCLUDE and :INHERIT between two returned file nodes are included.
func (g *callGraph) reachable(seeds []string, depth *int, direction string, includeFileEdges bool) ([]CallGraphNode, []CallGraphEdge) {
	outgoing := direction != "incoming"
	incoming := direction != "outgoing"
	next := map[string][]string{}
	for _, e := range g.edges {
		if outgoing {
			next[e.From] = append(next[e.From], e.To)
		}
		if incoming {
			next[e.To] = append(next[e.To], e.From)
		}
	}

	reached := map[string]bool{}
	var frontier []string
	for _, id := range seeds {
		if _, ok := g.byID[id]; ok && !reached[id] {
			reached[id] = true
			frontier = append(frontier, id)
		}
	}
	for hop := 0; len(frontier) > 0 && (depth == nil || hop < *depth); hop++ {
		var later []string
		for _, id := range frontier {
			for _, to := range next[id] {
				if !reached[to] {
					reached[to] = true
					later = append(later, to)
				}
			}
		}
		frontier = later
	}

	addContainers := func() {
		var containers []string
		for id := range reached {
			if c := g.nodes[g.byID[id]].Container; c != "" {
				containers = append(containers, c)
			}
		}
		for _, c := range containers {
			reached[c] = true
		}
	}
	if includeFileEdges {
		addContainers()
	}

	var edges []CallGraphEdge
	for _, e := range g.edges {
		if reached[e.From] && reached[e.To] {
			edges = append(edges, e)
		}
	}
	if !includeFileEdges {
		addContainers()
	}
	var nodes []CallGraphNode
	for _, n := range g.nodes {
		if reached[n.ID] {
			nodes = append(nodes, n)
		}
	}
	return nodes, edges
}
