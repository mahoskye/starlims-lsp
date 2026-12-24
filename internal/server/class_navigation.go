package server

// Classes in navigation: what definition, hover, references, document
// highlight and completion follow from a class site (Me:Name(),
// Base:Name(), a member of a variable whose class is settled, the class
// named by :INHERIT and CreateUdObject) and from a class's own
// declarations. Normative behavior: catalog/features/definition.md,
// "Classes", and the entries of the other four features.
//
// The rule for a member is the one `Me:` completion has (class_members.go):
// a step up the classes is taken only when the name resolves to exactly
// one class file, and a class already seen ends the walk. A member followed
// into the wrong class is worse than none (D10).

import (
	"fmt"
	"slices"
	"sort"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/providers"
)

// navFile is what class navigation reads of one file: from the open buffer
// when the client holds the file open, from the workspace index otherwise.
// Ranges are in characters of that text.
type navFile struct {
	uri       string
	display   string // Category.Script, or the script's name
	isClass   bool
	nameRange providers.Range // the name on :CLASS
	inherit   string          // :INHERIT target as written
	includes  []string        // :INCLUDE targets as written
	procs     []navProc
	fields    []providers.ClassFieldDecl
	sites     []providers.ClassSite // member sites, field ones included
}

// navProc is one procedure of a navFile and where its name stands.
type navProc struct {
	providers.WorkspaceProcInfo
	nameRange providers.Range
}

func (f *navFile) proc(name string) *navProc {
	for i := range f.procs {
		if strings.EqualFold(f.procs[i].Name, name) {
			return &f.procs[i]
		}
	}
	return nil
}

func (f *navFile) field(name string) *providers.ClassFieldDecl {
	for i := range f.fields {
		if strings.EqualFold(f.fields[i].Name, name) {
			return &f.fields[i]
		}
	}
	return nil
}

// classNav reads files for one request, each once.
type classNav struct {
	s     *SSLServer
	files map[string]*navFile
}

func (s *SSLServer) classNav() *classNav {
	return &classNav{s: s, files: map[string]*navFile{}}
}

// file returns the navFile of uri, or nil for a file that is neither open
// nor indexed.
func (n *classNav) file(uri string) *navFile {
	if f, ok := n.files[uri]; ok {
		return f
	}
	f := n.read(uri)
	n.files[uri] = f
	return f
}

func (n *classNav) read(uri string) *navFile {
	s := n.s
	if content, open := s.documents.GetDocument(uri); open {
		category, script, _ := deriveScriptIdentity(uriToPath(uri))
		if isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {
			header, _ := providers.SplitDataSourceHeader(content)
			f := &navFile{
				uri:     uri,
				display: scriptDisplayName(&FileSymbols{Category: category, ScriptName: script}),
			}
			if strings.TrimSpace(header) != "" {
				headerTokens := lexer.NewLexer(header).Tokenize()
				f.sites = providers.ExtractClassMemberSites(headerTokens)
			}
			return f
		}
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		f := &navFile{
			uri:      uri,
			display:  scriptDisplayName(&FileSymbols{Category: category, ScriptName: script}),
			includes: providers.ExtractIncludeTargets(cache.Tokens),
			sites:    providers.ExtractClassMemberSites(cache.Tokens),
		}
		_, f.nameRange, f.isClass = providers.ClassStatement(cache.Tokens)
		f.inherit = inheritTarget(f.sites)
		if f.isClass {
			f.fields = providers.ClassFieldDecls(providers.NonInlineProcedures(cache.Tokens, cache.Procedures), providers.NonInlineVariables(cache.Tokens, cache.Variables))
		}
		inline := providers.InlineBodyAt(cache.Tokens)
		for _, p := range cache.Procedures {
			if inline(providers.ProcedureNameRange(cache.Tokens, p).Start) {
				continue
			}
			f.procs = append(f.procs, navProc{
				WorkspaceProcInfo: providers.WorkspaceProcInfo{Name: p.Name, Parameters: p.Parameters, Doc: p.Doc, StartLine: p.StartLine, EndLine: p.EndLine},
				nameRange:         providers.ProcedureNameRange(cache.Tokens, p),
			})
		}
		return f
	}
	if s.workspaceIndex == nil {
		return nil
	}
	fs, ok := s.workspaceIndex.FileSymbolsFor(uri)
	if !ok {
		return nil
	}
	f := &navFile{
		uri:       uri,
		display:   scriptDisplayName(fs),
		isClass:   fs.IsClass,
		nameRange: fs.ClassNameRange,
		inherit:   inheritTarget(fs.ClassSites),
		includes:  fs.IncludeTargets,
		fields:    fs.ClassFields,
		sites:     append(append([]providers.ClassSite(nil), fs.ClassSites...), fs.FieldSites...),
	}
	for _, p := range fs.Procedures {
		f.procs = append(f.procs, navProc{
			WorkspaceProcInfo: providers.WorkspaceProcInfo{Name: p.Name, Parameters: p.Parameters, Doc: p.Doc, StartLine: p.StartLine, EndLine: p.EndLine},
			nameRange:         p.NameRange,
		})
	}
	return f
}

// classes returns the class files a class target names, in the resolver's
// order (feature.cross_file_resolution, class resolution).
func (n *classNav) classes(target string) []string {
	if n.s.workspaceIndex == nil || target == "" {
		return nil
	}
	var uris []string
	for _, r := range n.s.workspaceIndex.ResolveClassTarget(target) {
		uris = append(uris, r.URI)
	}
	return uris
}

// oneClass returns the one class file a class target names, or "" when it
// names none or more than one.
func (n *classNav) oneClass(target string) string {
	if uris := n.classes(target); len(uris) == 1 {
		return uris[0]
	}
	return ""
}

// classSymbolKind says what a classSymbol is.
type classSymbolKind int

const (
	symbolClass classSymbolKind = iota
	symbolMethod
	symbolField
)

// classSymbol is a class, a method or a field that a cursor names.
type classSymbol struct {
	kind classSymbolKind
	// uri is the file that declares it: the class file of a class or a
	// field, and for a method the class file or the included script that
	// holds the procedure.
	uri string
	// name is the method's or field's name as declared; "" for a class.
	name string
	// class is the class in the chain the member was found in: the file
	// uri names, or the class that includes it.
	class string
	// unsure records that a class nearer to the object includes a script
	// that is not in the workspace, or one of several that may have the
	// method: the call may run that one.
	unsure bool
	// others are the further class files an ambiguous class target names.
	others []string
}

// member looks for a method or a field from the class file start upwards:
// in the class, then for a method in the scripts it includes, then in its
// parent, and so on. It returns nil when no class in the chain has it, or
// when the walk cannot go on: a parent that resolves to no class file or
// to more than one, or a class met before. below is the class the walk
// was started from by `Base:`, which counts as met: a class that names
// itself as its parent, or a circle of classes, has no parent to ask.
func (n *classNav) member(start, below, name string, method bool) *classSymbol {
	seen := map[string]bool{below: true}
	unsure := false
	for uri := start; uri != "" && !seen[uri]; {
		seen[uri] = true
		class := n.file(uri)
		if class == nil || !class.isClass {
			return nil
		}
		if method {
			if p := class.proc(name); p != nil {
				return &classSymbol{kind: symbolMethod, uri: uri, name: p.Name, class: uri, unsure: unsure}
			}
			if script, p := n.included(class, name, map[string]bool{uri: true}); p != nil {
				return &classSymbol{kind: symbolMethod, uri: script, name: p.Name, class: uri, unsure: unsure}
			}
			unsure = unsure || n.mayInclude(class, name, map[string]bool{uri: true})
		} else if f := class.field(name); f != nil {
			return &classSymbol{kind: symbolField, uri: uri, name: f.Name, class: uri}
		}
		uri = n.oneClass(class.inherit)
	}
	return nil
}

// included looks for a procedure in the scripts f includes, and in the
// scripts those include: :INCLUDE puts the included script's text into the
// file, so its procedures are procedures of the class. An include is read
// only when it resolves to exactly one file.
func (n *classNav) included(f *navFile, name string, seen map[string]bool) (string, *navProc) {
	if n.s.workspaceIndex == nil {
		return "", nil
	}
	for _, target := range f.includes {
		resolved := n.s.workspaceIndex.ResolveIncludeTarget(target)
		if len(resolved) != 1 || seen[resolved[0].URI] {
			continue
		}
		uri := resolved[0].URI
		seen[uri] = true
		script := n.file(uri)
		if script == nil {
			continue
		}
		if p := script.proc(name); p != nil {
			return uri, p
		}
		if uri, p := n.included(script, name, seen); p != nil {
			return uri, p
		}
	}
	return "", nil
}

// mayInclude reports whether a script f includes, at any level, may have
// the procedure although included did not find it: the include names no
// file of the workspace, or several, one of which has or may have it.
func (n *classNav) mayInclude(f *navFile, name string, seen map[string]bool) bool {
	if n.s.workspaceIndex == nil {
		return len(f.includes) > 0
	}
	for _, target := range f.includes {
		resolved := n.s.workspaceIndex.ResolveIncludeTarget(target)
		if len(resolved) == 0 {
			return true
		}
		for _, r := range resolved {
			if seen[r.URI] {
				continue
			}
			seen[r.URI] = true
			if script := n.file(r.URI); script == nil || script.proc(name) != nil || n.mayInclude(script, name, seen) {
				return true
			}
		}
	}
	return false
}

// resolve returns what a site of the file holder names, or nil: the class
// of a create or an inherit (the first candidate, the others kept), the
// procedure a method site reaches, the field a field site reaches. `Me`
// starts at the class holding the site, `Base` at its parent, a variable
// at the class it was created as.
func (n *classNav) resolve(holder *navFile, site providers.ClassSite) *classSymbol {
	switch site.Kind {
	case providers.ClassInherit:
		// Only a class inherits (feature.call_graph).
		if !holder.isClass {
			return nil
		}
		fallthrough
	case providers.ClassCreate:
		uris := n.classes(site.Raw)
		if len(uris) == 0 {
			return nil
		}
		return &classSymbol{kind: symbolClass, uri: uris[0], class: uris[0], others: uris[1:]}
	}
	var start, below string
	switch {
	case site.Class != "":
		start = n.oneClass(site.Class)
	case !holder.isClass:
		return nil
	case strings.EqualFold(site.Receiver, "Base"):
		start, below = n.oneClass(holder.inherit), holder.uri
	default:
		start = holder.uri
	}
	return n.member(start, below, site.Method, site.Kind == providers.ClassMethod)
}

// symbolAt returns the class symbol the 1-based line and column of the
// open document uri stand on, or nil: what a class site there names, the
// class of the name on :CLASS, and, when declarations is set, the field a
// class file's :DECLARE declares there.
func (n *classNav) symbolAt(uri string, line, column int, declarations bool) *classSymbol {
	f := n.file(uri)
	if f == nil {
		return nil
	}
	if site, ok := providers.ClassSiteAt(f.sites, line, column); ok {
		return n.resolve(f, site)
	}
	if !f.isClass {
		return nil
	}
	if at := f.nameRange; at.End.Character > at.Start.Character && inRange(at, line, column) {
		return &classSymbol{kind: symbolClass, uri: uri, class: uri}
	}
	if declarations {
		for _, field := range f.fields {
			if inRange(field.Range, line, column) {
				return &classSymbol{kind: symbolField, uri: uri, name: field.Name, class: uri}
			}
		}
	}
	return nil
}

// inRange reports whether the 1-based line and column stand in r, its end
// included.
func inRange(r providers.Range, line, column int) bool {
	return r.Start.Line == line-1 && column-1 >= r.Start.Character && column-1 <= r.End.Character
}

// declaration returns where a class symbol is declared: the name on
// :CLASS (of every class file an ambiguous target names), the name on the
// method's :PROCEDURE, the field's name in its :DECLARE.
func (n *classNav) declaration(sym *classSymbol) []providers.Location {
	f := n.file(sym.uri)
	if f == nil {
		return nil
	}
	switch sym.kind {
	case symbolMethod:
		if p := f.proc(sym.name); p != nil {
			return []providers.Location{{URI: sym.uri, Range: p.nameRange}}
		}
	case symbolField:
		if field := f.field(sym.name); field != nil {
			return []providers.Location{{URI: sym.uri, Range: field.Range}}
		}
	case symbolClass:
		locations := []providers.Location{{URI: sym.uri, Range: f.nameRange}}
		for _, other := range sym.others {
			if of := n.file(other); of != nil {
				locations = append(locations, providers.Location{URI: other, Range: of.nameRange})
			}
		}
		return locations
	}
	return nil
}

// hover renders what hover says of a class symbol, or "".
func (n *classNav) hover(sym *classSymbol) string {
	f := n.file(sym.uri)
	if f == nil {
		return ""
	}
	switch sym.kind {
	case symbolMethod:
		p := f.proc(sym.name)
		if p == nil {
			return ""
		}
		origin := fmt.Sprintf("*Method of class `%s`*", f.display)
		if class := n.file(sym.class); sym.class != sym.uri && class != nil {
			origin = fmt.Sprintf("*Procedure of `%s`, included by class `%s`*", f.display, class.display)
		}
		return providers.RenderClassMethodHover(p.WorkspaceProcInfo, origin)
	case symbolField:
		field := f.field(sym.name)
		if field == nil {
			return ""
		}
		// The place go to definition lands on, as an editor counts it.
		at := n.s.outputPositions().rng(sym.uri, field.Range).Start
		return providers.RenderClassFieldHover(field.Name, f.display, int(at.Line)+1, int(at.Character)+1)
	default:
		file := ""
		if n.s.workspaceIndex != nil {
			file = n.s.workspaceIndex.RelativePath(sym.uri)
		}
		return providers.RenderClassHover(f.display, f.inherit, file, len(f.fields), len(f.procs), len(sym.others))
	}
}

// names reports whether a site, by its kind and its text alone, can name
// sym: the cheap test before the site is resolved.
func (sym *classSymbol) names(site providers.ClassSite) bool {
	switch sym.kind {
	case symbolMethod:
		return site.Kind == providers.ClassMethod && strings.EqualFold(site.Method, sym.name)
	case symbolField:
		return site.Kind == providers.ClassField && strings.EqualFold(site.Method, sym.name)
	default:
		return site.Kind == providers.ClassCreate || site.Kind == providers.ClassInherit
	}
}

// reaches reports whether the site of holder resolves to sym. A member
// site has to reach exactly that declaration. A class target that names
// several class files reaches each of them: a list of references is read,
// not written, as with a dispatch target (feature.references).
func (n *classNav) reaches(holder *navFile, site providers.ClassSite, sym *classSymbol) bool {
	got := n.resolve(holder, site)
	if got == nil || got.kind != sym.kind {
		return false
	}
	if sym.kind == symbolClass {
		return got.uri == sym.uri || slices.Contains(got.others, sym.uri)
	}
	return got.uri == sym.uri && strings.EqualFold(got.name, sym.name)
}

// sites returns the sites that reach sym, each at the name it is written
// with: in the file only when it is given, otherwise in every open
// document and every indexed file, in the order of their URIs. A closed
// file is read from the index, an open one from its buffer.
func (n *classNav) sites(sym *classSymbol, only string) []providers.Location {
	var locations []providers.Location
	scan := func(uri string, sites ...[]providers.ClassSite) {
		for _, list := range sites {
			for _, site := range list {
				if len(locations) >= maxCrossFileReferences || !sym.names(site) {
					continue
				}
				if holder := n.file(uri); holder != nil && n.reaches(holder, site, sym) {
					locations = append(locations, providers.Location{URI: uri, Range: site.NameRange()})
				}
			}
		}
	}
	if only != "" {
		if f := n.file(only); f != nil {
			scan(only, f.sites)
		}
		return locations
	}
	open := n.s.documents.OpenURIs()
	uris := make([]string, 0, len(open))
	for uri := range open {
		uris = append(uris, uri)
	}
	sort.Strings(uris)
	for _, uri := range uris {
		if f := n.file(uri); f != nil {
			scan(uri, f.sites)
		}
	}
	if n.s.workspaceIndex != nil {
		for _, fs := range n.s.workspaceIndex.Files() {
			if _, isOpen := open[fs.URI]; !isOpen {
				scan(fs.URI, fs.ClassSites, fs.FieldSites)
			}
		}
	}
	return locations
}

// references returns what references lists for a class symbol; only
// limits the answer to one file, as document highlight asks for it.
//
// A method's are the procedure's: its header, what its own file calls it
// by, the dispatch targets that resolve to it, and the member sites that
// reach it. A field's are what its own file lists from the :DECLARE, and
// the member sites. A class's are the name on :CLASS and the creates and
// inherits that name it.
func (n *classNav) references(sym *classSymbol, includeDeclaration bool, only string) []providers.Location {
	var locations []providers.Location
	inOwnFile := only == "" || only == sym.uri
	switch sym.kind {
	case symbolMethod:
		if only == "" {
			return n.s.crossFileProcedureReferences(sym.uri, sym.name, includeDeclaration)
		}
		if inOwnFile {
			locations = n.s.ownFileReferences(sym, includeDeclaration)
		}
	case symbolField:
		if inOwnFile {
			locations = n.s.ownFileReferences(sym, includeDeclaration)
		}
	case symbolClass:
		if f := n.file(sym.uri); f != nil && includeDeclaration && inOwnFile {
			locations = append(locations, providers.Location{URI: sym.uri, Range: f.nameRange})
		}
	}
	return append(locations, n.sites(sym, only)...)
}

// ownFileReferences is the single-file reference search for a method or a
// field, asked from its declaration in the file that declares it: the
// answer the declaration itself gives.
func (s *SSLServer) ownFileReferences(sym *classSymbol, includeDeclaration bool) []providers.Location {
	content, procs, vars, ok := s.definitionFileSymbols(sym.uri)
	if !ok {
		return nil
	}
	line, column := 0, 0
	if sym.kind == symbolMethod {
		line, column = procedureNamePosition(content, procs, sym.name)
	} else {
		tokens := lexer.NewLexer(content).Tokenize()
		for _, field := range providers.ClassFieldDecls(providers.NonInlineProcedures(tokens, procs), providers.NonInlineVariables(tokens, vars)) {
			if strings.EqualFold(field.Name, sym.name) {
				line, column = field.Range.Start.Line+1, field.Range.Start.Character+1
				break
			}
		}
	}
	if line == 0 {
		return nil
	}
	return providers.FindReferencesWithScope(content, line, column, sym.uri, includeDeclaration, procs, vars)
}

// objectMemberSources returns, in order of precedence, the files whose
// members an object created as the class target has: the class, the
// scripts it includes, then its ancestors, as `Me:` reaches them inside
// the class (classMemberSources). Nothing when the target does not name
// exactly one class file.
func (s *SSLServer) objectMemberSources(target string) []providers.ClassMemberSource {
	uri := s.classNav().oneClass(target)
	if uri == "" {
		return nil
	}
	view, ok := s.classFileViewOf(uri)
	if !ok || !view.isClass {
		return nil
	}
	sources := []providers.ClassMemberSource{{Origin: providers.ClassMemberOfObject, Name: target, Members: view.members}}
	sources = append(sources, s.includedMemberSources(uri, view.includes)...)
	return append(sources, s.inheritedMemberSources(uri, view.inherit)...)
}
