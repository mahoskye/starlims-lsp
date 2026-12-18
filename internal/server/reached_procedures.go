package server

import (
	"path/filepath"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/providers"
)

// What a document reaches in other files, for the rules that report a call
// to something that is not there (diag.unknown_method,
// diag.unknown_procedure). Every answer here errs to the side of silence:
// a name is added when it may be reachable, and a step that cannot be
// read makes the whole answer incomplete, on which the rules say nothing.

// fileProcedures is what these rules read of one file: from the open
// buffer when there is one, from the index otherwise.
type fileProcedures struct {
	isClass    bool
	procedures []string
	includes   []string // :INCLUDE targets as written
	inherit    string   // :INHERIT target as written; "" for none
}

func (s *SSLServer) fileProceduresOf(uri string) (fileProcedures, bool) {
	if _, open := s.documents.OpenURIs()[uri]; open {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		f := fileProcedures{
			isClass:  isClassFileFromTokens(cache.Tokens),
			includes: providers.ExtractIncludeTargets(cache.Tokens),
			inherit:  inheritTarget(providers.ExtractClassSites(cache.Tokens)),
		}
		for _, p := range cache.Procedures {
			f.procedures = append(f.procedures, p.Name)
		}
		return f, true
	}
	if s.workspaceIndex == nil {
		return fileProcedures{}, false
	}
	fs, ok := s.workspaceIndex.FileSymbolsFor(uri)
	if !ok {
		return fileProcedures{}, false
	}
	f := fileProcedures{isClass: fs.IsClass, includes: fs.IncludeTargets, inherit: inheritTarget(fs.ClassSites)}
	for _, p := range fs.Procedures {
		f.procedures = append(f.procedures, p.Name)
	}
	return f, true
}

// inNamedCategory returns resolved when every file in it is where the
// dotted target says: in the category it names, or, for a file outside
// the canonical layout, in a folder of that name. The index also finds a
// file by its name alone, in any category, which serves navigation; for
// a rule that says a file lacks something, a file of the name elsewhere
// is not the file the target names, and the one it names may be on the
// server and not in the workspace. A bare name has no category to hold
// it to, and gets nil.
func (s *SSLServer) inNamedCategory(target string, resolved []IndexResolution) []IndexResolution {
	parts := strings.Split(target, ".")
	if len(parts) < 2 {
		return nil
	}
	category := strings.Join(parts[:len(parts)-1], ".")
	for _, r := range resolved {
		fs, ok := s.workspaceIndex.FileSymbolsFor(r.URI)
		if !ok {
			return nil
		}
		named := strings.EqualFold(fs.Category, category)
		if !fs.HasLayoutAnchor {
			named = len(parts) == 2 && strings.EqualFold(fs.ParentFolder, category)
		}
		if !named {
			return nil
		}
	}
	return resolved
}

// includedProcedures returns the procedures of every script the targets
// include, and of what those include in turn, and whether each target was
// read. Where a target names more than one file, all of them count.
func (s *SSLServer) includedProcedures(targets []string, seen map[string]bool) (names []string, complete bool) {
	complete = true
	for _, target := range targets {
		resolved := s.inNamedCategory(target, s.workspaceIndex.ResolveIncludeTarget(target))
		if len(resolved) == 0 {
			complete = false
		}
		for _, res := range resolved {
			if seen[res.URI] {
				continue
			}
			seen[res.URI] = true
			f, ok := s.fileProceduresOf(res.URI)
			if !ok {
				complete = false
				continue
			}
			names = append(names, f.procedures...)
			more, all := s.includedProcedures(f.includes, seen)
			names = append(names, more...)
			complete = complete && all
		}
	}
	return names, complete
}

// inheritedProcedures returns the methods of the class named target and
// of every class above it, with what each of them includes. A step is
// taken only when the name resolves to exactly one class file; anything
// else, a loop included, leaves the answer incomplete.
func (s *SSLServer) inheritedProcedures(target string, seen map[string]bool) (names []string, complete bool) {
	for target != "" {
		resolved := s.inNamedCategory(target, s.workspaceIndex.ResolveClassTarget(target))
		if len(resolved) != 1 || seen[resolved[0].URI] {
			return names, false
		}
		seen[resolved[0].URI] = true
		f, ok := s.fileProceduresOf(resolved[0].URI)
		if !ok || !f.isClass {
			return names, false
		}
		names = append(names, f.procedures...)
		included, all := s.includedProcedures(f.includes, map[string]bool{resolved[0].URI: true})
		names = append(names, included...)
		if !all {
			return names, false
		}
		target = f.inherit
	}
	return names, true
}

// reachedProcedures returns what the document reaches through its own
// `:INCLUDE` and `:INHERIT` statements, or nil when it has neither: the
// rule then needs nothing from the workspace.
func (s *SSLServer) reachedProcedures(uri string, tokens []lexer.Token) *providers.ReachedProcedures {
	includes := providers.ExtractIncludeTargets(tokens)
	parent := inheritTarget(providers.ExtractClassSites(tokens))
	if len(includes) == 0 && parent == "" {
		return nil
	}
	reached := &providers.ReachedProcedures{}
	// A document outside the workspace folders is not read with them:
	// what it includes and inherits may be anywhere.
	if s.workspaceIndex == nil || s.workspaceIndex.IsIndexing() || !s.workspaceIndex.Indexable(uri) {
		return reached
	}
	var all bool
	reached.Included, reached.Complete = s.includedProcedures(includes, map[string]bool{uri: true})
	reached.Inherited, all = s.inheritedProcedures(parent, map[string]bool{uri: true})
	reached.Complete = reached.Complete && all
	return reached
}

// workspaceCalls returns what the workspace says of the document's calls:
// nothing when there is no workspace to ask or it is still being read.
// Only what the rule would report is in the answer, which is compared to
// tell whether a change elsewhere concerns the document (workspaceInputs):
// a document with no such call is concerned by none.
func (s *SSLServer) workspaceCalls(uri string, tokens []lexer.Token) providers.WorkspaceCalls {
	var calls providers.WorkspaceCalls
	if s.workspaceIndex == nil || s.workspaceIndex.IsIndexing() || !s.workspaceIndex.Indexable(uri) {
		return calls
	}

	local := false
	for _, site := range providers.ExtractCallSites(tokens) {
		if site.Kind != providers.CallDispatch {
			continue
		}
		if !strings.Contains(site.Raw, ".") {
			local = local || site.IsDoProc
		} else if s.scriptLacksProcedure(site.Raw) {
			calls.MissingProcedures = append(calls.MissingProcedures, site.Raw)
		}
	}
	if local && !isClassFileFromTokens(tokens) {
		calls.Standalone = !s.namedByAnInclude(uri)
	}

	// The methods of each class the document creates, read once. A class
	// that was not read whole is not judged.
	type classMethods struct {
		names    []string
		complete bool
	}
	classes := map[string]classMethods{}
	for _, site := range providers.ExtractClassSites(tokens) {
		if site.Kind != providers.ClassMethod || site.Class == "" {
			continue
		}
		key := strings.ToLower(site.Class)
		class, read := classes[key]
		if !read {
			class.names, class.complete = s.inheritedProcedures(site.Class, map[string]bool{})
			classes[key] = class
		}
		if !class.complete {
			continue
		}
		has := false
		for _, name := range class.names {
			has = has || strings.EqualFold(name, site.Method)
		}
		if !has {
			calls.MissingMethods = append(calls.MissingMethods, site.Class+":"+site.Method)
		}
	}
	return calls
}

// namedByAnInclude reports whether an `:INCLUDE` anywhere in the workspace
// may name the script at uri: its last part is the script's name. Such a
// script runs as part of the one that includes it.
func (s *SSLServer) namedByAnInclude(uri string) bool {
	name := scriptNameOf(uri)
	named := func(targets []string) bool {
		for _, target := range targets {
			if last := target[strings.LastIndexByte(target, '.')+1:]; strings.EqualFold(last, name) {
				return true
			}
		}
		return false
	}
	open := s.documents.OpenURIs()
	for other := range open {
		if other != uri && named(providers.ExtractIncludeTargets(s.documents.ParseDocument(other, s.documentVersion[other]).Tokens)) {
			return true
		}
	}
	return s.workspaceIndex.AnyFile(func(fs *FileSymbols) bool {
		_, isOpen := open[fs.URI]
		return !isOpen && fs.URI != uri && named(fs.IncludeTargets)
	})
}

// scriptNameOf is the script name of the file at uri: its base name
// without the extension (`.ssl.txt` and `.ds.txt` have two).
func scriptNameOf(uri string) string {
	base := filepath.Base(uriToPath(uri))
	base = strings.TrimSuffix(base, filepath.Ext(base))
	if ext := strings.ToLower(filepath.Ext(base)); ext == ".ssl" || ext == ".ds" {
		base = strings.TrimSuffix(base, filepath.Ext(base))
	}
	return base
}

// scriptLacksProcedure reports whether target, `Category.Script.Name` with
// three parts or more, names a script that is in the workspace and has no
// procedure Name. Only the category reading counts, and every script it
// names has to lack the procedure: a script found by its name alone may be
// another one. A script that includes others is not judged, nor is a class
// file, which execfunction_class_target reports.
func (s *SSLServer) scriptLacksProcedure(target string) bool {
	parts := strings.Split(target, ".")
	if len(parts) < 3 {
		return false
	}
	for _, part := range parts {
		if strings.TrimSpace(part) == "" {
			return false
		}
	}
	category, script, procedure := strings.Join(parts[:len(parts)-2], "."), parts[len(parts)-2], parts[len(parts)-1]
	found := false
	for _, fs := range s.workspaceIndex.ScriptsInCategory(category) {
		if fs.IsDataSource || !strings.EqualFold(fs.ScriptName, script) {
			continue
		}
		f, ok := s.fileProceduresOf(fs.URI)
		if !ok || f.isClass || len(f.includes) > 0 {
			return false
		}
		for _, name := range f.procedures {
			if strings.EqualFold(name, procedure) {
				return false
			}
		}
		found = true
	}
	return found
}
