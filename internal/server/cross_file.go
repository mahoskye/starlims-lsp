package server

import (
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"
)

// liveResolver implements providers.WorkspaceResolver on top of the
// workspace index, overlaying positions from open documents so unsaved
// edits never produce stale jump targets
// (spec feature.cross_file_resolution/A12). Nil-index-safe: without a
// workspace index (no workspace root), every resolution is empty.
type liveResolver struct {
	s *SSLServer
}

// syncLiveProcedures gives the index the procedures that open documents
// have and their files on disk do not (WorkspaceIndex.SyncLiveProcedures).
// The requests that resolve procedures across files call it first.
func (s *SSLServer) syncLiveProcedures() {
	if s.workspaceIndex == nil {
		return
	}
	for uri := range s.documents.OpenURIs() {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		var class liveClass
		class.name, class.nameRange, class.isClass = providers.ClassStatement(cache.Tokens)
		class.includes = providers.ExtractIncludeTargets(cache.Tokens)
		class.tokens = cache.Tokens
		s.workspaceIndex.SyncLiveProcedures(uri, providers.NonInlineProcedures(cache.Tokens, cache.Procedures), class)
	}
}

func (r liveResolver) ResolveDispatch(target string) []providers.ResolvedTarget {
	if r.s.workspaceIndex == nil {
		return nil
	}
	return r.overlay(r.s.workspaceIndex.ResolveDispatchTarget(target))
}

func (r liveResolver) ResolveInclude(target string) []providers.ResolvedTarget {
	if r.s.workspaceIndex == nil {
		return nil
	}
	return r.overlay(r.s.workspaceIndex.ResolveIncludeTarget(target))
}

func (r liveResolver) ResolveDataSource(target string) []providers.ResolvedTarget {
	if r.s.workspaceIndex == nil {
		return nil
	}
	return r.overlay(r.s.workspaceIndex.ResolveDataSourceTarget(target))
}

// classFileDispatchTargets pre-resolves the document's ExecFunction
// dispatch targets against the workspace index and returns those that
// resolve to class files only (diag.execfunction_class_target, issue
// #143). The verdicts feed DiagnosticOptions so the check runs inside
// diagnostic collection, where suppression and overrides apply.
func (r liveResolver) classFileDispatchTargets(tokens []lexer.Token) []string {
	if r.s.workspaceIndex == nil {
		return nil
	}
	var out []string
	seen := make(map[string]bool)
	for _, site := range providers.ExtractCallSites(tokens) {
		if site.Kind != providers.CallDispatch || site.IsDoProc {
			continue
		}
		key := strings.ToLower(site.Raw)
		if seen[key] {
			continue
		}
		seen[key] = true
		if r.s.workspaceIndex.DispatchResolvesToClassOnly(site.Raw) {
			out = append(out, site.Raw)
		}
	}
	return out
}

// overlayResolutions applies the open-document overlay to raw index
// resolutions, keeping ProcName/IsEntry intact (issue #125): positions are
// re-derived from the live parse cache for open URIs, and procedures
// deleted in unsaved edits are dropped (truthful null). The site→definition
// matcher consumes these directly — the ResolvedTarget conversion below
// would lose the fields it matches on.
func (r liveResolver) overlayResolutions(resolutions []IndexResolution) []IndexResolution {
	if len(resolutions) == 0 {
		return nil
	}
	out := make([]IndexResolution, 0, len(resolutions))
	for _, res := range resolutions {
		if r.s.documents.IsOpen(res.URI) {
			cache := r.s.documents.ParseDocument(res.URI, r.s.documentVersion[res.URI])
			if res.IsEntry {
				content, _ := r.s.documents.GetDocument(res.URI)
				_, line := entryParameters(res.URI, content, parser.NewParser(cache.Tokens))
				if line > 0 {
					res.Line = line - 1
				} else {
					res.Line = 0
				}
				res.Range = lineStartRange(res.Line)
			} else {
				found := false
				for _, proc := range providers.NonInlineProcedures(cache.Tokens, cache.Procedures) {
					if strings.EqualFold(proc.Name, res.ProcName) {
						res.Line = proc.StartLine - 1
						res.Range = providers.ProcedureNameRange(cache.Tokens, proc)
						found = true
						break
					}
				}
				// The live buffer no longer contains the procedure — the
				// index is stale against unsaved edits. Truthful null for
				// this candidate.
				if !found {
					continue
				}
			}
		}
		out = append(out, res)
	}
	return out
}

// overlay converts index resolutions to provider targets, re-deriving
// positions from the live document cache for URIs that are currently open.
func (r liveResolver) overlay(resolutions []IndexResolution) []providers.ResolvedTarget {
	overlaid := r.overlayResolutions(resolutions)
	if len(overlaid) == 0 {
		return nil
	}
	out := make([]providers.ResolvedTarget, 0, len(overlaid))
	for _, res := range overlaid {
		kind := providers.ResolvedScriptEntry
		if !res.IsEntry {
			kind = providers.ResolvedProcedure
		}
		out = append(out, providers.ResolvedTarget{URI: res.URI, Range: res.Range, Kind: kind})
	}
	return out
}

// resolutionsTargetDefinition reports whether the definition (defURI,
// procName) is among the candidate resolutions (matched) and is the only
// candidate (unambiguous). An empty procName matches the script entry.
func resolutionsTargetDefinition(res []IndexResolution, defURI, procName string) (matched, unambiguous bool) {
	for _, cand := range res {
		if cand.URI != defURI {
			continue
		}
		if procName == "" {
			if cand.IsEntry {
				matched = true
			}
		} else if strings.EqualFold(cand.ProcName, procName) {
			matched = true
		}
	}
	return matched, matched && len(res) == 1
}

// siteTargetsDefinition resolves a dispatch-site target string through the
// open-document overlay and reports whether the definition (defURI,
// procName) is among its candidates (matched) and is its only candidate
// (unambiguous). References include matched-but-ambiguous sites (D2).
func (r liveResolver) siteTargetsDefinition(raw, defURI, procName string) (matched, unambiguous bool) {
	if r.s.workspaceIndex == nil {
		return false, false
	}
	return resolutionsTargetDefinition(
		r.overlayResolutions(r.s.workspaceIndex.ResolveDispatchTarget(raw)), defURI, procName)
}

// siteUnambiguousForWrite is rename's stricter D1 gate (v0.14.0 review
// F4): the site must resolve to the single definition under BOTH the
// live-buffer overlay and the raw disk/index view. The overlay's
// truthful-null drop is right for read features, but an UNSAVED buffer
// that deletes a competing procedure must not make a write to disk look
// unambiguous — the buffer may never be saved.
func (r liveResolver) siteUnambiguousForWrite(raw, defURI, procName string) bool {
	if r.s.workspaceIndex == nil {
		return false
	}
	res := r.s.workspaceIndex.ResolveDispatchTarget(raw)
	if _, diskOK := resolutionsTargetDefinition(res, defURI, procName); !diskOK {
		return false
	}
	if !r.inTargetCategory(raw, defURI) {
		return false
	}
	_, liveOK := resolutionsTargetDefinition(r.overlayResolutions(res), defURI, procName)
	return liveOK
}

// inTargetCategory reports whether the file a 3+-part dispatch target
// resolved to is the script it names. Navigation finds a script by its
// name alone when the named category has none (A6), but a script in the
// canonical layout is in one category only: `Reports.Helpers.Total` is not
// `Core/Helpers.srvscr`, and the SSL runner answers "Script not found" for
// it, as it does for a script no category has. Rename does not write
// such a call; it leaves it and says so. Without the layout's anchor a
// folder may not be the category, and only a script name no file has is
// left. When
// the named category has the named script, the procedure is that
// script's or one its :INCLUDE brings in, from whatever category: the
// runner runs `Reports.Top.Limit` where `Reports/Top` includes
// `Core.Base`.
func (r liveResolver) inTargetCategory(raw, defURI string) bool {
	parts := strings.Split(raw, ".")
	wi := r.s.workspaceIndex
	if len(parts) < 2 {
		return true
	}
	if len(parts) == 2 {
		if wi.HasScriptIn(parts[0], parts[1]) || len(wi.ScriptsNamed(parts[0])) > 0 {
			return true
		}
	} else if wi.HasScriptIn(strings.Join(parts[:len(parts)-2], "."), parts[len(parts)-2]) {
		return true
	}
	// The named category has no such script: the call was found by its
	// procedure's name alone, a guess the canonical layout leaves no room
	// for (the SSL runner: "Script not found"). Without the layout a
	// folder need not be the category, but a script no file is named
	// for is still a guess.
	fs, ok := wi.FileSymbolsFor(defURI)
	if ok && fs.HasLayoutAnchor {
		return false
	}
	return len(parts) > 2 && len(wi.ScriptsNamed(parts[len(parts)-2])) > 0
}

// siteMayTargetDefinition reports whether the definition is among the
// site's candidates, in the files on disk or in the open buffers: a call
// that rename leaves for not being certain, and has to say so.
func (r liveResolver) siteMayTargetDefinition(raw, defURI, procName string) bool {
	if r.s.workspaceIndex == nil {
		return false
	}
	res := r.s.workspaceIndex.ResolveDispatchTarget(raw)
	if onDisk, _ := resolutionsTargetDefinition(res, defURI, procName); onDisk {
		return true
	}
	live, _ := resolutionsTargetDefinition(r.overlayResolutions(res), defURI, procName)
	return live
}

// includeClosure walks the include closure once and returns its declared
// names together with whether every :INCLUDE target in it was read. A
// document with no :INCLUDE is trivially complete; one with an include
// but no workspace index, or with a target that resolves to no readable
// file, is not — diagnostics then cannot see what the include declares
// (DECISIONS.md D10, issue #304).
func (r liveResolver) includeClosure(tokens []lexer.Token, selfURI string) ([]string, bool) {
	var names []string
	complete := r.walkIncludes(tokens, selfURI, func(_ string, _ bool, vars []string, _ []string) {
		names = append(names, vars...)
	})
	return names, complete
}

// includedProcedures returns the procedures of the scripts the document
// brings in with :INCLUDE, at every level, by lower-case name, each with
// the script that has it: the SSL runner compiles them into one, so a name
// taken twice does not compile (diag.duplicate_procedure). An include
// that may mean more than one script gives none.
func (r liveResolver) includedProcedures(tokens []lexer.Token, selfURI string) map[string]string {
	var out map[string]string
	r.walkIncludes(tokens, selfURI, func(uri string, single bool, _ []string, procs []string) {
		if !single {
			return
		}
		for _, p := range procs {
			if out == nil {
				out = map[string]string{}
			}
			out[strings.ToLower(p)] = r.s.scriptName(uri)
		}
	})
	return out
}

// walkIncludes visits each script of the include closure once, with
// whether its target named it alone (and its category, when it names
// one), its declared names and its procedures, and reports whether every
// target was read.
func (r liveResolver) walkIncludes(tokens []lexer.Token, selfURI string, visit func(uri string, single bool, vars, procs []string)) bool {
	targets := providers.ExtractIncludeTargets(tokens)
	if len(targets) == 0 {
		return true
	}
	if r.s.workspaceIndex == nil {
		return false
	}

	openURIs := r.s.documents.OpenURIs()
	visited := map[string]bool{selfURI: true}
	complete := true

	var walk func(targets []string)
	walk = func(targets []string) {
		for _, target := range targets {
			resolved := r.s.workspaceIndex.ResolveIncludeTarget(target)
			if len(resolved) == 0 {
				complete = false
			}
			for _, res := range resolved {
				if visited[res.URI] {
					continue
				}
				visited[res.URI] = true
				single := len(resolved) == 1
				if dot := strings.LastIndex(target, "."); dot >= 0 && single {
					fs, ok := r.s.workspaceIndex.FileSymbolsFor(res.URI)
					single = ok && inCategory(fs, target[:dot])
				}

				if _, open := openURIs[res.URI]; open {
					cache := r.s.documents.ParseDocument(res.URI, r.s.documentVersion[res.URI])
					var vars, procs []string
					for _, v := range providers.NonInlineVariables(cache.Tokens, cache.Variables) {
						vars = append(vars, v.Name)
					}
					inline := providers.InlineBodyAt(cache.Tokens)
					for _, p := range cache.Procedures {
						if !inline(providers.ProcedureNameRange(cache.Tokens, p).Start) {
							procs = append(procs, p.Name)
						}
					}
					visit(res.URI, single, vars, procs)
					walk(providers.ExtractIncludeTargets(cache.Tokens))
					continue
				}

				fs, ok := r.s.workspaceIndex.FileSymbolsFor(res.URI)
				if !ok {
					complete = false
					continue
				}
				procs := make([]string, len(fs.Procedures))
				for i, p := range fs.Procedures {
					procs[i] = p.Name
				}
				visit(res.URI, single, fs.DeclaredVars, procs)
				walk(fs.IncludeTargets)
			}
		}
	}
	walk(targets)
	return complete
}

// scriptDisplayName renders a file's identity for hover panels:
// "Category.Script" when the category is known, else the bare script name.
func scriptDisplayName(fs *FileSymbols) string {
	if fs.Category != "" {
		return fs.Category + "." + fs.ScriptName
	}
	return fs.ScriptName
}

// dispatchHoverMarkdown renders hover content for a dotted dispatch target,
// or "" when the target does not resolve (the caller falls through to the
// normal string-hover suppression). Ambiguity shows the first candidate
// plus a count — go-to-definition is where multi-candidate UX lives.
func (r liveResolver) dispatchHoverMarkdown(target string) string {
	if r.s.workspaceIndex == nil {
		return ""
	}
	resolutions := r.overlayResolutions(r.s.workspaceIndex.ResolveDispatchTarget(target))
	if len(resolutions) == 0 {
		return ""
	}
	return r.renderResolutionHover(resolutions)
}

// dataSourceHoverMarkdown renders hover content for a RunDS target, or ""
// when it does not resolve (feature.hover A14).
func (r liveResolver) dataSourceHoverMarkdown(target string) string {
	if r.s.workspaceIndex == nil {
		return ""
	}
	resolutions := r.s.workspaceIndex.ResolveDataSourceTarget(target)
	if len(resolutions) == 0 {
		return ""
	}
	fs, ok := r.s.workspaceIndex.FileSymbolsFor(resolutions[0].URI)
	if !ok {
		return ""
	}
	return providers.RenderDataSourceHover(scriptDisplayName(fs), r.liveEntryParameters(fs), len(resolutions)-1)
}

// liveEntryParameters returns the entry parameters of a file: the ones
// its open buffer declares, as definition lands on the buffer's line, or
// the indexed ones for a file that is not open.
func (r liveResolver) liveEntryParameters(fs *FileSymbols) []string {
	if !r.s.documents.IsOpen(fs.URI) {
		return fs.EntryParameters
	}
	content, _ := r.s.documents.GetDocument(fs.URI)
	cache := r.s.documents.ParseDocument(fs.URI, r.s.documentVersion[fs.URI])
	names, _ := entryParameters(fs.URI, content, parser.NewParser(cache.Tokens))
	return names
}

// includeHoverMarkdown renders hover content for an :INCLUDE target, or "".
func (r liveResolver) includeHoverMarkdown(target string) string {
	if r.s.workspaceIndex == nil {
		return ""
	}
	resolutions := r.s.workspaceIndex.ResolveIncludeTarget(target)
	if len(resolutions) == 0 {
		return ""
	}
	return r.renderResolutionHover(resolutions)
}

func (r liveResolver) renderResolutionHover(resolutions []IndexResolution) string {
	first := resolutions[0]
	extra := len(resolutions) - 1

	fs, ok := r.s.workspaceIndex.FileSymbolsFor(first.URI)
	if !ok {
		return ""
	}
	display := scriptDisplayName(fs)

	if first.IsEntry {
		return providers.RenderScriptEntryHover(display, r.liveEntryParameters(fs), fs.IsClass, len(r.liveScriptProcedures(fs)), extra)
	}

	// Prefer the live buffer's procedure data for open documents.
	if r.s.documents.IsOpen(first.URI) {
		cache := r.s.documents.ParseDocument(first.URI, r.s.documentVersion[first.URI])
		for _, proc := range providers.NonInlineProcedures(cache.Tokens, cache.Procedures) {
			if strings.EqualFold(proc.Name, first.ProcName) {
				return providers.RenderCrossFileProcedureHover(providers.WorkspaceProcInfo{
					Name:       proc.Name,
					Parameters: proc.Parameters,
					Doc:        proc.Doc,
					StartLine:  proc.StartLine,
					EndLine:    proc.EndLine,
				}, display, extra)
			}
		}
		return ""
	}

	for _, proc := range fs.Procedures {
		if strings.EqualFold(proc.Name, first.ProcName) {
			return providers.RenderCrossFileProcedureHover(providers.WorkspaceProcInfo{
				Name:       proc.Name,
				Parameters: proc.Parameters,
				Doc:        proc.Doc,
				StartLine:  proc.StartLine,
				EndLine:    proc.EndLine,
			}, display, extra)
		}
	}
	return ""
}

// dispatchCompletionContext enumerates dispatch-target segment candidates
// for the string prefix typed so far (feature.completion A7-A10). Level 0
// (no dot) offers same-file procedures plus category names only — the
// deliberate noise floor; scripts appear after "Category." and procedures
// after "Category.Script." or flat "Script.". Private/protected procedures
// are excluded from workspace-sourced lists.
func (r liveResolver) dispatchCompletionContext(prefix string, sameFile []parser.ProcedureInfo) providers.DispatchCompletionContext {
	parts := strings.Split(prefix, ".")
	completed := parts[:len(parts)-1]

	ctx := providers.DispatchCompletionContext{}
	if len(completed) == 0 {
		ctx.SameFileProcs = sameFile
	}
	if r.s.workspaceIndex == nil {
		return ctx
	}
	wi := r.s.workspaceIndex

	switch len(completed) {
	case 0:
		ctx.Categories = wi.CategoryNames()
	case 1:
		seen := map[string]bool{}
		for _, fs := range wi.ScriptsInCategory(completed[0]) {
			// A data source of the name is not the script, nor one at all.
			if fs.IsDataSource || seen[strings.ToLower(fs.ScriptName)] {
				continue
			}
			seen[strings.ToLower(fs.ScriptName)] = true
			ctx.Scripts = append(ctx.Scripts, providers.ScriptCompletion{
				Name:      fs.ScriptName,
				Display:   scriptDisplayName(fs),
				IsClass:   fs.IsClass,
				ProcCount: len(r.liveScriptProcedures(fs)),
			})
		}
		// The first segment may also be a script name (flat layout):
		// offer its procedures alongside any category scripts.
		r.appendTargetProcs(&ctx, wi.ScriptsNamed(completed[0]))
	default:
		// "Cat.Script." — prefer the category chain, degrade to basename
		// narrowed by parent folder when unanchored scripts match (A33).
		var scripts []*FileSymbols
		for _, fs := range wi.ScriptsInCategory(strings.Join(completed[:len(completed)-1], ".")) {
			if !fs.IsDataSource && strings.EqualFold(fs.ScriptName, completed[len(completed)-1]) {
				scripts = append(scripts, fs)
			}
		}
		if len(scripts) == 0 {
			folder := completed[len(completed)-2]
			var named, inFolder []*FileSymbols
			for _, fs := range wi.ScriptsNamed(completed[len(completed)-1]) {
				if fs.IsDataSource {
					continue
				}
				named = append(named, fs)
				if !fs.HasLayoutAnchor && strings.EqualFold(fs.ParentFolder, folder) {
					inFolder = append(inFolder, fs)
				}
			}
			if len(inFolder) > 0 {
				scripts = inFolder
			} else {
				scripts = named
			}
		}
		r.appendTargetProcs(&ctx, scripts)
	}
	return ctx
}

// liveScriptProcedures returns the non-private procedures a dispatch target
// naming fs reaches (its own and those brought in via :INCLUDE), reading live
// open buffers for any open document instead of mixing disk and unsaved names.
func (r liveResolver) liveScriptProcedures(fs *FileSymbols) []ReachedProcedure {
	wi := r.s.workspaceIndex
	if wi == nil || fs == nil {
		return nil
	}
	var out []ReachedProcedure
	seen := map[string]bool{}
	visited := map[string]bool{fs.URI: true}

	addFrom := func(in *FileSymbols) []string {
		var procs []IndexedProcedure
		var includes []string
		if _, open := r.s.documents.GetDocument(in.URI); open {
			cache := r.s.documents.ParseDocument(in.URI, r.s.documentVersion[in.URI])
			for _, p := range providers.NonInlineProcedures(cache.Tokens, cache.Procedures) {
				procs = append(procs, newIndexedProcedure(p, nil))
			}
			includes = providers.ExtractIncludeTargets(cache.Tokens)
		} else {
			for _, p := range in.Procedures {
				if !p.unsaved {
					procs = append(procs, p)
				}
			}
			includes = in.IncludeTargets
		}
		for _, p := range procs {
			key := strings.ToLower(p.Name)
			if seen[key] {
				continue
			}
			seen[key] = true
			if !p.IsPrivate {
				out = append(out, ReachedProcedure{IndexedProcedure: p, In: in})
			}
		}
		return includes
	}

	queue := []*FileSymbols{fs}
	for len(queue) > 0 {
		cur := queue[0]
		queue = queue[1:]
		for _, target := range addFrom(cur) {
			for _, res := range wi.ResolveIncludeTarget(target) {
				if visited[res.URI] {
					continue
				}
				inc, ok := wi.FileSymbolsFor(res.URI)
				if !ok || inc == nil {
					continue
				}
				visited[res.URI] = true
				queue = append(queue, inc)
			}
		}
	}
	return out
}

func (r liveResolver) appendTargetProcs(ctx *providers.DispatchCompletionContext, scripts []*FileSymbols) {
	for _, fs := range scripts {
		for _, proc := range r.liveScriptProcedures(fs) {
			ctx.TargetProcs = append(ctx.TargetProcs, providers.DispatchProc{
				WorkspaceProcInfo: providers.WorkspaceProcInfo{
					Name:       proc.Name,
					Parameters: proc.Parameters,
					Doc:        proc.Doc,
					StartLine:  proc.StartLine,
					EndLine:    proc.EndLine,
				},
				Script: scriptDisplayName(proc.In),
			})
		}
	}
}
