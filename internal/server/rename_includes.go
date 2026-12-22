package server

import (
	"fmt"
	"slices"
	"strings"
	"sync"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"
)

// Rename edits one file for a variable, and :INCLUDE joins scripts into
// one when they run: a name another script declares or reads through it
// is not this file's alone (feature.rename, "Variables and parameters").

// variableSharedByInclude refuses a variable rename that would leave
// another script reading the old name: a variable declared outside every
// procedure, declared :PUBLIC, or never declared, that a script run
// together with this one names. The SSL runner fails the result:
// "Variable [gCap] is undefined!".
func isProcedureRenameCursor(cache *DocumentCache, content, word string, line, column int) bool {
	if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil {
		return true
	}
	_, isProc := procedureSubjectAt(cache, content, word, line, column)
	return isProc
}

func (s *SSLServer) variableSharedByInclude(uri, content string, cache *DocumentCache, line, column int) error {
	if s.workspaceIndex == nil {
		return nil
	}
	word := lexer.GetWordAtPosition(content, line, column)
	if word == "" || isProcedureRenameCursor(cache, content, word, line, column) {
		return nil
	}
	// A read the rename edits that this file does not bind takes the name
	// from what runs it: another script may.
	if procs, top := providers.RenameUnboundReads(content, line, column, cache.Procedures, cache.Variables); len(procs) > 0 || top {
		// Declared in a script joined to this one by :INCLUDE: a read
		// here before this file's :DECLARE may take that one (the SSL
		// runner: 11 before, "Variable [zQ] is undefined!" after).
		for _, other := range s.runsWith(uri) {
			if s.namesVariable(other, word) {
				return fmt.Errorf("cannot rename: '%s' is used by %s, a script this one brings in with :INCLUDE or that brings it in; rename does not edit that script", word, s.scriptName(other))
			}
		}
		if runner := s.runFromElsewhere(uri, procs, top, "", ""); runner != "" {
			if isPublic(cache, word) {
				return fmt.Errorf("cannot rename: %s runs this script, and '%s' is declared :PUBLIC here, or read before it is, so the two scripts may share it; rename does not edit that script", runner, word)
			}
			return fmt.Errorf("cannot rename: %s runs this script, and '%s' is read here without being declared, so it may come from there; rename does not edit that script", runner, word)
		}
		if runner := s.runThroughIncluders(uri, procs, top, ""); runner != "" {
			if isPublic(cache, word) {
				return fmt.Errorf("cannot rename: %s runs a script joined to this one by :INCLUDE, and '%s' is declared :PUBLIC here, or read before it is, so the two scripts may share it; rename does not edit that script", runner, word)
			}
			return fmt.Errorf("cannot rename: %s runs a script joined to this one by :INCLUDE, and '%s' is read here without being declared, so it may come from there; rename does not edit that script", runner, word)
		}
	}
	def := providers.FindDefinition(content, line, column, uri, cache.Procedures, cache.Variables)
	if def != nil && def.URI != uri {
		return nil
	}
	// Inline code is kept for the whole request: another script of the
	// run, one joined by :INCLUDE, one run by ExecFunction or RunDS, an
	// object's class or a caller, may fetch an inline-code body of this
	// file, where its words are text or code read with that script's own
	// variables (the SSL runner: "x nA y" from a script ExecFunction runs,
	// "x nB y" after the rename).
	if blocks, _ := providers.InlineBlocksNaming(cache.Tokens, strings.ToLower(word)); blocks != nil {
		if other := s.fetcherOf(uri, blocks); other != "" {
			return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of this file that %s may fetch with GetInlineCode, as text or code read with its own variables, in the same run; rename does not edit that", word, s.scriptName(other))
		}
	}
	inProcedure := def != nil && parser.FindProcedureAtLine(cache.Procedures, def.Range.Start.Line+1) != nil
	if err := s.passedOut(uri, content, cache, line, column, word, ""); err != nil {
		return err
	}
	if err := s.blocksCross(uri, content, cache, line, column, word, def); err != nil {
		return err
	}
	if def != nil {
		if err := s.textReaching(uri, cache, def, word, word); err != nil {
			return err
		}
	}
	// A procedure's own variable, unless it is :PUBLIC.
	if p := ownedBy(cache, def, word); p != nil {
		// A procedure of a joined script that reads the name
		// without declaring it takes it from its caller.
		// Its `?name?` strings and code blocks outside every
		// procedure are read where they run, which may be here.
		for _, other := range s.runsWith(uri) {
			if s.readsUnbound(other, word, providers.UnboundRead) {
				return fmt.Errorf("cannot rename: %s, a script joined to this one by :INCLUDE, reads '%s' without declaring it, so it may take this one from its caller; rename does not edit that script", s.scriptName(other), word)
			}
		}
		// A procedure this one runs in another script may read it.
		files := s.filesRunByProcedure(uri, cache, p)
		if err := s.readByAFileRun(uri, cache.Tokens, word, files); err != nil {
			return err
		}
		s.unboundOf(uri, cache)
		unnamedFiles := files
		unnamedProc := p
		if s.passedRunWhereSeen(uri, cache, def, word) {
			unnamedFiles = s.filesRunByProcedure(uri, cache, nil)
		}
		if s.passedRunWhereSeen(uri, cache, def, word) {
			unnamedProc = nil
			if len(unnamedFiles) > len(files) {
				if err := s.readByAFileRun(uri, cache.Tokens, word, unnamedFiles); err != nil {
					return err
				}
			}
		}
		return unnamedRunRefusal(s.unnamedRunReader(uri, cache, unnamedProc, unnamedFiles, word), word, "")
	}
	if isPublic(cache, word) {
		if err := s.publicShared(uri, cache, word, word); err != nil {
			return err
		}
	}
	// Declared outside every procedure, :PUBLIC, or never: a script run
	// from anywhere in this one may read it.
	files := s.filesRunByProcedure(uri, cache, nil)
	if err := s.readByAFileRun(uri, cache.Tokens, word, files); err != nil {
		return err
	}
	if err := unnamedRunRefusal(s.unnamedRunReader(uri, cache, nil, files, word), word, ""); err != nil {
		return err
	}
	if def != nil && !inProcedure && s.namedByAnInclude(uri) {
		// Any :INCLUDE whose last part is this script's name: a
		// refusal when the include may mean another script of that
		// name costs a detour, where a rename the include did mean
		// breaks the code.
		return fmt.Errorf("cannot rename: '%s' is declared outside the procedures of a script that others bring in with :INCLUDE, where they may use it; rename does not edit other files", word)
	}
	// A procedure of an included script cannot call one of the script
	// that includes it by its bare name (the SSL runner: "Script 'Q' was
	// not found"), so a read here takes no joined procedure's own; one
	// reached by a dotted target is a run (runFromElsewhere).
	for _, other := range s.runsWith(uri) {
		if s.namesVariable(other, word) {
			return fmt.Errorf("cannot rename: '%s' is used by %s, a script this one brings in with :INCLUDE or that brings it in; rename does not edit that script", word, s.scriptName(other))
		}
	}
	return nil
}

// isPublic reports whether cache declares word :PUBLIC.
func isPublic(cache *DocumentCache, word string) bool {
	return slices.ContainsFunc(cache.Variables, func(v parser.VariableInfo) bool {
		return v.Scope == parser.ScopePublic && strings.EqualFold(v.Name, word)
	})
}

// publicShared refuses renaming word, which the script at uri declares
// :PUBLIC, to name (the old name or the new one), when another script
// runs this one: the :PUBLIC lives on after this script has run, through
// the rest of that run, so any script run in it that names name, declared
// or read, or may build it from strings, shares the variable (the SSL
// runner: 7, then "Variable [gP] is undefined!" for a script run after
// this one; 3, then 7 for the runner's own of the new name).
func (s *SSLServer) publicShared(uri string, cache *DocumentCache, word, name string) error {
	runs := "this script"
	runner := s.runFromElsewhere(uri, procedureNames(cache), true, "", "")
	// So does one that runs a script joined to this one by :INCLUDE (the
	// SSL runner: 7, then "Variable [gP] is undefined!").
	for _, other := range s.runsWith(uri) {
		if runner != "" {
			break
		}
		runner, runs = s.runFromElsewhere(other, s.procedureNamesOf(other), true, "", ""), s.scriptName(other)+", which is joined to this one by :INCLUDE,"
	}
	if runner == "" {
		return nil
	}
	if by := s.namesAnywhere(uri, name); by != "" {
		return fmt.Errorf("cannot rename: %s runs %s and this script's :PUBLIC '%s' lives on through that run, where %s names '%s' and may share the variable; rename does not edit that script", runner, runs, word, by, name)
	}
	return nil
}

// namesAnywhere names a script other than uri that names word, declared
// or read, or may build it from strings it runs or looks up; "" when
// none does.
func (s *SSLServer) namesAnywhere(uri, word string) string {
	var names []string
	open := s.documents.OpenURIs()
	lower := strings.ToLower(word)
	for u := range open {
		if u != uri && (s.hasVariable(u, word) || s.buildsText(u) && s.stringsMayName(u, lower)) {
			names = append(names, u)
		}
	}
	s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
		if _, isOpen := open[f.URI]; !isOpen && f.URI != uri &&
			(f.UnboundNames[lower] != 0 || slices.ContainsFunc(f.DeclaredVars, func(v string) bool { return strings.EqualFold(v, word) }) ||
				f.BuildsText && s.stringsMayName(f.URI, lower)) {
			names = append(names, f.URI)
		}
		return false
	})
	if len(names) == 0 {
		return ""
	}
	return s.scriptName(slices.Min(names)) // the same request names the same script
}

// fetcherOf names a file other than uri, open or indexed, with a
// GetInlineCode call that may fetch one of blocks, or "".
func (s *SSLServer) fetcherOf(uri string, blocks map[string]bool) string {
	var found []string
	open := s.documents.OpenURIs()
	for u := range open {
		if u != uri && providers.FetchesInline(s.tokensOf(u), blocks) {
			found = append(found, u)
		}
	}
	s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
		if _, isOpen := open[f.URI]; !isOpen && f.URI != uri && slices.ContainsFunc(f.InlineFetches, func(b string) bool { return b == "" || blocks[b] }) {
			found = append(found, f.URI)
		}
		return false
	})
	if len(found) == 0 {
		return ""
	}
	return slices.Min(found) // the same request names the same script
}

func (s *SSLServer) fetchesInlineBlock(uri string, blocks map[string]bool) bool {
	if s.documents.IsOpen(uri) {
		return providers.FetchesInline(s.tokensOf(uri), blocks)
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return slices.ContainsFunc(fs.InlineFetches, func(b string) bool { return b == "" || blocks[b] })
	}
	return providers.FetchesInline(s.tokensOf(uri), blocks)
}

func (s *SSLServer) inlineFetchesFor(uri string) []string {
	if s.documents.IsOpen(uri) {
		return providers.InlineFetchesOf(s.tokensOf(uri))
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return fs.InlineFetches
	}
	return providers.InlineFetchesOf(s.tokensOf(uri))
}

func (s *SSLServer) inlineBlocksFor(uri string) []string {
	if s.documents.IsOpen(uri) {
		return providers.InlineBlockNames(s.tokensOf(uri))
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return fs.InlineBlocks
	}
	return providers.InlineBlockNames(s.tokensOf(uri))
}

func (s *SSLServer) hasAnyInlineFetch(uri string) bool {
	return len(s.inlineFetchesFor(uri)) > 0
}

func (s *SSLServer) groupHasInlineFetcher(uri string, near []string) bool {
	if s.hasAnyInlineFetch(uri) {
		return true
	}
	return slices.ContainsFunc(near, s.hasAnyInlineFetch)
}

// inlineOwnersFor finds workspace scripts outside group that define a
// :BEGININLINECODE block fetched by a script in group. inlineFetchesFor
// already omits provably self-owned top-level fetches (ownInlineFetches),
// so any remaining fetch (e.g. inside a procedure or after control flow)
// may resolve to another script's registration of the same block name.
func (s *SSLServer) inlineOwnersFor(uri string, group []string) []string {
	if s.workspaceIndex == nil {
		return nil
	}
	wanted := map[string]bool{}
	wantAny := false
	for _, u := range group {
		fetches := s.inlineFetchesFor(u)
		if len(fetches) == 0 {
			continue
		}
		for _, b := range fetches {
			if b == "" {
				wantAny = true
			} else {
				wanted[b] = true
			}
		}
	}
	if !wantAny && len(wanted) == 0 {
		return nil
	}
	matches := func(blocks []string) bool {
		if wantAny {
			return len(blocks) > 0
		}
		for _, b := range blocks {
			if wanted[b] {
				return true
			}
		}
		return false
	}
	var out []string
	open := s.documents.OpenURIs()
	for u := range open {
		if u != uri && !slices.Contains(group, u) && matches(s.inlineBlocksFor(u)) {
			out = append(out, u)
		}
	}
	s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
		if _, isOpen := open[f.URI]; !isOpen && f.URI != uri && !slices.Contains(group, f.URI) && matches(f.InlineBlocks) {
			out = append(out, f.URI)
		}
		return false
	})
	slices.Sort(out)
	return out
}

func (s *SSLServer) fetchedGroupInlineNaming(uri string, near []string, lower string) string {
	if !s.groupHasInlineFetcher(uri, near) {
		return ""
	}
	group := append([]string{uri}, near...)
	owners := append(slices.Clone(near), s.inlineOwnersFor(uri, group)...)
	for _, owner := range owners {
		if owner == uri {
			continue
		}
		if blocks, _ := providers.InlineBlocksNaming(s.tokensOf(owner), lower); len(blocks) > 0 {
			if slices.ContainsFunc(group, func(f string) bool { return s.fetchesInlineBlock(f, blocks) }) {
				return owner
			}
		}
	}
	return ""
}

func (s *SSLServer) fetchedGroupInlineBuilds(uri string, tokens []lexer.Token, near []string, lower string) string {
	if !s.groupHasInlineFetcher(uri, near) {
		return ""
	}
	group := append([]string{uri}, near...)
	owners := append(slices.Clone(near), s.inlineOwnersFor(uri, group)...)
	for _, owner := range owners {
		if owner == uri {
			continue
		}
		if buildBlocks := providers.InlineBlocksBuildingText(s.tokensOf(owner)); len(buildBlocks) > 0 {
			if slices.ContainsFunc(group, func(f string) bool { return s.fetchesInlineBlock(f, buildBlocks) }) &&
				(providers.StringsMayName(tokens, lower) ||
					slices.ContainsFunc(near, func(f string) bool { return s.stringsMayName(f, lower) }) ||
					s.stringsMayName(owner, lower)) {
				return owner
			}
		}
	}
	return ""
}

// procedureNamesOf lists the names of the procedures of the file at uri,
// open or indexed.
func (s *SSLServer) procedureNamesOf(uri string) []string {
	if s.documents.IsOpen(uri) {
		return procedureNames(s.documents.ParseDocument(uri, s.documentVersion[uri]))
	}
	fs, _ := s.workspaceIndex.FileSymbolsFor(uri)
	var out []string
	if fs != nil {
		for _, p := range fs.Procedures {
			out = append(out, p.Name)
		}
	}
	return out
}

// procedureNames lists the names of the procedures of cache.
func procedureNames(cache *DocumentCache) []string {
	procs := providers.NonInlineProcedures(cache.Tokens, cache.Procedures)
	names := make([]string, len(procs))
	for i, q := range procs {
		names[i] = q.Name
	}
	return names
}

// blocksCross refuses renaming word where a code block or `?name?` string
// crosses between this script and another: it runs where it is
// evaluated and reads the variable of the name it finds there. One may be
// passed down, returned up, or come through :INCLUDE (the SSL runner: 200
// for `Eval(ExecFunction("Lab.Helper"), 1)` of a block reading `nK`,
// declared 3 there and 100 here; "Variable [nZ] is undefined!" after
// renaming either side).
func (s *SSLServer) blocksCross(uri, content string, cache *DocumentCache, line, column int, word string, def *providers.Location) error {
	joined := s.runsWith(uri)
	// Another script's block that reads the name may run here. Most
	// names no other file reads in a block: the index says so cheaply,
	// before what runs what is worked out.
	// Only code that sees the variable and runs what it is handed may run
	// such a block here: one handed in and handed back reads nothing here
	// (the SSL runner: 2 before and after through ExecFunction, 1 before
	// and after through :INCLUDE).
	if s.passedElsewhere(uri, word) && s.passedRunWhereSeen(uri, cache, def, word) {
		for _, other := range append(slices.Clone(joined), s.filesRunByProcedure(uri, cache, nil)...) {
			if other != uri && s.readsUnbound(other, word, providers.UnboundPassed) {
				return fmt.Errorf("cannot rename: a code block or `?name?` string in %s reads '%s' and may be passed to this script or returned to it, where it reads this variable; rename does not edit that script", s.scriptName(other), word)
			}
		}
		// Or one that reaches it from a script that runs this one, or
		// further off: through a script it runs, or one joined to that
		// by :INCLUDE (the SSL runner: 101 before, 2 after renaming a
		// variable of the script a joined one runs).
		if by := s.passerReaching(uri, procedureNames(cache), word); by != "" {
			return fmt.Errorf("cannot rename: %s may pass in a code block or `?name?` string that reads '%s', which reads this script's variable of that name where it runs; rename does not edit that script", by, word)
		}
	}
	// One of this file's may be returned to a script that runs it or
	// joins it, and read there.
	if !s.passesOn(uri, content, cache, line, column) {
		return nil
	}
	if runner := s.runFromElsewhere(uri, procedureNames(cache), true, "", ""); runner != "" {
		return fmt.Errorf("cannot rename: a code block or `?name?` string here reads '%s' and may be returned to %s, which runs this script, and run there, where the name may find a variable of that script or of what runs it; rename does not edit that script", word, runner)
	}
	if runner := s.runThroughIncluders(uri, procedureNames(cache), true, ""); runner != "" {
		return fmt.Errorf("cannot rename: a code block or `?name?` string here reads '%s' and may be returned to %s, which runs a script joined to this one by :INCLUDE, where it may find a variable of that script or of its callers; rename does not edit that script", word, runner)
	}
	return nil
}

// passedElsewhere reports whether a file other than uri, open or indexed,
// reads word in a code block or `?name?` string that may be passed on.
func (s *SSLServer) passedElsewhere(uri, word string) bool {
	return len(s.passers(uri, word)) > 0
}

// passers lists the files other than uri, open or indexed, that read word
// in a code block or `?name?` string that may be passed on, kept for the
// request: most names have none, and both sides of a rename ask.
func (s *SSLServer) passers(uri, word string) []string {
	lower := strings.ToLower(word)
	return keptAnswer(s, "passers "+uri+"\x00"+lower, func() []string {
		var out []string
		var fetchers []string
		open := s.documents.OpenURIs()
		for other := range open {
			if other != uri && s.readsUnbound(other, word, providers.UnboundPassed) {
				out = append(out, other)
			} else if other != uri && s.hasAnyInlineFetch(other) {
				fetchers = append(fetchers, other)
			}
		}
		s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
			if _, isOpen := open[f.URI]; !isOpen && f.URI != uri && f.UnboundNames[lower]&providers.UnboundPassed != 0 {
				out = append(out, f.URI)
			} else if !isOpen && f.URI != uri && len(f.InlineFetches) > 0 {
				fetchers = append(fetchers, f.URI)
			}
			return false
		})
		if len(fetchers) > 0 {
			owners := s.inlineOwnersFor(uri, fetchers)
			for _, f := range fetchers {
				if len(s.inlineBlocksFor(f)) > 0 && !slices.Contains(owners, f) {
					owners = append(owners, f)
				}
			}
			if !slices.Contains(owners, uri) {
				owners = append(owners, uri)
			}
			for _, owner := range owners {
				blocks, _ := providers.InlineBlocksNaming(s.tokensOf(owner), lower)
				if len(blocks) == 0 {
					continue
				}
				for _, f := range fetchers {
					if !slices.Contains(out, f) && s.fetchesInlineBlock(f, blocks) {
						out = append(out, f)
					}
				}
			}
		}
		slices.Sort(out) // the same request names the same file
		return out
	})
}

// passerReaching names a file that reads word in a code block or
// `?name?` string it may pass on and runs, directly or not, the code of
// uri: itself, through a script it runs, an object it makes or its parent
// class, or a script joined to one of those by :INCLUDE. "" when none does.
func (s *SSLServer) passerReaching(uri string, procs []string, word string) string {
	passers := s.passers(uri, word)
	if len(passers) == 0 {
		return ""
	}
	// In order, what each passer brings in with :INCLUDE and runs, with
	// what those bring in. A script this one brings in cannot call its
	// procedures by their bare names (the SSL runner: "Script 'Run' was
	// not found"), so hands it nothing. A walk that does not reach uri
	// shows that nothing it passed does: later walks stop there (many
	// scripts passing blocks to the same few cost a walk each, 0.75 s for
	// 3,000).
	// One that keeps it in a :PUBLIC hands it to whatever runs after it
	// in the same run: any script another runs (the SSL runner: 1, then
	// "Variable [nK] is undefined!" for a script run after the keeper).
	reads := s.unboundReads(uri)
	if keeper := slices.IndexFunc(passers, func(p string) bool { return s.keepsFor(p, reads) }); keeper >= 0 &&
		s.runFromElsewhere(uri, procs, true, "", "") != "" {
		return s.scriptName(passers[keeper])
	}
	if keeper := slices.IndexFunc(passers, func(q string) bool { return s.keepsFor(q, reads) }); keeper >= 0 &&
		s.runThroughIncluders(uri, procs, true, "") != "" {
		return s.scriptName(passers[keeper])
	}
	done := map[string]bool{}
	for _, p := range passers {
		if done[p] {
			continue
		}
		seen := map[string]bool{p: true}
		for queue := []string{p}; len(queue) > 0; queue = queue[1:] {
			for _, next := range [][]string{s.includedBy(queue[0]), s.runsDirectly(queue[0])} {
				for _, t := range next {
					if t == uri {
						return s.scriptName(p)
					}
					if !seen[t] && !done[t] {
						seen[t] = true
						queue = append(queue, t)
					}
				}
			}
		}
		for n := range seen {
			done[n] = true
		}
	}
	// 3-file common-caller factory pattern: an orchestrator reaching uri calls
	// a helper passer (t != o) that returns a code block or `?name?` string.
	passerSet := make(map[string]bool, len(passers))
	for _, p := range passers {
		passerSet[p] = true
	}
	for _, o := range s.callersReaching(uri) {
		visited := map[string]bool{o: true}
		for work := []string{o}; len(work) > 0; work = work[1:] {
			for _, next := range [][]string{s.includedBy(work[0]), s.runsDirectly(work[0])} {
				for _, t := range next {
					if t == uri {
						continue
					}
					if t != o && passerSet[t] {
						return s.scriptName(t)
					}
					if !visited[t] {
						visited[t] = true
						work = append(work, t)
					}
				}
			}
		}
	}
	return ""
}

// callersReaching lists all workspace scripts (other than uri) that can reach
// uri directly or transitively via :INCLUDE or dispatch/class calls (reverse BFS),
// cached per request.
func (s *SSLServer) callersReaching(uri string) []string {
	return keptAnswer(s, "callersReaching "+uri, func() []string {
		rev := s.includers()
		reached := map[string]bool{uri: true}
		var out []string
		open := s.documents.OpenURIs()
		reach := s.requestReach()
		for frontier := []string{uri}; len(frontier) > 0; frontier = frontier[1:] {
			cur := frontier[0]
			for _, inc := range rev[cur] {
				if !reached[inc] {
					reached[inc] = true
					out = append(out, inc)
					frontier = append(frontier, inc)
				}
			}
			fs, ok := s.workspaceIndex.FileSymbolsFor(cur)
			if !ok || fs.ScriptName == "" {
				continue
			}
			curName := strings.ToLower(fs.ScriptName)
			matchNames := []string{curName}
			fcur, hasFcur := s.fileProceduresOf(cur)
			if fs.IsClass || (hasFcur && fcur.isClass) || len(reach.classesOf(s, cur)) > 1 {
				for _, p := range s.procedureNamesOf(cur) {
					if lp := strings.ToLower(p); lp != "" && !slices.Contains(matchNames, lp) {
						matchNames = append(matchNames, lp)
					}
				}
			}
			var cands []string
			for u := range open {
				if !reached[u] {
					cands = append(cands, u)
				}
			}
			s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
				if _, isOpen := open[f.URI]; !isOpen && !reached[f.URI] {
					if len(f.LooseTargets) > 0 || slices.ContainsFunc(matchNames, func(name string) bool { return strings.Contains(f.RunText, name) }) {
						cands = append(cands, f.URI)
					}
				}
				return false
			})
			slices.Sort(cands)
			for _, cand := range cands {
				calls, loose, classes := s.runSites(cand)
				if len(loose) == 0 &&
					!slices.ContainsFunc(calls, func(c IndexedCallSite) bool {
						return slices.ContainsFunc(matchNames, func(name string) bool { return holdsFold(c.Raw, name) })
					}) &&
					!slices.ContainsFunc(classes, func(c providers.ClassSite) bool {
						return slices.ContainsFunc(matchNames, func(name string) bool {
							return holdsFold(c.Raw, name) || holdsFold(c.Class, name) || holdsFold(c.Method, name)
						})
					}) {
					continue
				}
				hit := false
				s.runTargets(cand, calls, loose, classes, reach, func(r IndexResolution) {
					if r.URI == cur || reached[r.URI] {
						hit = true
					}
				})
				if hit {
					reached[cand] = true
					out = append(out, cand)
					frontier = append(frontier, cand)
				}
			}
		}
		slices.Sort(out)
		return out
	})
}

// unboundReads lists the names the file at uri reads without declaring,
// kept for the request.
func (s *SSLServer) unboundReads(uri string) []string {
	return keptAnswer(s, "reads "+uri, func() []string {
		names := map[string]providers.Unbound{}
		if s.documents.IsOpen(uri) {
			cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
			s.unboundOf(uri, cache)
			names = cache.unbound
		} else if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
			names = fs.UnboundNames
		}
		var out []string
		for name, how := range names {
			if how&providers.UnboundRead != 0 {
				out = append(out, name)
			}
		}
		return out
	})
}

// keepsFor reports whether the file at u declares :PUBLIC one of reads:
// what it keeps there, a block or text, lasts the rest of the run, and a
// script reading that name finds it.
func (s *SSLServer) keepsFor(u string, reads []string) bool {
	return slices.ContainsFunc(reads, func(r string) bool { return s.readsUnbound(u, r, providers.UnboundPublic) })
}

// passedOut refuses renaming word, read here in a code block or `?name?`
// string that may be passed to a script run from here, when that script
// has a variable of the old or the new name: the block reads that one
// where it runs, before the rename or after it.
func (s *SSLServer) passedOut(uri, content string, cache *DocumentCache, line, column int, word, newName string) error {
	if !s.passesOn(uri, content, cache, line, column) {
		return nil
	}
	// It may run in a procedure of a script joined to this one by
	// :INCLUDE, which this script calls by its bare name.
	for _, other := range s.runsWith(uri) {
		for _, name := range []string{word, newName} {
			if name != "" && s.hasVariable(other, name) {
				return fmt.Errorf("cannot rename: a code block or `?name?` string here reads '%s' and may run in %s, a script joined to this one by :INCLUDE, which has a variable '%s' that it would read there; rename does not edit that script", word, s.scriptName(other), name)
			}
		}
	}
	for _, other := range s.filesRunByProcedure(uri, cache, nil) {
		if s.isSQLDataSource(other) {
			continue
		}
		for _, name := range []string{word, newName} {
			if name != "" && s.hasVariable(other, name) {
				return fmt.Errorf("cannot rename: a code block or `?name?` string here reads '%s' and may be passed to %s, which has a variable '%s' that it would read there; rename does not edit that script", word, s.scriptName(other), name)
			}
		}
	}
	allPeers := append(slices.Clone(s.filesRunByProcedure(uri, cache, nil)), s.runsWith(uri)...)
	if s.groupHasInlineFetcher(uri, allPeers) {
		group := append([]string{uri}, allPeers...)
		owners := append(append([]string{uri}, slices.Clone(allPeers)...), s.inlineOwnersFor(uri, group)...)
		for _, owner := range owners {
			fetchers := group
			if owner == uri {
				fetchers = allPeers
			}
			for _, name := range []string{word, newName} {
				if name == "" {
					continue
				}
				if blocks := providers.InlineBlocksWithBlockParam(s.tokensOf(owner), name); len(blocks) > 0 {
					if slices.ContainsFunc(fetchers, func(f string) bool { return s.fetchesInlineBlock(f, blocks) }) {
						return fmt.Errorf("cannot rename: a code block or `?name?` string here reads '%s' and may run under a :BEGININLINECODE body of %s fetched with GetInlineCode, which declares a code-block parameter '%s'; rename does not edit that script", word, s.scriptName(owner), name)
					}
				}
			}
		}
	}
	return nil
}

// isSQLDataSource reports whether uri is a SQL-mode data source file: one
// that executes SQL directly rather than SSL code, so it cannot evaluate a
// passed SSL code block or `?name?` SQL string in SSL scope.
func (s *SSLServer) isSQLDataSource(uri string) bool {
	if !isDataSourceURI(uri) {
		return false
	}
	if content, open := s.documents.GetDocument(uri); open {
		return providers.IsSQLModeDataSource(content)
	}
	if s.workspaceIndex != nil {
		if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
			return fs.IsSQLDataSource
		}
	}
	return false
}

// hasVariable reports whether the script at uri has a variable named word
// anywhere: declared, a parameter, a code block's parameter, or read. One
// that cannot be read counts as having it.
func (s *SSLServer) hasVariable(uri, word string) bool {
	text, readable := s.readDocumentText(uri)
	if !readable {
		return true
	}
	if !strings.Contains(strings.ToLower(text), strings.ToLower(word)) {
		return false
	}
	content, procs, vars, ok := s.definitionFileSymbols(uri)
	if !ok {
		return true
	}
	return len(providers.VariableLines(content, word)) > 0 || slices.ContainsFunc(vars, func(v parser.VariableInfo) bool { return strings.EqualFold(v.Name, word) }) ||
		slices.ContainsFunc(procs, func(p parser.ProcedureInfo) bool {
			return slices.ContainsFunc(p.Parameters, func(n string) bool { return strings.EqualFold(n, word) })
		}) || providers.BlockParameter(lexer.NewLexer(content).Tokenize(), word)
}

// ownedBy is the procedure whose own variable word, declared at def, is:
// nil outside every procedure and for a :PUBLIC.
func ownedBy(cache *DocumentCache, def *providers.Location, word string) *parser.ProcedureInfo {
	if def == nil || slices.ContainsFunc(cache.Variables, func(v parser.VariableInfo) bool {
		return v.Scope == parser.ScopePublic && strings.EqualFold(v.Name, word) && v.Line == def.Range.Start.Line+1
	}) {
		return nil
	}
	return parser.FindProcedureAtLine(cache.Procedures, def.Range.Start.Line+1)
}

// requestAnswers keeps what a rename request works out more than once, for
// the name and for the new name. They read other files, which may change
// between requests, and so last one request (keepAnswers).
type requestAnswers struct {
	sync.Mutex
	live bool
	kept map[string]any
}

// keepAnswers keeps answers (keptAnswer) until the function it returns is
// called, at the end of the request.
func (s *SSLServer) keepAnswers() func() {
	a := &s.answers
	a.Lock()
	a.live, a.kept = true, map[string]any{}
	a.Unlock()
	return func() {
		a.Lock()
		a.live, a.kept = false, nil
		a.Unlock()
	}
}

// keptAnswer is work's answer, kept under key while a request keeps them.
func keptAnswer[T any](s *SSLServer, key string, work func() T) T {
	a := &s.answers
	a.Lock()
	if v, ok := a.kept[key]; a.live && ok {
		a.Unlock()
		return v.(T)
	}
	a.Unlock()
	v := work()
	a.Lock()
	if a.live {
		a.kept[key] = v
	}
	a.Unlock()
	return v
}

// filesRunByProcedure is filesRunFrom the procedures that p of the file at
// uri reaches; with p nil, filesRunFrom the whole file.
func (s *SSLServer) filesRunByProcedure(uri string, cache *DocumentCache, p *parser.ProcedureInfo) []string {
	start := -1
	if p != nil {
		start = p.StartLine
	}
	return keptAnswer(s, fmt.Sprintf("runs %s %d", uri, start), func() []string {
		return s.filesRunFrom(uri, reachOf(cache, p))
	})
}

// reachOf reports whether a place (0-based; char -1 for the line) is in
// code p runs: p, the procedures of the file it calls, and code that runs
// where it is run. nil, for the whole file, when p is nil.
func reachOf(cache *DocumentCache, p *parser.ProcedureInfo) func(line, char int) bool {
	if p == nil {
		return nil
	}
	reached := providers.ProceduresReachedFrom(cache.Tokens, cache.Procedures, p.StartLine)
	anywhere := runsWhereRun(cache.Tokens)
	return func(line, char int) bool {
		return anywhere(line, char) || parser.FindProcedureAtLine(reached, line+1) != nil
	}
}

// unnamedRunReader names a script other than uri that reads name without
// declaring it, when code that sees a variable of p (of the script, when
// p is nil) runs a script by a name this server cannot read
// (providers.UnnamedRuns): in this file within p's reach, or in a file it
// runs, files. That script may be the one run (the SSL runner: 1 before,
// "Variable [nA] is undefined!" after `CreateUdObject("App." + sT)` reaches
// a constructor reading nA). "" when there is no such run or script.
func (s *SSLServer) unnamedRunReader(uri string, cache *DocumentCache, p *parser.ProcedureInfo, files []string, name string) string {
	s.unboundOf(uri, cache)
	within := reachOf(cache, p)
	hasInlineUnnamed := false
	if unnamedBlocks := providers.InlineBlocksWithUnnamedRuns(cache.Tokens); len(unnamedBlocks) > 0 {
		for _, other := range append(slices.Clone(files), s.runsWith(uri)...) {
			if s.fetchesInlineBlock(other, unnamedBlocks) {
				hasInlineUnnamed = true
				break
			}
		}
	}
	peers := append(slices.Clone(files), s.runsWith(uri)...)
	if !hasInlineUnnamed {
		if s.groupHasInlineFetcher(uri, peers) {
			group := append([]string{uri}, peers...)
			owners := append(slices.Clone(peers), s.inlineOwnersFor(uri, group)...)
			for _, owner := range owners {
				if owner == uri {
					continue
				}
				if otherBlocks := providers.InlineBlocksWithUnnamedRuns(s.tokensOf(owner)); len(otherBlocks) > 0 {
					if slices.ContainsFunc(group, func(f string) bool { return s.fetchesInlineBlock(f, otherBlocks) }) {
						hasInlineUnnamed = true
						break
					}
				}
			}
		}
	}
	if !hasInlineUnnamed &&
		!slices.ContainsFunc(cache.unnamed, func(l int) bool { return within == nil || within(l, -1) }) &&
		!slices.ContainsFunc(peers, func(f string) bool {
			return s.fileDoes(f, func(c *DocumentCache) bool { return len(c.unnamed) > 0 }, func(f *FileSymbols) bool { return len(f.UnnamedRuns) > 0 })
		}) {
		return ""
	}
	lower := strings.ToLower(name)
	return keptAnswer(s, "free "+uri+" "+lower, func() string {
		var readers []string
		open := s.documents.OpenURIs()
		for u := range open {
			if u != uri && s.workspaceIndex.Indexable(u) && s.readsUnbound(u, name, providers.UnboundRead) {
				readers = append(readers, u)
			}
		}
		s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
			if _, isOpen := open[f.URI]; !isOpen && f.URI != uri && f.UnboundNames[lower]&providers.UnboundRead != 0 {
				readers = append(readers, f.URI)
			}
			return false
		})
		if len(readers) == 0 {
			return ""
		}
		return s.scriptName(slices.Min(readers))
	})
}

// runsWhereRun reports whether a place (0-based; char -1 for the line)
// lies in code that runs where it is run, not where it is written: a code
// block, which runs where Eval is, or an inline-code body ExecUdf runs.
// A call there may be made from any procedure (the SSL runner).
func runsWhereRun(tokens []lexer.Token) func(line, char int) bool {
	inline := providers.InlineBodyAt(tokens)
	inlineLine := providers.InlineCodeLines(tokens)
	var blocks []providers.Range
	var regionLines map[int]bool
	for _, t := range tokens {
		switch t.Type {
		case lexer.TokenCodeBlock:
			end, endChar := t.Line-1, t.Column-1+utf8.RuneCountInString(t.Text)
			if nl := strings.LastIndex(t.Text, "\n"); nl >= 0 {
				end += strings.Count(t.Text, "\n")
				endChar = utf8.RuneCountInString(t.Text[nl+1:])
			}
			blocks = append(blocks, providers.Range{Start: providers.Position{Line: t.Line - 1, Character: t.Column - 1}, End: providers.Position{Line: end, Character: endChar}})
		case lexer.TokenRegionBody:
			if regionLines == nil {
				regionLines = map[int]bool{}
			}
			end := t.Line - 1 + strings.Count(t.Text, "\n")
			for l := t.Line - 1; l <= end; l++ {
				regionLines[l] = true
			}
		}
	}
	return func(line, char int) bool {
		if regionLines[line] {
			return true
		}
		if char >= 0 {
			if inline(providers.Position{Line: line, Character: char}) {
				return true
			}
		} else if inlineLine(line + 1) {
			return true
		}
		for _, b := range blocks {
			if line < b.Start.Line || line > b.End.Line {
				continue
			}
			if char < 0 && b.Start.Line < line && line < b.End.Line {
				return true
			}
			if char >= 0 && (line > b.Start.Line || char >= b.Start.Character) && (line < b.End.Line || char < b.End.Character) {
				return true
			}
		}
		return false
	}
}

// passesOn is providers.RenamePassesOn, kept for the request.
func (s *SSLServer) passesOn(uri, content string, cache *DocumentCache, line, column int) bool {
	return keptAnswer(s, fmt.Sprintf("passes %s %d %d", uri, line, column), func() bool {
		return providers.RenamePassesOn(content, line, column, cache.Procedures, cache.Variables)
	})
}

// readByAFileRun refuses renaming a variable of the file at uri that one
// of files, the files it runs, reads without declaring it.
func (s *SSLServer) readByAFileRun(uri string, tokens []lexer.Token, word string, files []string) error {
	for _, other := range files {
		if s.readsUnbound(other, word, providers.UnboundRead) {
			return fmt.Errorf("cannot rename: %s, which this script runs, reads '%s' without declaring it, so it may take this one; rename does not edit that script", s.scriptName(other), word)
		}
		// Its :PUBLIC outlives the run (the SSL runner: 6, 5 from there
		// and 1 here), and this script may read that one.
		if s.readsUnbound(other, word, providers.UnboundPublic) {
			return fmt.Errorf("cannot rename: %s, which this script runs, declares '%s' :PUBLIC, and this script may read that one once it has run; rename does not edit that script", s.scriptName(other), word)
		}
	}
	// GetByName(sName) or ExecUdf(sCode) in a script run from here, or
	// joined to this one by :INCLUDE, looks up or runs the text it is
	// handed, which a string here may hold (the SSL runner: 107 before,
	// "Variable [w] is undefined!" after `w` is renamed beside
	// `DoProc("Au", {"w + 1"})`). The runner's own strings are reads of it.
	near := append(slices.Clone(files), s.runsWith(uri)...)
	if i := slices.IndexFunc(near, s.buildsText); i >= 0 && providers.StringsMayName(tokens, strings.ToLower(word)) {
		return fmt.Errorf("cannot rename: %s, which this script runs or is joined to, runs or looks up text it is given (ExecUdf, GetByName and the like), and a string here may hold '%s'; rename does not edit that", s.scriptName(near[i]), word)
	}
	lower := strings.ToLower(word)
	for _, other := range near {
		if s.buildsText(other) && s.stringsMayName(other, lower) {
			return fmt.Errorf("cannot rename: %s, which this script runs or is joined to, runs or looks up text it builds (ExecUdf, GetByName and the like), which may build '%s' and read this variable; rename does not edit that script", s.scriptName(other), word)
		}
	}
	if i := slices.IndexFunc(near, s.buildsText); i >= 0 {
		for _, other := range near {
			if other != near[i] && s.stringsMayName(other, lower) {
				return fmt.Errorf("cannot rename: %s, which this script runs or is joined to, runs or looks up text it is given (ExecUdf, GetByName and the like), and a string in %s may hold '%s'; rename does not edit that", s.scriptName(near[i]), s.scriptName(other), word)
			}
		}
	}
	if buildBlocks := providers.InlineBlocksBuildingText(tokens); len(buildBlocks) > 0 {
		for _, other := range near {
			if s.fetchesInlineBlock(other, buildBlocks) && (providers.StringsMayName(tokens, lower) || slices.ContainsFunc(near, func(f string) bool { return s.stringsMayName(f, lower) })) {
				return fmt.Errorf("cannot rename: %s, which this script runs or is joined to, may fetch a :BEGININLINECODE body of this file that looks up text it builds (ExecUdf, GetByName and the like), which may hold '%s'; rename does not edit that", s.scriptName(other), word)
			}
		}
	}
	if owner := s.fetchedGroupInlineNaming(uri, near, lower); owner != "" {
		return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of %s that is fetched with GetInlineCode in this run, where it may read this variable; rename does not edit that script", word, s.scriptName(owner))
	}
	if owner := s.fetchedGroupInlineBuilds(uri, tokens, near, lower); owner != "" {
		return fmt.Errorf("cannot rename: a :BEGININLINECODE body of %s fetched with GetInlineCode in this run looks up text it builds (ExecUdf, GetByName and the like), which may hold '%s'; rename does not edit that script", s.scriptName(owner), word)
	}
	// A script open and never saved is no target the index knows, so
	// whether this one runs it is unknown: one that reads the name is a
	// refusal, where a rename it was reached by breaks once it is saved.
	for other := range s.documents.OpenURIs() {
		if other == uri || !s.workspaceIndex.Indexable(other) {
			continue
		}
		if _, indexed := s.workspaceIndex.FileSymbolsFor(other); !indexed && s.readsUnbound(other, word, providers.UnboundRead) {
			return fmt.Errorf("cannot rename: %s is open and not saved, so whether this script runs it is unknown, and it reads '%s' without declaring it; save it and try again", s.scriptName(other), word)
		} else if !indexed && s.readsUnbound(other, word, providers.UnboundPublic) {
			return fmt.Errorf("cannot rename: %s is open and not saved, so whether this script runs it is unknown, and it declares '%s' :PUBLIC; save it and try again", s.scriptName(other), word)
		}
	}
	return nil
}

// readsUnbound reports whether the file at uri reads word where no
// variable of its own has it (providers.UnboundNames): from the open
// buffer, worked out once a version, or from the index, in one of the
// ways in how. A file neither open nor indexed counts as reading it.
func (s *SSLServer) readsUnbound(uri, word string, how providers.Unbound) bool {
	lower := strings.ToLower(word)
	if s.documents.IsOpen(uri) {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		s.unboundOf(uri, cache)
		return cache.unbound[lower]&how != 0
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return fs.UnboundNames[lower]&how != 0
	}
	return true
}

// unboundOf works out an open document's unbound names, and whether it
// builds text, once a version.
func (s *SSLServer) unboundOf(uri string, cache *DocumentCache) {
	cache.unboundOnce.Do(func() {
		cache.unbound, cache.topNames = providers.UnboundNames(cache.Tokens, cache.Procedures, cache.Variables)
		cache.buildsText = providers.BuildsText(cache.Tokens)
		cache.unnamed = providers.UnnamedRuns(cache.Tokens)
		cache.runsPassed = providers.RunsPassedCode(cache.Tokens)
		cache.strings = providers.StringNamesOf(cache.Tokens)
	})
}

// textRunWhereSeen reports whether code of the open file that may see the
// variable def runs or looks up text built where it runs
// (providers.BuildsText).
func (s *SSLServer) textRunWhereSeen(uri string, cache *DocumentCache, def *providers.Location, word string) bool {
	s.unboundOf(uri, cache)
	p := ownedBy(cache, def, word)
	if p != nil && s.passedRunWhereSeen(uri, cache, def, word) {
		p = nil
	}
	if seenDoes(cache, def, word, cache.buildsText, providers.BuildsText) ||
		slices.ContainsFunc(s.includedBy(uri), s.buildsText) ||
		slices.ContainsFunc(s.filesRunByProcedure(uri, cache, p), s.buildsText) {
		return true
	}
	if p == nil && cache.buildsText {
		return true
	}
	return s.fetchesInlineBuildingTextWhereSeen(uri, cache, def, word)
}

func (s *SSLServer) fetchesInlineBuildingTextWhereSeen(uri string, cache *DocumentCache, def *providers.Location, word string) bool {
	p := ownedBy(cache, def, word)
	if p != nil && s.passedRunWhereSeen(uri, cache, def, word) {
		p = nil
	}
	var fetchers []string
	if s.hasAnyInlineFetch(uri) && (p == nil || seenDoes(cache, def, word, true, providers.HasInlineFetch)) {
		fetchers = append(fetchers, uri)
	}
	for _, inc := range s.includedBy(uri) {
		if inc != uri && s.hasAnyInlineFetch(inc) && !slices.Contains(fetchers, inc) {
			fetchers = append(fetchers, inc)
		}
	}
	for _, called := range s.filesRunByProcedure(uri, cache, p) {
		if called != uri && s.hasAnyInlineFetch(called) && !slices.Contains(fetchers, called) {
			fetchers = append(fetchers, called)
		}
	}
	if len(fetchers) == 0 {
		return false
	}
	near := append(slices.Clone(s.filesRunByProcedure(uri, cache, nil)), s.runsWith(uri)...)
	owners := append(append([]string{uri}, near...), s.inlineOwnersFor(uri, fetchers)...)
	seenOwner := map[string]bool{}
	for _, owner := range owners {
		if seenOwner[owner] {
			continue
		}
		seenOwner[owner] = true
		buildBlocks := providers.InlineBlocksBuildingText(s.tokensOf(owner))
		if len(buildBlocks) == 0 {
			continue
		}
		for _, fetcher := range fetchers {
			if owner == uri && fetcher == uri {
				continue
			}
			if s.fetchesInlineBlock(fetcher, buildBlocks) {
				return true
			}
		}
	}
	return false
}

// textReaching refuses renaming word, the variable def, from or to name,
// where text this script runs or looks up (ExecUdf(s), GetByName(s)) may
// hold name and comes from elsewhere: returned by a script run from here
// or joined to this one, or handed in by a script that runs this one
// (the SSL runner: 107 before, 13 after `v1` becomes `w` where
// `ExecUdf(s)` runs the "w + 1" a caller passes; 1, then "Variable [nK]
// is undefined!" after renaming the `nK` it reads). Text a caller only
// passes on from further up is not followed. Only text run where this
// variable is seen counts: in its procedure or one that procedure runs.
func (s *SSLServer) textReaching(uri string, cache *DocumentCache, def *providers.Location, word, name string) error {
	if !s.textRunWhereSeen(uri, cache, def, word) {
		if s.passedRunWhereSeen(uri, cache, def, word) {
			return s.passedTextReaching(uri, cache, name)
		}
		return nil
	}
	lower := strings.ToLower(name)
	for _, other := range append(s.runsWith(uri), s.filesRunByProcedure(uri, cache, nil)...) {
		if s.stringsMayName(other, lower) {
			return fmt.Errorf("cannot rename: this script runs or looks up text it is given (ExecUdf, GetByName and the like), and a string in %s may hold '%s', which reads this variable; rename does not edit that", s.scriptName(other), name)
		}
	}
	// Only a script run from elsewhere is handed text; most are not, and
	// both names ask.
	procs := procedureNames(cache)
	hasRunner := keptAnswer(s, "runner "+uri, func() string { return s.runFromElsewhere(uri, procs, true, "", "") }) != ""
	if !hasRunner {
		hasRunner = keptAnswer(s, "incrunner "+uri, func() string { return s.runThroughIncluders(uri, procs, true, "") }) != ""
	}
	if hasRunner {
		if runner := s.runFromElsewhere(uri, procs, true, "", lower); runner != "" {
			return fmt.Errorf("cannot rename: this script runs or looks up text it is given (ExecUdf, GetByName and the like), and %s runs it and may hand it text that holds '%s', which reads this variable; rename does not edit that", runner, name)
		}
		if runner := s.runThroughIncluders(uri, procs, true, lower); runner != "" {
			return fmt.Errorf("cannot rename: this script runs or looks up text it is given (ExecUdf, GetByName and the like), and %s runs a script joined to this one by :INCLUDE and may hand it text that holds '%s', which reads this variable; rename does not edit that", runner, name)
		}
		// Text kept in a :PUBLIC lasts the rest of the run: any script that
		// keeps one may have left it (the SSL runner: 1, then "Variable [nK]
		// is undefined!" where a script run earlier keeps "nK + 1").
		if keeper := s.publicKeeper(uri, lower); keeper != "" {
			return fmt.Errorf("cannot rename: this script runs or looks up text it is given (ExecUdf, GetByName and the like), and %s keeps text that may hold '%s' in a :PUBLIC, which outlives it; rename does not edit that", keeper, name)
		}
	}
	if s.passedRunWhereSeen(uri, cache, def, word) {
		return s.passedTextReaching(uri, cache, name)
	}
	return nil
}

// runThroughIncluders names a script that runs an :INCLUDEr of uri (at any
// level), where a call target names the includer (and may resolve either to
// uri via ResolveDispatchTarget's :INCLUDE lookup, or to the includer's own
// entry/procedures); when spells is non-empty, only a caller whose strings
// may hold spells.
func (s *SSLServer) runThroughIncluders(uri string, procs []string, top bool, spells string) string {
	rev := s.includers()
	seen := map[string]bool{uri: true}
	var incList []string
	for queue := []string{uri}; len(queue) > 0; queue = queue[1:] {
		for _, inc := range rev[queue[0]] {
			if !seen[inc] {
				seen[inc] = true
				incList = append(incList, inc)
				queue = append(queue, inc)
			}
		}
	}
	if len(incList) == 0 {
		return ""
	}
	slices.Sort(incList)
	var names []string
	incProcs := map[string][]string{}
	incIsClass := map[string]bool{}
	hasClassInc := false
	for _, inc := range incList {
		if fs, ok := s.workspaceIndex.FileSymbolsFor(inc); ok && fs.ScriptName != "" {
			if ln := strings.ToLower(fs.ScriptName); !slices.Contains(names, ln) {
				names = append(names, ln)
			}
			incIsClass[inc] = fs.IsClass
			incProcs[inc] = s.procedureNamesOf(inc)
			if fs.IsClass {
				hasClassInc = true
				for _, p := range incProcs[inc] {
					if lp := strings.ToLower(p); lp != "" && !slices.Contains(names, lp) {
						names = append(names, lp)
					}
				}
			}
		}
	}
	if hasClassInc {
		for _, p := range procs {
			if lp := strings.ToLower(p); lp != "" && !slices.Contains(names, lp) {
				names = append(names, lp)
			}
		}
	}
	if len(names) == 0 {
		return ""
	}
	reach := s.requestReach()
	fsURI, _ := s.workspaceIndex.FileSymbolsFor(uri)
	mayRun := func(calls []IndexedCallSite, loose []providers.LooseTarget, sites ...[]providers.ClassSite) bool {
		if len(loose) > 0 {
			return true
		}
		for _, name := range names {
			if slices.ContainsFunc(calls, func(c IndexedCallSite) bool { return holdsFold(c.Raw, name) }) {
				return true
			}
			for _, list := range sites {
				if slices.ContainsFunc(list, func(c providers.ClassSite) bool {
					return holdsFold(c.Raw, name) || holdsFold(c.Class, name) || holdsFold(c.Method, name)
				}) {
					return true
				}
			}
		}
		return false
	}
	open := s.documents.OpenURIs()
	var candidates []string
	for u := range open {
		if u != uri {
			candidates = append(candidates, u)
		}
	}
	s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
		if _, isOpen := open[f.URI]; !isOpen && f.URI != uri {
			if len(f.LooseTargets) > 0 || slices.ContainsFunc(names, func(name string) bool { return strings.Contains(f.RunText, name) }) {
				candidates = append(candidates, f.URI)
			}
		}
		return false
	})
	slices.Sort(candidates)
	for _, cand := range candidates {
		calls, loose, classes := s.runSites(cand)
		if !mayRun(calls, loose, classes) {
			continue
		}
		if spells != "" && !s.stringsMayName(cand, spells) {
			continue
		}
		hit := false
		s.runTargets(cand, calls, loose, classes, reach, func(r IndexResolution) {
			if r.URI == uri && ((fsURI != nil && fsURI.IsClass) || (r.IsEntry && top) || slices.ContainsFunc(procs, func(p string) bool { return strings.EqualFold(p, r.ProcName) })) {
				hit = true
				return
			}
			if ip, ok := incProcs[r.URI]; ok && (incIsClass[r.URI] || r.IsEntry || slices.ContainsFunc(ip, func(p string) bool { return strings.EqualFold(p, r.ProcName) })) {
				hit = true
			}
		})
		if hit {
			return s.scriptName(cand)
		}
	}
	return ""
}

// fetchesBuildingInline reports whether fetcher (other than uri) fetches a
// :BEGININLINECODE block that builds/looks up dynamic text.
func (s *SSLServer) fetchesBuildingInline(uri, fetcher string) bool {
	if !s.hasAnyInlineFetch(fetcher) {
		return false
	}
	owners := s.inlineOwnersFor(uri, []string{fetcher})
	if !slices.Contains(owners, uri) {
		owners = append(owners, uri)
	}
	for _, owner := range owners {
		if buildBlocks := providers.InlineBlocksBuildingText(s.tokensOf(owner)); len(buildBlocks) > 0 && s.fetchesInlineBlock(fetcher, buildBlocks) {
			return true
		}
	}
	return false
}

// passedTextReaching refuses renaming when code seeing this variable executes
// passed SQL/blocks (passedRunWhereSeen) and a caller reaching uri (or a
// :PUBLIC keeper) may pass in dynamic-lookup code/SQL (GetByName, ExecUdf,
// or a fetched InlineBlocksBuildingText block) while a string in the reaching
// call group holds name.
func (s *SSLServer) passedTextReaching(uri string, cache *DocumentCache, name string) error {
	builders := keptAnswer(s, "textbuilders "+uri, func() []string {
		var out []string
		open := s.documents.OpenURIs()
		for u := range open {
			if u != uri && (s.buildsText(u) || s.fetchesBuildingInline(uri, u)) {
				out = append(out, u)
			}
		}
		s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
			if _, isOpen := open[f.URI]; !isOpen && f.URI != uri && (f.BuildsText || s.fetchesBuildingInline(uri, f.URI)) {
				out = append(out, f.URI)
			}
			return false
		})
		slices.Sort(out)
		return out
	})
	if len(builders) == 0 {
		return nil
	}
	lower := strings.ToLower(name)
	procs := procedureNames(cache)
	reads := s.unboundReads(uri)
	hasAnyRunner := func() bool {
		if keptAnswer(s, "runner "+uri, func() string { return s.runFromElsewhere(uri, procs, true, "", "") }) != "" {
			return true
		}
		return keptAnswer(s, "incrunner "+uri, func() string { return s.runThroughIncluders(uri, procs, true, "") }) != ""
	}
	nameReachable := func(b string, reached map[string]bool) bool {
		if s.stringsMayName(b, lower) || providers.StringsMayName(cache.Tokens, lower) {
			return true
		}
		for f := range reached {
			if f != uri && s.stringsMayName(f, lower) {
				return true
			}
		}
		for _, other := range append(s.runsWith(uri), s.filesRunByProcedure(uri, cache, nil)...) {
			if s.stringsMayName(other, lower) {
				return true
			}
		}
		if s.hasAnyInlineFetch(b) {
			for _, owner := range s.inlineOwnersFor(uri, []string{b}) {
				if s.stringsMayName(owner, lower) {
					return true
				}
			}
		}
		if s.runFromElsewhere(uri, procs, true, "", lower) != "" || s.runThroughIncluders(uri, procs, true, lower) != "" {
			return true
		}
		return s.publicKeeper(uri, lower) != ""
	}
	for _, b := range builders {
		if s.keepsFor(b, reads) && hasAnyRunner() {
			if nameReachable(b, nil) {
				return fmt.Errorf("cannot rename: %s keeps dynamic-lookup code or SQL (ExecUdf, GetByName and the like) in a :PUBLIC, where a string may hold '%s' and access this variable; rename does not edit that", s.scriptName(b), name)
			}
		}
		visited := map[string]bool{b: true}
		hits := false
		for work := []string{b}; len(work) > 0; work = work[1:] {
			for _, next := range [][]string{s.includedBy(work[0]), s.runsDirectly(work[0])} {
				for _, t := range next {
					if t == uri {
						hits = true
					}
					if !visited[t] {
						visited[t] = true
						work = append(work, t)
					}
				}
			}
		}
		if hits && nameReachable(b, visited) {
			return fmt.Errorf("cannot rename: %s may pass dynamic-lookup code or SQL (ExecUdf, GetByName and the like) to this script, where a string may hold '%s' and access this variable; rename does not edit that", s.scriptName(b), name)
		}
	}
	// 3-file common-caller factory pattern: an orchestrator reaching uri calls
	// a helper builder (t != o) that returns dynamic SQL, a code block, or a
	// fetched inline template and passes it to uri.
	builderSet := make(map[string]bool, len(builders))
	for _, b := range builders {
		builderSet[b] = true
	}
	for _, o := range s.callersReaching(uri) {
		visited := map[string]bool{o: true}
		var matchedBuilders []string
		for work := []string{o}; len(work) > 0; work = work[1:] {
			for _, next := range [][]string{s.includedBy(work[0]), s.runsDirectly(work[0])} {
				for _, t := range next {
					if t == uri {
						continue
					}
					if t != o && builderSet[t] && !slices.Contains(matchedBuilders, t) {
						matchedBuilders = append(matchedBuilders, t)
					}
					if !visited[t] {
						visited[t] = true
						work = append(work, t)
					}
				}
			}
		}
		slices.Sort(matchedBuilders)
		for _, mb := range matchedBuilders {
			if nameReachable(mb, visited) {
				return fmt.Errorf("cannot rename: %s may return dynamic-lookup code or SQL (ExecUdf, GetByName and the like) via %s to this script, where a string may hold '%s' and access this variable; rename does not edit that", s.scriptName(mb), s.scriptName(o), name)
			}
		}
	}
	return nil
}

// publicKeeper names a script other than uri that declares :PUBLIC a name
// uri reads without declaring, and whose strings may hold lower; "" when
// none does.
func (s *SSLServer) publicKeeper(uri, lower string) string {
	reads := s.unboundReads(uri)
	if len(reads) == 0 {
		return ""
	}
	var out []string
	open := s.documents.OpenURIs()
	for u := range open {
		if u != uri && s.keepsFor(u, reads) && s.stringsMayName(u, lower) {
			out = append(out, u)
		}
	}
	for _, r := range reads {
		for _, u := range s.workspaceIndex.PublicDeclarers(r) {
			if _, isOpen := open[u]; !isOpen && u != uri && !slices.Contains(out, u) && s.stringsMayName(u, lower) {
				out = append(out, u)
			}
		}
	}
	if len(out) == 0 {
		return ""
	}
	return s.scriptName(slices.Min(out))
}

// passedRunWhereSeen reports whether code that may see the variable def
// runs a code block or SQL text it does not write there
// (providers.RunsPassedCode): of the open file, of a script it brings in
// with :INCLUDE, whose procedures it calls by their bare names, or of a
// file that code runs. Only there may a block another script passes in
// read it (the SSL runner: 101 before, 2 after renaming the variable of a
// procedure that runs `Eval(bF, 1)`; 1, then "Variable [nK] is
// undefined!" where it hands the block to an included procedure).
func (s *SSLServer) passedRunWhereSeen(uri string, cache *DocumentCache, def *providers.Location, word string) bool {
	s.unboundOf(uri, cache)
	return seenDoes(cache, def, word, cache.runsPassed, providers.RunsPassedCode) ||
		slices.ContainsFunc(s.includedBy(uri), s.runsPassed) ||
		slices.ContainsFunc(s.filesRunByProcedure(uri, cache, ownedBy(cache, def, word)), s.runsPassed)
}

// seenDoes reports whether does holds for the code of cache that may see
// the variable def: any of the file for a script's own, the procedures
// its procedure reaches for a procedure's. whole is does of the whole
// file, worked out once a version.
func seenDoes(cache *DocumentCache, def *providers.Location, word string, whole bool, does func([]lexer.Token) bool) bool {
	if !whole {
		return false
	}
	p := ownedBy(cache, def, word)
	if p == nil {
		return true
	}
	reached := providers.ProceduresReachedFrom(cache.Tokens, cache.Procedures, p.StartLine)
	filtered := slices.DeleteFunc(slices.Clone(cache.Tokens), func(t lexer.Token) bool {
		return parser.FindProcedureAtLine(reached, t.Line) == nil
	})
	return does(filtered) || providers.RunsPassedCode(filtered)
}

// stringsMayName is providers.StringsMayName of the file at uri, open or
// indexed, its strings read once a version; a file neither is read now.
// When uri fetches an external :BEGININLINECODE block whose body names lower,
// that counts too.
func (s *SSLServer) stringsMayName(uri, lower string) bool {
	if s.documents.IsOpen(uri) {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		s.unboundOf(uri, cache)
		if cache.strings.MayName(lower) {
			return true
		}
	} else if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		if fs.StringNames.MayName(lower) {
			return true
		}
	} else if providers.StringsMayName(lexer.NewLexer(s.documentText(uri)).Tokenize(), lower) {
		return true
	}
	return s.fetchedInlineMayName(uri, lower)
}

// fetchedInlineMayName reports whether uri fetches an external :BEGININLINECODE
// block defined in another workspace script whose body may name lower.
func (s *SSLServer) fetchedInlineMayName(uri, lower string) bool {
	if !s.hasAnyInlineFetch(uri) {
		return false
	}
	return keptAnswer(s, "finline "+uri+"\x00"+lower, func() bool {
		for _, owner := range s.inlineOwnersFor("", []string{uri}) {
			if blocks, _ := providers.InlineBlocksNaming(s.tokensOf(owner), lower); len(blocks) > 0 && s.fetchesInlineBlock(uri, blocks) {
				return true
			}
		}
		return false
	})
}

// tokensOf is the tokens of the file at uri, open or on disk, kept for
// the request.
func (s *SSLServer) tokensOf(uri string) []lexer.Token {
	return keptAnswer(s, "tokens "+uri, func() []lexer.Token {
		if s.documents.IsOpen(uri) {
			return s.documents.ParseDocument(uri, s.documentVersion[uri]).Tokens
		}
		return lexer.NewLexer(s.documentText(uri)).Tokenize()
	})
}

// buildsText reports whether the file at uri runs or looks up text built
// where it runs (providers.BuildsText): text a caller may hand it.
func (s *SSLServer) buildsText(uri string) bool {
	return s.fileDoes(uri, func(c *DocumentCache) bool { return c.buildsText }, func(f *FileSymbols) bool { return f.BuildsText })
}

// runsPassed reports whether the file at uri runs a code block or SQL
// text it does not write there (providers.RunsPassedCode): one a caller
// may hand it.
func (s *SSLServer) runsPassed(uri string) bool {
	return s.fileDoes(uri, func(c *DocumentCache) bool { return c.runsPassed }, func(f *FileSymbols) bool { return f.RunsPassed })
}

// fileDoes is what open says of the file at uri when it is open, worked
// out once a version, or what indexed says of it; a file neither open nor
// indexed counts as doing it.
func (s *SSLServer) fileDoes(uri string, open func(*DocumentCache) bool, indexed func(*FileSymbols) bool) bool {
	if s.documents.IsOpen(uri) {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		s.unboundOf(uri, cache)
		return open(cache)
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return indexed(fs)
	}
	return true
}

// runsWith returns the scripts that run together with the one at uri:
// what it includes, the scripts that include it at any level, and what
// each of those includes, through every level. A bare `:INCLUDE Name;`
// joins every script of that name, and a target that names more than
// one file joins all of them: for a rename, a script too many costs a
// refusal, a script too few a broken run.
func (s *SSLServer) runsWith(uri string) []string {
	return keptAnswer(s, "with "+uri, func() []string { return s.joinedScripts(uri) })
}

// joinedScripts is runsWith, worked out.
func (s *SSLServer) joinedScripts(uri string) []string {
	rev := s.includers()
	tops := map[string]bool{uri: true}
	for up := []string{uri}; len(up) > 0; up = up[1:] {
		for _, includer := range rev[up[0]] {
			if !tops[includer] {
				tops[includer] = true
				up = append(up, includer)
			}
		}
	}
	seen := map[string]bool{uri: true}
	var out []string
	var down func(u string)
	down = func(u string) {
		f, ok := s.fileProceduresOf(u)
		if !ok {
			return
		}
		for _, target := range f.includes {
			for _, res := range s.workspaceIndex.ResolveIncludeTarget(target) {
				if !seen[res.URI] {
					seen[res.URI] = true
					out = append(out, res.URI)
					down(res.URI)
				}
			}
		}
	}
	for top := range tops {
		if !seen[top] {
			seen[top] = true
			out = append(out, top)
		}
		down(top)
	}
	slices.Sort(out)
	return out
}

// namesVariable reports whether the script at uri names word as a
// variable that is not one of its procedures' own: outside every
// procedure, declared :PUBLIC, or read in a procedure before it takes or
// declares it (providers.UnboundNames: a :DECLARE in a branch, or after
// the read, binds no read before it; the SSL runner: 11 before,
// "Variable [nC] is undefined!" after). A member name, the name on
// :PROCEDURE and a procedure's own variable are not counted: the SSL
// runner gives the same result after a rename that only they share.
// A script that cannot be read counts as naming it.
func (s *SSLServer) namesVariable(uri, word string) bool {
	lower := strings.ToLower(word)
	if s.documents.IsOpen(uri) {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		s.unboundOf(uri, cache)
		return cache.topNames[lower] || cache.unbound[lower]&(providers.UnboundRead|providers.UnboundPublic) != 0
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return fs.TopNames[lower] || fs.UnboundNames[lower]&(providers.UnboundRead|providers.UnboundPublic) != 0
	}
	return true
}

// scriptName names the script at uri for a message.
func (s *SSLServer) scriptName(uri string) string {
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return "'" + scriptDisplayName(fs) + "'"
	}
	return "another script"
}

// variableNameTakenByInclude refuses a variable renamed to a name a
// script run together with this one shares (declares outside its
// procedures, declares :PUBLIC, or reads without declaring): the two
// would be one variable, and the SSL runner gives [1, 2] where it gave
// [1, 101].
func (s *SSLServer) variableNameTakenByInclude(uri, content string, cache *DocumentCache, line, column int, newName string) error {
	if s.workspaceIndex == nil {
		return nil
	}
	word := lexer.GetWordAtPosition(content, line, column)
	if word == "" || strings.EqualFold(word, newName) || isProcedureRenameCursor(cache, content, word, line, column) {
		return nil
	}
	def := providers.FindDefinition(content, line, column, uri, cache.Procedures, cache.Variables)
	// A procedure's parameter or local is its own: a variable a joined
	// script declares of the new name stays apart from it (the SSL runner
	// gives 15 before and after `nV` becomes `nTotal` there). A read there
	// that declares nothing finds it where the procedure runs that code
	// (47 before, 63 after `n` becomes `k` in a procedure that calls one).
	own := def != nil && def.URI == uri && ownedBy(cache, def, word) != nil
	for _, other := range s.runsWith(uri) {
		if !own && s.namesVariable(other, newName) {
			return fmt.Errorf("cannot rename: '%s' is a variable of %s, a script this one brings in with :INCLUDE or that brings it in, and the two would be one variable", newName, s.scriptName(other))
		}
		if own && s.readsUnbound(other, newName, providers.UnboundRead) {
			return fmt.Errorf("cannot rename: %s, a script this one brings in with :INCLUDE or that brings it in, reads '%s' without declaring it, so where this procedure runs it, it would find this variable; rename does not edit that script", s.scriptName(other), newName)
		}
	}
	// A script that runs, directly or not, where this variable is seen,
	// and reads the new name without declaring it, would find this one:
	// a procedure's own is seen in what that procedure runs, the script's
	// own and a :PUBLIC in what the script runs.
	if def == nil || def.URI != uri {
		return nil
	}
	if isPublic(cache, word) {
		if err := s.publicShared(uri, cache, word, newName); err != nil {
			return err
		}
	}
	if err := s.passedOut(uri, content, cache, line, column, word, newName); err != nil {
		return err
	}
	// A code block or `?name?` string another file passes in that reads
	// the new name would read this variable where it runs: through
	// :INCLUDE, a run of this script or of one between (the SSL runner: 7
	// before, 2 after `k` becomes `v1` in the script a block reading `v1`
	// is passed to), or a call of a method this class or a parent has;
	// only where code that sees this variable runs what it is handed.
	if s.passedRunWhereSeen(uri, cache, def, word) {
		if by := s.passerReaching(uri, procedureNames(cache), newName); by != "" {
			return fmt.Errorf("cannot rename: %s may pass in a code block or `?name?` string that reads '%s', which would read this variable where it runs; rename does not edit that", by, newName)
		}
		for _, other := range append(slices.Clone(s.runsWith(uri)), s.filesRunByProcedure(uri, cache, nil)...) {
			if other != uri && s.readsUnbound(other, newName, providers.UnboundPassed) {
				return fmt.Errorf("cannot rename: a code block or `?name?` string in %s reads '%s' and may be passed to this script or returned to it, where it would find this variable; rename does not edit that script", s.scriptName(other), newName)
			}
		}
	}
	if err := s.textReaching(uri, cache, def, word, newName); err != nil {
		return err
	}
	who, p := "this procedure", ownedBy(cache, def, word)
	if p == nil {
		who = "this script"
	}
	files := s.filesRunByProcedure(uri, cache, p)
	if blocks, _ := providers.InlineBlocksNaming(cache.Tokens, strings.ToLower(newName)); blocks != nil {
		for _, other := range files {
			if s.fetchesInlineBlock(other, blocks) {
				return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of this file that %s may fetch with GetInlineCode while %s runs it, where it would find this variable; rename does not edit that", newName, s.scriptName(other), who)
			}
		}
		for _, other := range s.runsWith(uri) {
			if s.fetchesInlineBlock(other, blocks) {
				return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of this file that %s, a script joined to this one by :INCLUDE, may fetch with GetInlineCode, where it would find this variable; rename does not edit that", newName, s.scriptName(other))
			}
		}
		s.unboundOf(uri, cache)
		within := reachOf(cache, p)
		hasUnnamed := slices.ContainsFunc(cache.unnamed, func(l int) bool { return within == nil || within(l, -1) }) ||
			slices.ContainsFunc(append(slices.Clone(files), s.runsWith(uri)...), func(f string) bool {
				return s.fileDoes(f, func(c *DocumentCache) bool { return len(c.unnamed) > 0 }, func(f *FileSymbols) bool { return len(f.UnnamedRuns) > 0 })
			}) || s.hasGroupInlineUnnamed(uri, cache, files)
		if !hasUnnamed && p != nil && s.passedRunWhereSeen(uri, cache, def, word) {
			if len(cache.unnamed) > 0 {
				hasUnnamed = true
			} else if allFiles := s.filesRunByProcedure(uri, cache, nil); len(allFiles) > len(files) {
				hasUnnamed = slices.ContainsFunc(allFiles, func(f string) bool {
					return s.fileDoes(f, func(c *DocumentCache) bool { return len(c.unnamed) > 0 }, func(f *FileSymbols) bool { return len(f.UnnamedRuns) > 0 })
				}) || s.hasGroupInlineUnnamed(uri, cache, allFiles)
			}
		}
		if isPublic(cache, word) || hasUnnamed {
			if fetcher := s.fetcherOf(uri, blocks); fetcher != "" {
				return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of this file that %s may fetch with GetInlineCode while this variable is in scope; rename does not edit that", newName, s.scriptName(fetcher))
			}
		}
	}
	for _, other := range files {
		if s.readsUnbound(other, newName, providers.UnboundRead) {
			return fmt.Errorf("cannot rename: %s, which %s runs, reads '%s' without declaring it, so it would find this variable; rename does not edit that script", s.scriptName(other), who, newName)
		}
		// Its :PUBLIC of the name would take this variable on (the SSL
		// runner: 3, then 7).
		if s.readsUnbound(other, newName, providers.UnboundPublic) {
			return fmt.Errorf("cannot rename: %s, which %s runs, declares '%s' :PUBLIC, which would take this variable on; rename does not edit that script", s.scriptName(other), who, newName)
		}
	}
	nearby := append(slices.Clone(files), s.runsWith(uri)...)
	newLower := strings.ToLower(newName)
	for _, other := range nearby {
		if s.buildsText(other) && (providers.StringsMayName(cache.Tokens, newLower) || s.stringsMayName(other, newLower)) {
			return fmt.Errorf("cannot rename: %s, which %s runs or is joined to, runs or looks up text it builds (ExecUdf, GetByName and the like), which may build '%s' and find this variable; rename does not edit that script", s.scriptName(other), who, newName)
		}
	}
	if i := slices.IndexFunc(nearby, s.buildsText); i >= 0 {
		for _, other := range nearby {
			if other != nearby[i] && s.stringsMayName(other, newLower) {
				return fmt.Errorf("cannot rename: %s, which %s runs or is joined to, runs or looks up text it is given (ExecUdf, GetByName and the like), and a string in %s may hold '%s' and find this variable; rename does not edit that", s.scriptName(nearby[i]), who, s.scriptName(other), newName)
			}
		}
	}
	if buildBlocks := providers.InlineBlocksBuildingText(cache.Tokens); len(buildBlocks) > 0 {
		for _, other := range nearby {
			if s.fetchesInlineBlock(other, buildBlocks) && (providers.StringsMayName(cache.Tokens, newLower) || slices.ContainsFunc(nearby, func(f string) bool { return s.stringsMayName(f, newLower) })) {
				return fmt.Errorf("cannot rename: %s, which %s runs or is joined to, may fetch a :BEGININLINECODE body of this file that looks up text it builds (ExecUdf, GetByName and the like), which may hold '%s' and find this variable; rename does not edit that", s.scriptName(other), who, newName)
			}
		}
	}
	if owner := s.fetchedGroupInlineNaming(uri, nearby, newLower); owner != "" {
		return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of %s that is fetched with GetInlineCode in this run, where it would find this variable; rename does not edit that script", newName, s.scriptName(owner))
	}
	if owner := s.fetchedGroupInlineBuilds(uri, cache.Tokens, nearby, newLower); owner != "" {
		return fmt.Errorf("cannot rename: a :BEGININLINECODE body of %s fetched with GetInlineCode in this run looks up text it builds (ExecUdf, GetByName and the like), which may hold '%s' and find this variable; rename does not edit that script", s.scriptName(owner), newName)
	}
	for other := range s.documents.OpenURIs() {
		if other == uri || !s.workspaceIndex.Indexable(other) {
			continue
		}
		if _, indexed := s.workspaceIndex.FileSymbolsFor(other); !indexed && s.readsUnbound(other, newName, providers.UnboundRead|providers.UnboundPublic) {
			return fmt.Errorf("cannot rename: %s is open and not saved, so whether %s runs it is unknown, and it reads or declares :PUBLIC '%s'; save it and try again", s.scriptName(other), who, newName)
		}
	}
	s.unboundOf(uri, cache)
	unnamedFiles := files
	if p != nil && s.passedRunWhereSeen(uri, cache, def, word) {
		unnamedFiles = s.filesRunByProcedure(uri, cache, nil)
	}
	unnamedProc := p
	if p != nil && s.passedRunWhereSeen(uri, cache, def, word) {
		unnamedProc = nil
		if len(unnamedFiles) > len(files) {
			if err := s.nameTakenBySiblingFiles(uri, cache, who, newName, unnamedFiles); err != nil {
				return err
			}
		}
	}
	return unnamedRunRefusal(s.unnamedRunReader(uri, cache, unnamedProc, unnamedFiles, newName), word, newName)
}

func (s *SSLServer) nameTakenBySiblingFiles(uri string, cache *DocumentCache, who, newName string, allFiles []string) error {
	newLower := strings.ToLower(newName)
	if blocks, _ := providers.InlineBlocksNaming(cache.Tokens, newLower); blocks != nil {
		for _, f := range allFiles {
			if s.fetchesInlineBlock(f, blocks) {
				return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of this file that %s may fetch with GetInlineCode while %s runs it, where it would find this variable; rename does not edit that", newName, s.scriptName(f), who)
			}
		}
	}
	for _, f := range allFiles {
		if s.readsUnbound(f, newName, providers.UnboundRead) {
			return fmt.Errorf("cannot rename: %s, which %s runs, reads '%s' without declaring it, so it would find this variable; rename does not edit that script", s.scriptName(f), who, newName)
		}
		if s.readsUnbound(f, newName, providers.UnboundPublic) {
			return fmt.Errorf("cannot rename: %s, which %s runs, declares '%s' :PUBLIC, which would take this variable on; rename does not edit that script", s.scriptName(f), who, newName)
		}
	}
	peers := append(slices.Clone(allFiles), s.runsWith(uri)...)
	for _, f := range peers {
		if s.buildsText(f) && (providers.StringsMayName(cache.Tokens, newLower) || s.stringsMayName(f, newLower)) {
			return fmt.Errorf("cannot rename: %s, which %s runs or is joined to, runs or looks up text it builds (ExecUdf, GetByName and the like), which may build '%s' and find this variable; rename does not edit that script", s.scriptName(f), who, newName)
		}
	}
	if i := slices.IndexFunc(peers, s.buildsText); i >= 0 {
		for _, f := range peers {
			if f != peers[i] && s.stringsMayName(f, newLower) {
				return fmt.Errorf("cannot rename: %s, which %s runs or is joined to, runs or looks up text it is given (ExecUdf, GetByName and the like), and a string in %s may hold '%s' and find this variable; rename does not edit that script", s.scriptName(peers[i]), who, s.scriptName(f), newName)
			}
		}
	}
	if bBlocks := providers.InlineBlocksBuildingText(cache.Tokens); len(bBlocks) > 0 {
		for _, f := range peers {
			if s.fetchesInlineBlock(f, bBlocks) && (providers.StringsMayName(cache.Tokens, newLower) || slices.ContainsFunc(peers, func(u string) bool { return s.stringsMayName(u, newLower) })) {
				return fmt.Errorf("cannot rename: %s, which %s runs or is joined to, may fetch a :BEGININLINECODE body of this file that looks up text it builds (ExecUdf, GetByName and the like), which may hold '%s' and find this variable; rename does not edit that script", s.scriptName(f), who, newName)
			}
		}
	}
	if owner := s.fetchedGroupInlineNaming(uri, peers, newLower); owner != "" {
		return fmt.Errorf("cannot rename: '%s' stands in a :BEGININLINECODE body of %s that is fetched with GetInlineCode in this run, where it would find this variable; rename does not edit that script", newName, s.scriptName(owner))
	}
	if owner := s.fetchedGroupInlineBuilds(uri, cache.Tokens, peers, newLower); owner != "" {
		return fmt.Errorf("cannot rename: a :BEGININLINECODE body of %s fetched with GetInlineCode in this run looks up text it builds (ExecUdf, GetByName and the like), which may hold '%s' and find this variable; rename does not edit that script", s.scriptName(owner), newName)
	}
	return nil
}

func (s *SSLServer) hasGroupInlineUnnamed(uri string, cache *DocumentCache, files []string) bool {
	groupPeers := append(slices.Clone(files), s.runsWith(uri)...)
	if ownUnnamed := providers.InlineBlocksWithUnnamedRuns(cache.Tokens); len(ownUnnamed) > 0 {
		if slices.ContainsFunc(groupPeers, func(other string) bool { return s.fetchesInlineBlock(other, ownUnnamed) }) {
			return true
		}
	}
	if !s.groupHasInlineFetcher(uri, groupPeers) {
		return false
	}
	group := append([]string{uri}, groupPeers...)
	owners := append(slices.Clone(groupPeers), s.inlineOwnersFor(uri, group)...)
	for _, owner := range owners {
		if owner == uri {
			continue
		}
		if otherBlocks := providers.InlineBlocksWithUnnamedRuns(s.tokensOf(owner)); len(otherBlocks) > 0 {
			if slices.ContainsFunc(group, func(f string) bool { return s.fetchesInlineBlock(f, otherBlocks) }) {
				return true
			}
		}
	}
	return false
}

// procedureRenameRefused says why a procedure of defURI may not take
// newName, or nil. A script that runs with it through :INCLUDE has a
// procedure of that name ("Duplicate procedure quad" in the SSL runner);
// or a class among those scripts inherits a method of that name, whose
// calls, `Me:Area()` in the parent among them, would reach the renamed
// procedure (the runner gave "Area 99" where it gave "Area 0"); or a
// class that inherits one of them has a method of that name, which takes
// the renamed one's calls on its objects, `Me:` calls in the parent among
// them.
func (s *SSLServer) procedureRenameRefused(defURI, procName, newName string) error {
	if s.workspaceIndex == nil || strings.EqualFold(procName, newName) {
		return nil
	}
	named := func(names []string) bool {
		return slices.ContainsFunc(names, func(n string) bool { return strings.EqualFold(n, newName) })
	}
	joined := s.runsWith(defURI)
	for _, other := range joined {
		if f, ok := s.fileProceduresOf(other); ok && named(f.procedures) {
			return includedNameTaken(newName)
		}
	}
	for _, u := range append(joined, defURI) {
		f, ok := s.fileProceduresOf(u)
		if !ok || !f.isClass || f.inherit == "" {
			continue
		}
		if names, _ := s.inheritedProcedures(f.inherit, map[string]bool{u: true}); named(names) {
			return fmt.Errorf("cannot rename: '%s' is a method of a class this one inherits, or that a class bringing it in with :INCLUDE inherits; this procedure would take its calls", newName)
		}
	}
	reach := s.requestReach()
	for _, u := range append(joined, defURI) {
		if f, ok := s.fileProceduresOf(u); !ok || !f.isClass {
			continue
		}
		for _, m := range reach.methodsNamed(s, newName) {
			if m.class != u && reach.inherits(s, m.class, u) {
				return fmt.Errorf("cannot rename: %s, which inherits this class, has a method '%s'; on its objects that method would take this one's calls, Me:%s() here among them", s.scriptName(m.class), newName, newName)
			}
		}
	}
	return nil
}

// renameWaitsForTheIndex refuses every rename while the workspace is
// still being read: the edit would reach only the files read so far, and
// the refusals above know only those. A procedure's own variable is no
// exception: a script not read yet may run it and read the name, or pass
// it a code block that does.
func (s *SSLServer) renameWaitsForTheIndex(content string, line, column int) error {
	if s.workspaceIndex == nil || !s.workspaceIndex.IsIndexing() {
		return nil
	}
	word := lexer.GetWordAtPosition(content, line, column)
	return fmt.Errorf("cannot rename '%s' yet: the workspace is still being read, and files not read so far may use it; try again in a moment", word)
}

// includers maps each file an :INCLUDE names to the files, open or
// indexed, whose :INCLUDE names it: one walk of the workspace, where a
// walk per file took seconds with a script included by hundreds.
// A rename request keeps it (keepAnswers).
func (s *SSLServer) includers() map[string][]string {
	return keptAnswer(s, "includers", s.includersNow)
}

// includersNow is includers, worked out.
func (s *SSLServer) includersNow() map[string][]string {
	// Gathered first and resolved after: the index is locked while its
	// files are walked.
	lists := map[string][]string{}
	s.anyIncludeList("", func(other string, list []string) bool {
		if len(list) > 0 {
			lists[other] = list
		}
		return false
	})
	resolved := map[string][]IndexResolution{}
	rev := map[string][]string{}
	for other, list := range lists {
		for _, target := range list {
			res, ok := resolved[target]
			if !ok {
				res = s.workspaceIndex.ResolveIncludeTarget(target)
				resolved[target] = res
			}
			for _, r := range res {
				if r.URI != other && !slices.Contains(rev[r.URI], other) {
					rev[r.URI] = append(rev[r.URI], other)
				}
			}
		}
	}
	return rev
}

func includedNameTaken(newName string) error {
	return fmt.Errorf("cannot rename: a script joined to this one by :INCLUDE already has a procedure '%s'; the two would not compile together (Duplicate procedure)", newName)
}

// runSites returns where the file at uri runs another: its dispatch and
// RunDS call sites, and its class sites. From the buffer when it is open,
// from the index otherwise.
func (s *SSLServer) runSites(uri string) (calls []IndexedCallSite, loose []providers.LooseTarget, classes []providers.ClassSite) {
	if s.documents.IsOpen(uri) {
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		cache.runOnce.Do(func() {
			sites, unsettled := providers.ExtractMemberSites(cache.Tokens)
			sites = slices.DeleteFunc(sites, func(c providers.ClassSite) bool { return c.Kind == providers.ClassField })
			cache.runCalls, cache.runLoose, cache.runClass = indexedCallSites(providers.ExtractCallSites(cache.Tokens)), providers.ExtractLooseTargets(cache.Tokens), append(sites, unsettled...)
		})
		return cache.runCalls, cache.runLoose, cache.runClass
	}
	if fs, ok := s.workspaceIndex.FileSymbolsFor(uri); ok {
		return fs.CallSites, fs.LooseTargets, slices.Concat(fs.ClassSites, fs.ObjectMethods)
	}
	return nil, nil, nil
}

// runTargets resolves what a file runs: each script or data source, with
// the procedure when the call names one (IsEntry for the script itself:
// its own code, an object made of it, the parent inherited).
// reach, when given, follows method calls on objects of no settled class
// and on Me; what it reads is kept across calls.
func (s *SSLServer) runTargets(from string, calls []IndexedCallSite, loose []providers.LooseTarget, classes []providers.ClassSite, reach *runReach, each func(res IndexResolution)) {
	for _, l := range loose {
		var rs []IndexResolution
		switch {
		case l.Prefix:
			// Many files share a prefix (`"App." + sProc`), and each
			// resolves against every script: once a request.
			rs = keptAnswer(s, "prefix "+strings.ToLower(l.Name), func() []IndexResolution { return s.workspaceIndex.ResolveTargetPrefix(l.Name) })
		case l.Kind == providers.CallDataSource:
			rs = s.workspaceIndex.ResolveDataSourceTarget(l.Name)
		case strings.Contains(l.Name, "."):
			rs = (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(l.Name))
		case l.Kind == providers.CallDispatch && !l.IsDoProc:
			// A one-part ExecFunction name runs the script of that name.
			rs = s.workspaceIndex.ResolveBareScript(l.Name)
		}
		for _, r := range rs {
			r.IsEntry = r.IsEntry || l.Prefix || l.Kind == providers.CallDataSource
			each(r)
		}
	}
	for _, site := range calls {
		switch {
		case site.Kind == providers.CallDispatch && strings.Contains(site.Raw, "."):
			for _, r := range (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(site.Raw)) {
				each(r)
			}
		case site.Kind == providers.CallDispatch && !site.IsDoProc:
			// A one-part ExecFunction name runs the script of that name.
			for _, r := range s.workspaceIndex.ResolveBareScript(site.Raw) {
				each(r)
			}
		case site.Kind == providers.CallDataSource:
			for _, r := range s.workspaceIndex.ResolveDataSourceTarget(site.Raw) {
				r.IsEntry = true
				each(r)
			}
		}
	}
	// A method call's class is one the file makes or inherits, and those
	// sites reach it; on an object of no known class (a parameter), the
	// method may be any class's that has one of the name. So may one on
	// Me, of this class or one that inherits it at any depth: on its
	// object, the override runs.
	for _, site := range classes {
		if site.Kind == providers.ClassMethod {
			me := strings.EqualFold(site.Receiver, "Me")
			base := strings.EqualFold(site.Receiver, "Base")
			if reach == nil {
				continue
			}
			// In a script a class brings in, Me is that class's object
			// and Base its parent.
			if base {
				for _, c := range reach.classesOf(s, from) {
					if c == from {
						continue // the class's own parent is its ClassInherit site
					}
					if f, ok := s.fileProceduresOf(c); ok && f.inherit != "" {
						for _, r := range s.workspaceIndex.ResolveClassTarget(f.inherit) {
							r.IsEntry = true
							each(r)
						}
					}
				}
				continue
			}
			if !me && site.Class != "" {
				continue
			}
			for _, m := range reach.methodsNamed(s, site.Method) {
				if !me || slices.ContainsFunc(reach.classesOf(s, from), func(c string) bool { return m.class == c || reach.inherits(s, m.class, c) }) {
					each(IndexResolution{URI: m.def, ProcName: site.Method})
				}
			}
			continue
		}
		for _, r := range s.workspaceIndex.ResolveClassTarget(site.Raw) {
			r.IsEntry = true
			each(r)
		}
	}
}

// filesRunFrom returns the other files the file at uri may run in its call
// stack, at any depth: through ExecFunction or DoProc of another script,
// RunDS, an object it makes, and a parent class. Its own calls count from
// the 0-based lines within allows (all when nil), and its parent always;
// a file reached may run any of its procedures, so all of its calls count. Such a procedure reads a name it does not declare from its
// caller here (the SSL runner: "Variable [x] is undefined!" once the
// caller's is renamed).
func (s *SSLServer) filesRunFrom(uri string, within func(line, char int) bool) []string {
	seen := map[string]bool{uri: true}
	var out []string
	reach := s.requestReach()
	back := false
	// A script reached runs the scripts it brings in with :INCLUDE, at
	// every level: their procedures are its own, and what they run is run
	// from it. Those this file brings in have their own check
	// (variableSharedByInclude); what they run is followed.
	home := map[string]bool{uri: true}
	for queue := []string{uri}; len(queue) > 0; queue = queue[1:] {
		for _, j := range s.includedBy(queue[0]) {
			switch {
			case j == uri && !home[queue[0]] && !back:
				back = true
				out = append(out, uri)
			case !seen[j]:
				seen[j] = true
				if home[queue[0]] {
					home[j] = true
				} else {
					out = append(out, j)
				}
				queue = append(queue, j)
			}
		}
		from := queue[0]
		var targets []string
		if from == uri && within != nil {
			calls, loose, classes := s.runSites(from)
			calls = slices.DeleteFunc(slices.Clone(calls), func(c IndexedCallSite) bool { return !within(c.Line, c.StartChar) })
			loose = slices.DeleteFunc(slices.Clone(loose), func(l providers.LooseTarget) bool { return !l.Anywhere && !within(l.Line, -1) })
			classes = slices.DeleteFunc(slices.Clone(classes), func(c providers.ClassSite) bool {
				return c.Kind != providers.ClassInherit && !within(c.Range.Start.Line, c.Range.Start.Character)
			})
			s.runTargets(from, calls, loose, classes, reach, func(r IndexResolution) { targets = append(targets, r.URI) })
		} else {
			targets = s.runsDirectly(from)
		}
		for _, t := range targets {
			// Run back from another script: this file's own procedures
			// then read what that one's caller has.
			if t == uri && !home[from] && !back {
				back = true
				out = append(out, uri)
			}
			if !seen[t] {
				seen[t] = true
				out = append(out, t)
				queue = append(queue, t)
			}
		}
	}
	return out
}

// runFromElsewhere names a script that runs the file at uri where a read
// this file does not bind takes the name from it: a call of one of procs,
// of the script itself when top, or of any part of a class; when reads is
// given, only one that also reads that name unbound, and when spells is,
// only one whose strings may hold that name. "" when none does.
func (s *SSLServer) runFromElsewhere(uri string, procs []string, top bool, reads, spells string) string {
	fs, ok := s.workspaceIndex.FileSymbolsFor(uri)
	if !ok || fs.ScriptName == "" {
		return ""
	}
	name := strings.ToLower(fs.ScriptName)
	reach := s.requestReach()
	matchNames := []string{name}
	furi, hasFuri := s.fileProceduresOf(uri)
	if fs.IsClass || (hasFuri && furi.isClass) || len(reach.classesOf(s, uri)) > 1 {
		for _, p := range procs {
			if lp := strings.ToLower(p); lp != "" && !slices.Contains(matchNames, lp) {
				matchNames = append(matchNames, lp)
			}
		}
	}
	// Most files name no target holding this script's name: a cheap look
	// at each picks the few to resolve.
	mayRun := func(calls []IndexedCallSite, loose []providers.LooseTarget, sites ...[]providers.ClassSite) bool {
		if len(loose) > 0 || slices.ContainsFunc(calls, func(c IndexedCallSite) bool {
			return slices.ContainsFunc(matchNames, func(mn string) bool { return holdsFold(c.Raw, mn) })
		}) {
			return true
		}
		for _, list := range sites {
			if slices.ContainsFunc(list, func(c providers.ClassSite) bool {
				return slices.ContainsFunc(matchNames, func(mn string) bool { return holdsFold(c.Raw, mn) || holdsFold(c.Class, mn) || holdsFold(c.Method, mn) })
			}) {
				return true
			}
		}
		return false
	}
	open := s.documents.OpenURIs()
	var others []string
	for u := range open {
		if u != uri {
			others = append(others, u)
		}
	}
	lower := strings.ToLower(reads)
	s.workspaceIndex.AnyFile(func(f *FileSymbols) bool {
		if _, isOpen := open[f.URI]; !isOpen && f.URI != uri && (reads == "" || f.UnboundNames[lower]&providers.UnboundPassed != 0) &&
			(len(f.LooseTargets) > 0 || slices.ContainsFunc(matchNames, func(mn string) bool { return strings.Contains(f.RunText, mn) })) {
			others = append(others, f.URI)
		}
		return false
	})
	// In a fixed order, so the same request names the same script.
	slices.Sort(others)
	for _, other := range others {
		if reads != "" && !s.readsUnbound(other, reads, providers.UnboundPassed) {
			continue
		}
		calls, loose, classes := s.runSites(other)
		if !mayRun(calls, loose, classes) || spells != "" && !s.stringsMayName(other, spells) {
			continue
		}
		hit := false
		s.runTargets(other, calls, loose, classes, reach, func(r IndexResolution) {
			if r.URI == uri && (fs.IsClass || (r.IsEntry && top) || slices.ContainsFunc(procs, func(p string) bool { return strings.EqualFold(p, r.ProcName) })) {
				hit = true
			}
		})
		if hit {
			return s.scriptName(other)
		}
	}
	return ""
}

// includedBy lists the scripts uri brings in with :INCLUDE, at every
// level: the code compiled into it.
func (s *SSLServer) includedBy(uri string) []string {
	return keptAnswer(s, "includes "+uri, func() []string {
		seen := map[string]bool{uri: true}
		var out []string
		for queue := []string{uri}; len(queue) > 0; queue = queue[1:] {
			f, ok := s.fileProceduresOf(queue[0])
			if !ok {
				continue
			}
			for _, target := range f.includes {
				for _, res := range s.workspaceIndex.ResolveIncludeTarget(target) {
					if !seen[res.URI] {
						seen[res.URI] = true
						out = append(out, res.URI)
						queue = append(queue, res.URI)
					}
				}
			}
		}
		return out
	})
}

// runsDirectly lists the files the file at uri runs by its own calls, the
// objects it makes and its parent class: what runTargets resolves for all
// of its sites, kept for the request, as every walk that reaches the file
// asks the same.
func (s *SSLServer) runsDirectly(uri string) []string {
	return keptAnswer(s, "direct "+uri, func() []string {
		var out []string
		calls, loose, classes := s.runSites(uri)
		s.runTargets(uri, calls, loose, classes, s.requestReach(), func(r IndexResolution) { out = append(out, r.URI) })
		return out
	})
}

// ancestors lists the classes child inherits from, at every level: a
// class in a cycle among them.
func (s *SSLServer) ancestors(child string) map[string]bool {
	out := map[string]bool{}
	for queue := []string{child}; len(queue) > 0; queue = queue[1:] {
		f, ok := s.fileProceduresOf(queue[0])
		if !ok || f.inherit == "" {
			continue
		}
		for _, r := range s.workspaceIndex.ResolveClassTarget(f.inherit) {
			if !out[r.URI] {
				out[r.URI] = true
				queue = append(queue, r.URI)
			}
		}
	}
	return out
}

// runReach is what filesRunFrom reads on first need, once: the methods
// of every class, and which classes bring each script in.
// requestReach is the runReach a request shares: what it learns of the
// workspace's classes holds for the whole request, and each script a
// rename asks about need not work it out again (a rename that asked of
// many scripts spent most of its time listing methods once for each).
func (s *SSLServer) requestReach() *runReach {
	return keptAnswer(s, "reach", func() *runReach { return &runReach{} })
}

type runReach struct {
	methods map[string][]classMethod
	rev     map[string][]string
	classes map[string][]string        // classesOf, by file
	inherit map[string]map[string]bool // ancestors, by class
}

// inherits is s.inherits, each answer kept.
func (r *runReach) inherits(s *SSLServer, child, ancestor string) bool {
	a, ok := r.inherit[child]
	if !ok {
		if r.inherit == nil {
			r.inherit = map[string]map[string]bool{}
		}
		a = s.ancestors(child)
		r.inherit[child] = a
	}
	return a[ancestor]
}

// classMethod is a method a class has: its own, or a procedure of a
// script it brings in with :INCLUDE, which def defines.
type classMethod struct{ class, def string }

// methodsNamed lists the methods of every class named name, in a fixed
// order: the refusal names the same script every time.
func (r *runReach) methodsNamed(s *SSLServer, name string) []classMethod {
	if r.methods == nil {
		r.methods = map[string][]classMethod{}
		var including []string // classes that bring scripts in
		s.workspaceIndex.AnyFile(func(fs *FileSymbols) bool {
			if fs.IsClass {
				for _, p := range fs.Procedures {
					key := strings.ToLower(p.Name)
					r.methods[key] = append(r.methods[key], classMethod{fs.URI, fs.URI})
				}
				if len(fs.IncludeTargets) > 0 {
					including = append(including, fs.URI)
				}
			}
			return false
		})
		for _, c := range including {
			for _, def := range s.includedBy(c) {
				if f, ok := s.fileProceduresOf(def); ok {
					for _, p := range f.procedures {
						key := strings.ToLower(p)
						r.methods[key] = append(r.methods[key], classMethod{c, def})
					}
				}
			}
		}
		for _, ms := range r.methods {
			slices.SortFunc(ms, func(a, b classMethod) int { return strings.Compare(a.class+a.def, b.class+b.def) })
		}
	}
	return r.methods[strings.ToLower(name)]
}

// classesOf lists the classes whose object Me is in the file at uri: the
// file itself, and the classes that bring it in with :INCLUDE, at every
// level.
func (r *runReach) classesOf(s *SSLServer, uri string) []string {
	if out, ok := r.classes[uri]; ok {
		return out
	}
	if r.classes == nil {
		r.classes = map[string][]string{}
	}
	out := r.classesAbove(s, uri)
	r.classes[uri] = out
	return out
}

func (r *runReach) classesAbove(s *SSLServer, uri string) []string {
	out := []string{uri}
	if f, ok := s.fileProceduresOf(uri); ok && f.isClass {
		return out
	}
	if r.rev == nil {
		r.rev = s.includers()
	}
	seen := map[string]bool{uri: true}
	for queue := []string{uri}; len(queue) > 0; queue = queue[1:] {
		for _, up := range r.rev[queue[0]] {
			if !seen[up] {
				seen[up] = true
				queue = append(queue, up)
				if f, ok := s.fileProceduresOf(up); ok && f.isClass {
					out = append(out, up)
				}
			}
		}
	}
	return out
}

// holdsFold reports whether s holds lower, a lower-case string, in any
// case, without a lower-case copy of s when s is ASCII.
func holdsFold(s, lower string) bool {
	for i := 0; i < len(s); i++ {
		if s[i] >= 0x80 {
			return strings.Contains(strings.ToLower(s), lower)
		}
	}
	for i := 0; i+len(lower) <= len(s); i++ {
		if strings.EqualFold(s[i:i+len(lower)], lower) {
			return true
		}
	}
	return false
}

// unnamedRunRefusal is the refusal unnamedRunReader's reader gives, for
// the name itself or, with newName, for the new name; nil when reader is
// "".
func unnamedRunRefusal(reader, word, newName string) error {
	switch {
	case reader == "":
		return nil
	case newName != "":
		return fmt.Errorf("cannot rename: code that sees '%s' runs a script by a name built or read where it runs, and %s reads '%s' without declaring it, so it may be the script run and would find this variable; rename does not edit that script", word, reader, newName)
	}
	return fmt.Errorf("cannot rename: code that sees '%s' runs a script by a name built or read where it runs, and %s reads '%s' without declaring it, so it may be the script run; rename does not edit that script", word, reader, word)
}
