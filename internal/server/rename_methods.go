package server

import (
	"fmt"
	"slices"
	"sort"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"
)

// What a rename of a method does to its callers: a call whose class is
// settled and that reaches the method, the ones references lists
// (classNav.reaches), is edited; one that may reach it is left and
// counted. Normative behavior: catalog/features/rename.md, "Methods".

// methodSiteEdits computes the edits of every method call across the
// workspace that reaches the procedure procName of defURI, a method of a
// class or a procedure of a script a class includes. left counts, by
// file, the calls that may reach it and are not edited. As for dispatch
// sites, the index only nominates files: positions are read from the
// buffer of an open file and from the disk for any other.
func (s *SSLServer) methodSiteEdits(defURI, procName, newName string) (edits map[string][]providers.TextEdit, left map[string]int) {
	edits, left = map[string][]providers.TextEdit{}, map[string]int{}
	nav := s.classNav()
	sym := &classSymbol{kind: symbolMethod, uri: defURI, name: procName}
	classes := s.requestReach().classesOf(s, defURI)
	classes = slices.DeleteFunc(slices.Clone(classes), func(u string) bool {
		f := nav.file(u)
		return f == nil || !f.isClass
	})
	if len(classes) == 0 {
		return edits, left // no class has it: no method call reaches it
	}
	for _, uri := range s.methodCallers(procName) {
		tokens, ok := s.codeOf(uri)
		known := nav.file(uri)
		if !ok || known == nil {
			continue
		}
		sites, unsettled := providers.ExtractMemberSites(tokens)
		holder := *known
		holder.isClass, holder.inherit = providers.IsClassFile(tokens), inheritTarget(sites)
		for _, site := range sites {
			if !sym.names(site) {
				continue
			}
			got := nav.resolve(&holder, site)
			switch certain := got != nil && !got.unsure; {
			case certain && nav.reaches(&holder, site, sym):
				edits[uri] = append(edits[uri], providers.TextEdit{Range: site.NameRange(), NewText: newName})
			case !certain && nav.mayReach(&holder, site, classes):
				left[uri]++
			}
		}
		var builtIn func(providers.ClassSite) bool
		for _, site := range unsettled {
			if !sym.names(site) {
				continue
			}
			if builtIn == nil {
				builtIn = builtInReceivers(tokens)
			}
			if !builtIn(site) {
				left[uri]++
			}
		}
	}
	return edits, left
}

// methodCallers lists, sorted, the files that may hold a call of a method
// named name: every open document, each indexed file with such a call, and
// each SQL data source with parameters, whose header the index does not
// read for calls.
func (s *SSLServer) methodCallers(name string) []string {
	open := s.documents.OpenURIs()
	var uris []string
	for uri := range open {
		uris = append(uris, uri)
	}
	if s.workspaceIndex != nil {
		calls := func(site providers.ClassSite) bool {
			return site.Kind == providers.ClassMethod && strings.EqualFold(site.Method, name)
		}
		for _, fs := range s.workspaceIndex.Files() {
			if _, isOpen := open[fs.URI]; !isOpen && (fs.IsSQLDataSource && len(fs.EntryParameters) > 0 || slices.ContainsFunc(fs.ClassSites, calls) || slices.ContainsFunc(fs.ObjectMethods, calls)) {
				uris = append(uris, fs.URI)
			}
		}
	}
	sort.Strings(uris)
	return uris
}

// codeOf returns the tokens of the file at uri as it is now, from its
// buffer or the disk: of a SQL data source, those of its header.
func (s *SSLServer) codeOf(uri string) ([]lexer.Token, bool) {
	content, open := s.documents.GetDocument(uri)
	if !open {
		path := uriToPath(uri)
		if path == "" {
			return nil, false
		}
		var err error
		if content, err = readSource(path); err != nil {
			return nil, false
		}
	}
	if isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {
		content, _ = providers.SplitDataSourceHeader(content)
	} else if open {
		return s.documents.ParseDocument(uri, s.documentVersion[uri]).Tokens, true
	}
	return lexer.NewLexer(content).Tokenize(), true
}

// mayReach reports whether a method site of holder that the workspace does
// not settle may reach a method of one of classes: the class its walk
// starts from inherits one of them by one reading of an ambiguous name, or,
// on Me, one of them inherits it (a method the parent calls and only its
// children have). In a script a class includes, Me is that class's object.
func (n *classNav) mayReach(holder *navFile, site providers.ClassSite, classes []string) bool {
	if n.s.workspaceIndex == nil {
		return false
	}
	reach := n.s.requestReach()
	var start []string
	me := false
	switch {
	case site.Class != "":
		start = n.classes(site.Class)
	case strings.EqualFold(site.Receiver, "Base"):
		for _, c := range reach.classesOf(n.s, holder.uri) {
			if f := n.file(c); f != nil && f.isClass {
				start = append(start, n.classes(f.inherit)...)
			}
		}
	default:
		me = true
		start = reach.classesOf(n.s, holder.uri)
	}
	for _, from := range start {
		for _, c := range classes {
			if from == c || reach.inherits(n.s, from, c) || me && reach.inherits(n.s, c, from) {
				return true
			}
		}
	}
	return false
}

// builtInReceivers returns whether the receiver of a method site holds an
// object of a built-in class there (`oMail := Email{}`): no class of the
// workspace has the method such a call runs.
func builtInReceivers(tokens []lexer.Token) func(providers.ClassSite) bool {
	p := parser.NewParser(tokens)
	procedures := p.ExtractProcedures(p.Parse())
	receivers := providers.InferReceivers(tokens, procedures, p.ExtractVariables(), false)
	return func(site providers.ClassSite) bool {
		return site.Receiver != "" && receivers.TypeAtPosition(site.Receiver, site.Range.Start.Line+1, site.Range.Start.Character+1) != ""
	}
}

// overridesNote says which classes have a method of the old name beside
// the renamed one in the same line of inheritance: until the rename the
// nearest one ran on each object, and after it they are two methods. ""
// when there is none.
func (s *SSLServer) overridesNote(defURI, procName, newName string) string {
	if s.workspaceIndex == nil {
		return ""
	}
	reach := s.requestReach()
	var names []string
	for _, m := range reach.methodsNamed(s, procName) {
		if m.def == defURI {
			continue
		}
		for _, c := range reach.classesOf(s, defURI) {
			if reach.inherits(s, m.class, c) || reach.inherits(s, c, m.class) {
				if name := s.scriptName(m.class); !slices.Contains(names, name) {
					names = append(names, name)
				}
			}
		}
	}
	if len(names) == 0 {
		return ""
	}
	sort.Strings(names)
	has, keeps := "has", "keeps"
	if len(names) > 1 {
		has, keeps = "have", "keep"
	}
	return fmt.Sprintf("%s %s a method %s in the same line of inheritance, and %s the name: a call of %s does not run it, where a call of %s ran the nearest one.",
		strings.Join(names, ", "), has, procName, keeps, newName, procName)
}
