package providers

import (
	"fmt"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// A call to a procedure or a method that is not there: two rules.
//
// diag.unknown_method (error): `Me:Name()` in a class that inherits and
// includes nothing names a method of that class, and is settled when the
// class is compiled. The SSL runner built from the compiler's source
// refuses the class when nothing of that name is there, also in code that
// never runs. The file is the whole evidence, so the rule runs wherever
// the file is read.
//
// diag.unknown_procedure (warning): a call the workspace shows to name
// nothing: `DoProc("Name")` in a script that has no such procedure,
// `ExecFunction("Category.Script.Name")` whose script is there without the
// procedure, `oVar:Name()` on an object whose class is there without the
// method, and `Me:Name()` or `Base:Name()` in a class whose parents were
// read and have none. A warning, and from the workspace only: the files
// may be one part of a larger whole, and are not the system the code runs
// in (WorkspaceCalls, ReachedProcedures).
//
// What a file reaches is not all in the file: an `:INCLUDE` brings the
// included script's procedures, and a class has the methods of the classes
// it inherits. Both rules speak only when all of it was read.

// ReachedProcedures is what a file reaches beyond its own procedures.
type ReachedProcedures struct {
	// Included holds the procedures of the scripts the file includes, and
	// Inherited the methods of the classes it inherits.
	Included, Inherited []string
	// Complete says every `:INCLUDE` and every `:INHERIT` on the way was
	// read. The rules are silent without it.
	Complete bool
}

// WorkspaceCalls is what only a workspace can say of a document's calls
// (diag.unknown_procedure).
type WorkspaceCalls struct {
	// Standalone says no `:INCLUDE` in the workspace names this script. A
	// script that is included runs as part of the script that includes
	// it, and may call that script's procedures by one-part names.
	Standalone bool
	// MissingProcedures lists the document's dotted dispatch targets, as
	// written, whose script is in the workspace and has no procedure of
	// the name.
	MissingProcedures []string
	// MissingMethods lists, as `Class:Method` with the class target as
	// written in CreateUdObject, the methods the document calls on an
	// object of a class that is in the workspace, was read with every
	// class it inherits, and has no method of the name.
	MissingMethods []string
	// MissingScripts lists the document's dotted dispatch targets that no
	// script in the workspace answers to (diag.unknown_script).
	MissingScripts []MissingScript
}

// MissingScript is a dispatch target, as written, that nothing in the
// workspace answers to under any of its readings.
type MissingScript struct {
	Target string
	// Script is the script the target names in Category, when the
	// workspace has that category. Without it, no category of the target
	// is there, and Category is the name that was looked for.
	Category, Script string
}

// checkUnknownScripts reports them (diag.unknown_script, issue #404).
func checkUnknownScripts(tokens []lexer.Token, calls WorkspaceCalls) []Diagnostic {
	if len(calls.MissingScripts) == 0 {
		return nil
	}
	missing := map[string]MissingScript{}
	for _, m := range calls.MissingScripts {
		missing[strings.ToLower(m.Target)] = m
	}
	var diagnostics []Diagnostic
	for _, site := range ExtractCallSites(tokens) {
		m, ok := missing[strings.ToLower(site.Raw)]
		if site.Kind != CallDispatch || !ok {
			continue
		}
		message := fmt.Sprintf("No category '%s' in this workspace - '%s' names no script there", m.Category, site.Raw)
		if m.Script != "" {
			message = fmt.Sprintf("No script '%s' in the category '%s' of this workspace - '%s' names nothing there", m.Script, m.Category, site.Raw)
		}
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    site.Range,
			Message:  message,
			Code:     CodeUnknownScript,
		})
	}
	return diagnostics
}

// reachOf returns the names a file with these tokens reaches, or false
// when not all of them are known. reached is what the workspace read; nil
// stands for a file that has to be whole by itself.
func reachOf(tokens []lexer.Token, sites []ClassSite, reached *ReachedProcedures) (own, included, inherited map[string]bool, known bool) {
	// An inline-code body is text the class reads, not code it compiles
	// (the SSL runner: "Invalid method in call Base:b()" for a class whose
	// only B is declared in one).
	inline := InlineBodyAt(tokens)
	if reached == nil {
		for _, site := range sites {
			if site.Kind == ClassInherit {
				return nil, nil, nil, false
			}
		}
		if len(ExtractIncludeTargets(tokens)) > 0 {
			return nil, nil, nil, false
		}
		reached = &ReachedProcedures{Complete: true}
	}
	if !reached.Complete {
		return nil, nil, nil, false
	}
	own, included, inherited = map[string]bool{}, map[string]bool{}, map[string]bool{}
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword || !strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "PROCEDURE") || inline(tokenToRange(token).Start) {
			continue
		}
		// Written whole: `:PROCEDURE B.X` declares `B.X`, no `B`.
		if name := nextSignificantTokenIndex(tokens, i+1); name >= 0 && tokens[name].Type == lexer.TokenIdentifier {
			own[strings.ToLower(parser.WrittenName(tokens, name))] = true
		}
	}
	for _, name := range reached.Included {
		included[strings.ToLower(name)] = true
	}
	for _, name := range reached.Inherited {
		inherited[strings.ToLower(name)] = true
	}
	return own, included, inherited, true
}

// missingMethod is a `Me:Name()` or `Base:Name()` that nothing the class
// reaches declares.
type missingMethod struct {
	site ClassSite
	base bool
}

// missingMethods returns the `Me:Name()` and `Base:Name()` calls of a
// class that name no method of the class, of a script it includes or of
// a class it inherits. known is false when not all of that was read, or
// the file is no class.
func missingMethods(tokens []lexer.Token, sites []ClassSite, reached *ReachedProcedures) (missing []missingMethod, known bool) {
	if !IsClassFile(tokens) {
		return nil, false
	}
	own, included, inherited, known := reachOf(tokens, sites, reached)
	if !known {
		return nil, false
	}
	inherits := false
	for _, site := range sites {
		inherits = inherits || site.Kind == ClassInherit
	}
	for _, site := range sites {
		if site.Kind != ClassMethod || site.Class != "" {
			continue
		}
		name := strings.ToLower(site.Method)
		base := strings.EqualFold(site.Receiver, "Base")
		// Base in a class that inherits nothing is base_requires_inherit's.
		if base && !inherits {
			continue
		}
		if everyObjectHas(name) || inherited[name] || (!base && (own[name] || included[name])) {
			continue
		}
		missing = append(missing, missingMethod{site: site, base: base})
	}
	return missing, true
}

// checkUnknownMethods reports `Me:Name()` in a class that is whole by
// itself, with no `:INHERIT` and no `:INCLUDE`, where the class declares
// no Name (diag.unknown_method). A class that reaches other files is
// unknown_procedure's: what the workspace holds of them is not what the
// compiler will be given.
func checkUnknownMethods(tokens []lexer.Token, classSites []ClassSite) []Diagnostic {
	missing, _ := missingMethods(tokens, classSites, nil)
	var diagnostics []Diagnostic
	for _, m := range missing {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityError,
			Range:    methodNameRange(m.site),
			Message: fmt.Sprintf("No method '%s' in this class - a class that calls '%s:%s()' does not compile",
				m.site.Method, m.site.Receiver, m.site.Method),
			Code: CodeUnknownMethod,
		})
	}
	return diagnostics
}

// checkUnknownProcedures reports the calls a workspace shows to name
// nothing (diag.unknown_procedure).
func checkUnknownProcedures(tokens []lexer.Token, classSites []ClassSite, reached *ReachedProcedures, calls WorkspaceCalls) []Diagnostic {
	if !calls.Standalone && len(calls.MissingProcedures) == 0 && len(calls.MissingMethods) == 0 && reached == nil {
		return nil
	}
	var diagnostics []Diagnostic
	report := func(r Range, format string, args ...any) {
		diagnostics = append(diagnostics, Diagnostic{
			Severity: SeverityWarning,
			Range:    r,
			Message:  fmt.Sprintf(format, args...),
			Code:     CodeUnknownProcedure,
		})
	}
	// A class whose parents and includes the workspace read: a file that
	// is whole by itself (reached is nil) is unknown_method's.
	if reached != nil {
		own, _ := missingMethods(tokens, classSites, reached)
		for _, m := range own {
			where := "this class or the classes it inherits"
			if m.base {
				where = "the classes this class inherits"
			}
			report(methodNameRange(m.site), "No method '%s' in %s, as the workspace has them - '%s:%s()' names nothing",
				m.site.Method, where, m.site.Receiver, m.site.Method)
		}
	}

	missing := map[string]bool{}
	for _, target := range calls.MissingProcedures {
		missing[strings.ToLower(target)] = true
	}
	own, included, _, known := reachOf(tokens, classSites, reached)
	// In a class a one-part DoProc is doproc_in_class's.
	local := known && calls.Standalone && !IsClassFile(tokens)
	for _, site := range ExtractCallSites(tokens) {
		if site.Kind != CallDispatch || site.Raw == "" {
			continue
		}
		name := strings.ToLower(site.Raw)
		switch {
		case strings.Contains(name, "."):
			if missing[name] {
				script, procedure := name[:strings.LastIndexByte(name, '.')], site.Raw[strings.LastIndexByte(site.Raw, '.')+1:]
				report(site.Range, "The script '%s' has no procedure '%s' - this call fails when it runs",
					site.Raw[:len(script)], procedure)
			}
		case local && site.IsDoProc && !own[name] && !included[name]:
			report(site.Range, "No procedure '%s' in this script - 'DoProc' with a one-part name calls a procedure of the same script. A procedure of another script is called as 'ExecFunction(\"Category.Script.%s\")'",
				site.Raw, site.Raw)
		}
	}

	for _, site := range classSites {
		if site.Kind != ClassMethod || site.Class == "" {
			continue
		}
		if everyObjectHas(strings.ToLower(site.Method)) || !containsFold(calls.MissingMethods, site.Class+":"+site.Method) {
			continue
		}
		report(methodNameRange(site), "The class '%s' has no method '%s' - this call fails when it runs", site.Class, site.Method)
	}
	return diagnostics
}

// methodNameRange is the range of the method's name in a method site,
// whose range runs from the receiver to the end of the name.
func methodNameRange(site ClassSite) Range {
	start := site.Range.End
	start.Character -= utf8.RuneCountInString(site.Method)
	return Range{Start: start, End: site.Range.End}
}

func containsFold(names []string, wanted string) bool {
	for _, name := range names {
		if strings.EqualFold(name, wanted) {
			return true
		}
	}
	return false
}

// IsClassFile reports whether the file's first statement is `:CLASS`.
func IsClassFile(tokens []lexer.Token) bool {
	first := firstStatement(tokens)
	return first >= 0 && tokens[first].Type == lexer.TokenKeyword &&
		strings.EqualFold(strings.TrimPrefix(tokens[first].Text, ":"), "CLASS")
}

// firstStatement returns the index of the file's first significant token
// after any :REGION blocks before it, which are text and no statement (the
// SSL runner makes a class whose :CLASS follows one, and refuses one after
// an inline-code block: "Unsupported directive :CLASS"), or -1.
func firstStatement(tokens []lexer.Token) int {
	first := nextSignificantTokenIndex(tokens, 0)
	for first >= 0 && isRegionKeyword(tokens[first]) {
		first = nextSignificantTokenIndex(tokens, regionEnd(tokens, first)+1)
	}
	return first
}

// isRegionKeyword reports whether t is the :REGION keyword.
func isRegionKeyword(t lexer.Token) bool {
	return t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":REGION")
}

// regionEnd returns the index of the `;` that ends the `:ENDREGION` of the
// :REGION keyword at i, or the `:ENDINLINECODE` of a :BEGININLINECODE, or
// the last index when there is none. Both are text the script reads
// (GetRegion, GetInlineCode), no statement: a region may stand before
// :CLASS and after :EXITCASE, and either between :CLASS and :INHERIT (the
// SSL runner runs all of them).
func regionEnd(tokens []lexer.Token, i int) int {
	end := ":ENDREGION"
	if strings.EqualFold(tokens[i].Text, ":BEGININLINECODE") {
		end = ":ENDINLINECODE"
	}
	for j := i + 1; j < len(tokens); j++ {
		if tokens[j].Type == lexer.TokenKeyword && strings.EqualFold(tokens[j].Text, end) {
			if k := nextSignificantTokenIndex(tokens, j+1); k >= 0 && tokens[k].Text == ";" {
				return k
			}
			return j
		}
	}
	return len(tokens) - 1
}

// objectMethodsBeyondTheReference are methods every object has that the
// type reference's `object` does not list: the SSL runner runs
// `Me:GetMethods()` and the others in a class with no :INHERIT, where it
// fails a name no object has ("Invalid method in call"). The first three
// are in docs/ssl-reference/classes.md.
var objectMethodsBeyondTheReference = map[string]bool{
	"getmethods": true, "getproperties": true, "tojson": true, "overridepropertyhandlers": true,
	// The property handlers OverridePropertyHandlers names call these to
	// reach the property itself (["AB","AB",true] in the SSL runner);
	// Invoke and GetDynamicFieldNames compile and fail only when run.
	"_callbuiltinsetproperty": true, "_callbuiltingetproperty": true, "_callbuiltinisproperty": true,
	"invoke": true, "getdynamicfieldnames": true,
}

// everyObjectHas reports whether name, lowercased, is a method every
// object has (AddProperty, IsMethod, ...; the type reference's `object`,
// and objectMethodsBeyondTheReference), or the constructor, which is run
// whether or not a class writes one.
func everyObjectHas(name string) bool {
	if name == "constructor" || objectMethodsBeyondTheReference[name] {
		return true
	}
	for _, member := range constants.GeneratedTypeDetails["object"].Members {
		if member.Kind != "Method" {
			continue
		}
		if own, _, _ := strings.Cut(member.Name, "("); strings.EqualFold(own, name) {
			return true
		}
	}
	return false
}
