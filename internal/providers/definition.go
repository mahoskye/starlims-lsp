package providers

import (
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// Location represents a location in a document.
type Location struct {
	URI   string
	Range Range
}

// FindDefinition finds the definition for a symbol.
// Respects scope precedence: local/parameter variables take precedence over public variables.
// Also supports go-to-definition for DoProc/ExecFunction string targets.
func FindDefinition(text string, line, column int, uri string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) *Location {
	// First, check if cursor is inside a DoProc/ExecFunction string target
	if loc := findDoProcDefinition(text, line, column, uri, procedures); loc != nil {
		return loc
	}

	// A word inside a comment or a string is prose, not a symbol use
	// (issue #255). Dispatch strings were handled above; the other use a
	// string holds is the variable of a `?name?` placeholder.
	tokens := lexText(text)
	if InlineBodyAt(tokens)(Position{Line: line - 1, Character: column - 1}) {
		return nil
	}
	if dp := dottedProcedureAt(tokens, line, column, procedures); dp != nil {
		return &Location{URI: uri, Range: ProcedureNameRange(tokens, *dp)}
	}
	if dotted, _, block, ok := dottedIdentifierAt(tokens, line, column); ok {
		if p := block.parameter(dotted); p != nil {
			return &Location{URI: uri, Range: Range{
				Start: Position{Line: p.Line - 1, Character: p.Column - 1},
				End:   Position{Line: p.Line - 1, Character: p.Column - 1 + utf8.RuneCountInString(p.Name)},
			}}
		}
		if info := dottedVariableDeclInfo(tokens, dotted, procedures, line, column); info != nil {
			return &Location{URI: uri, Range: Range{
				Start: Position{Line: info.Line - 1, Character: info.Column - 1},
				End:   Position{Line: info.Line - 1, Character: info.Column - 1 + utf8.RuneCountInString(info.Name)},
			}}
		}
		return nil
	}
	variables = nonInlineVariables(tokens, variables)
	use, inText := useInText(tokens, text, line, column)
	if inText && (use == nil || use.role != parser.RoleVariable) {
		return nil
	}

	word := lexer.GetWordAtPosition(text, line, column)

	// The letters of `.T.` or `.AND.` are no identifier: a variable `t`
	// is not what they name (rename A25 refuses them for the same reason).
	if word == "" || wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return nil
	}

	wordLower := strings.ToLower(word)

	// What the identifier under the cursor *is* decides which symbol table
	// to consult (issue #184). Without it, `oRec:sName` jumped to a local
	// variable named sName, and a variable jumped to a like-named
	// procedure because procedures were searched first.
	cursorRole := roleAtTextPosition(text, line, column)
	if use != nil {
		// The tree does not look into a string: a placeholder's name is
		// a variable.
		cursorRole = use.role
	}
	if cursorRole == parser.RoleMember {
		// A property or method belongs to the receiver's type, which is
		// not resolved here; jumping to a like-named local would be a
		// wrong answer, and no answer is better than a wrong one.
		return nil
	}
	// A :LABEL, :REGION or :BEGININLINECODE name is its own: no variable
	// or procedure of that spelling is what it names.
	if cursorRole == parser.RoleInstantiation || cursorRole == parser.RoleLabelName || cursorRole == parser.RoleBlockName {
		return nil
	}

	// A parameter of the code block the cursor is in hides every other
	// meaning of its name.
	if p := CodeBlockAt(tokens, line, column).parameter(word); p != nil && symbolFamily(cursorRole) == familyVariable {
		return &Location{URI: uri, Range: Range{
			Start: Position{Line: p.Line - 1, Character: p.Column - 1},
			End:   Position{Line: p.Line - 1, Character: p.Column - 1 + utf8.RuneCountInString(p.Name)},
		}}
	}

	// Check if it's a procedure
	if cursorRole != parser.RoleVariable && cursorRole != parser.RoleDeclaredName {
		if loc := procedureLocation(tokens, word, uri, procedures); loc != nil {
			return loc
		}
	}

	// Find which procedure contains the cursor position (for scope awareness).
	// Use token-span lookup so two procedures on the same line stay isolated.
	spans := buildProcSpans(tokens, procedures)
	var cursorSpan *procSpan
	if len(spans) > 0 {
		cursorSpan = findProcSpan(spans, line, column)
	}
	var cursorProc *parser.ProcedureInfo
	if cursorSpan != nil {
		cursorProc = cursorSpan.proc
	} else if len(spans) == 0 && procedures != nil {
		cursorProc = parser.FindProcedureAtLine(procedures, line)
	}

	// Check for variables with scope precedence:
	// 1. First look for local/parameter variable in current procedure
	// 2. Then look for public variable
	// 3. Then fallback to any declared variable (for cases where procedures info isn't provided)

	// Step 1: Look for local/parameter variable in current procedure
	if cursorProc != nil {
		for _, v := range variables {
			if strings.ToLower(v.Name) == wordLower {
				if v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter {
					inProc := false
					if cursorSpan != nil {
						inProc = procSpanContains(*cursorSpan, v.Line, v.Column)
					} else {
						inProc = v.Line >= cursorProc.StartLine && v.Line <= cursorProc.EndLine
					}
					if inProc {
						return &Location{
							URI: uri,
							Range: Range{
								Start: Position{Line: v.Line - 1, Character: v.Column - 1},
								End:   Position{Line: v.Line - 1, Character: v.Column - 1 + utf8.RuneCountInString(v.Name)},
							},
						}
					}
				}
			}
		}
	}

	// Step 2: Look for public variable
	for _, v := range variables {
		if strings.ToLower(v.Name) == wordLower {
			if v.Scope == parser.ScopePublic {
				return &Location{
					URI: uri,
					Range: Range{
						Start: Position{Line: v.Line - 1, Character: v.Column - 1},
						End:   Position{Line: v.Line - 1, Character: v.Column - 1 + utf8.RuneCountInString(v.Name)},
					},
				}
			}
		}
	}

	// Step 3: Fallback. Without procedure info — a script with no
	// :PROCEDURE blocks, where ExtractProcedures returns nil — there is no
	// scope to respect, so any match wins. With procedure info, only
	// file-level declarations qualify — another procedure's local is out of
	// scope at the cursor and must not be surfaced (issue #41).
	for _, v := range variables {
		if strings.ToLower(v.Name) != wordLower {
			continue
		}
		if procedures != nil && findProcAtPos(spans, procedures, v.Line, v.Column) != nil {
			continue
		}
		return &Location{
			URI: uri,
			Range: Range{
				Start: Position{Line: v.Line - 1, Character: v.Column - 1},
				End:   Position{Line: v.Line - 1, Character: v.Column - 1 + utf8.RuneCountInString(v.Name)},
			},
		}
	}

	return nil
}

// dottedProcedureAt returns the procedure whose dotted name (e.g. `:PROCEDURE A.B;`)
// covers the 1-based cursor position (either on its declaration header or inside a
// same-file `DoProc("A.B")` dispatch target).
func dottedProcedureAt(tokens []lexer.Token, line, column int, procedures []parser.ProcedureInfo) *parser.ProcedureInfo {
	pos := Position{Line: line - 1, Character: column - 1}
	inline := InlineBodyAt(tokens)
	for i := range procedures {
		proc := &procedures[i]
		if !strings.Contains(proc.Name, ".") {
			continue
		}
		r := ProcedureNameRange(tokens, *proc)
		if inline(r.Start) {
			continue
		}
		if r.Start.Line == pos.Line && pos.Character >= r.Start.Character && pos.Character <= r.End.Character {
			return proc
		}
	}
	if dt := DispatchTargetAt(tokens, line, column); dt != nil && dt.IsDoProc && strings.Contains(dt.Raw, ".") {
		for i := range procedures {
			if strings.EqualFold(procedures[i].Name, dt.Raw) && !inline(ProcedureNameRange(tokens, procedures[i]).Start) {
				return &procedures[i]
			}
		}
	}
	return nil
}

// FindReferencesWithScope finds all references to a symbol with scope awareness.
// For local variables and parameters, only returns references within the same procedure.
// For public variables and procedures, returns all references in the document.
func FindReferencesWithScope(text string, line, column int, uri string, includeDeclaration bool, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) []Location {
	tokens := lexText(text)
	dp := dottedProcedureAt(tokens, line, column, procedures)
	_, _, _, di := dottedIdentifierAt(tokens, line, column)
	word := lexer.GetWordAtPosition(text, line, column)

	if word == "" && dp == nil && !di {
		return nil
	}

	// The letters of `.T.`, `.AND.` or `:IF` are part of their token, not
	// an identifier: no symbol is under the cursor (issue #378).
	if dp == nil && !di && wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return nil
	}
	// A word of an :INCLUDE or :INHERIT path names a script, never a
	// variable or procedure of its spelling; a class's references are the
	// server's (feature.references).
	if dp == nil && roleAtTextPosition(text, line, column) == parser.RoleModulePath {
		return nil
	}

	var locations []Location
	matches := findReferenceOccurrences(text, line, column, procedures, variables).matches
	for _, o := range matches {
		locations = append(locations, Location{URI: uri, Range: o.Range})
	}
	if includeDeclaration {
		return locations
	}
	if len(matches) > 0 && matches[0].binding != 0 {
		return locations[1:] // a code block starts with its parameter list
	}

	decl, found := declarationPosition(tokens, text, line, column, procedures, variables)
	if !found {
		return locations
	}
	var uses []Location
	for _, loc := range locations {
		if loc.Range.Start.Line != decl.Line || decl.Character < loc.Range.Start.Character || decl.Character >= loc.Range.End.Character {
			uses = append(uses, loc)
		}
	}
	return uses
}

// referenceSet is the outcome of one reference search.
type referenceSet struct {
	// all is every occurrence in the document, matches those of the symbol
	// under the cursor.
	all, matches []occurrence
	tokens       []lexer.Token
	// family is the cursor's symbol family, familyNone when the cursor's
	// position says nothing about which symbol is meant.
	family int
	// scope is the procedure the symbol is local to, nil when file-wide.
	scope     *parser.ProcedureInfo
	scopeSpan *procSpan
	spans     []procSpan

	procedures []parser.ProcedureInfo
	variables  []parser.VariableInfo
}

// declaresLocal reports whether proc declares name (in lower case) as a
// local or parameter of its own.
func declaresLocal(variables []parser.VariableInfo, proc *parser.ProcedureInfo, name string) bool {
	for _, v := range variables {
		if strings.EqualFold(v.Name, name) &&
			(v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter) &&
			v.Line >= proc.StartLine && v.Line <= proc.EndLine {
			return true
		}
	}
	return false
}

func declaresLocalInSpan(variables []parser.VariableInfo, sp procSpan, name string) bool {
	for _, v := range variables {
		if strings.EqualFold(v.Name, name) &&
			(v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter) &&
			procSpanContains(sp, v.Line, v.Column) {
			return true
		}
	}
	return false
}

// findReferenceOccurrences resolves the symbol under a 1-based line/column
// and collects its occurrences.
func findReferenceOccurrences(text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) referenceSet {
	tokens, all := occurrencesShared(text)
	spans := buildProcSpans(tokens, procedures)
	set := referenceSet{all: all, tokens: tokens, spans: spans, procedures: procedures, variables: variables}
	if InlineBodyAt(tokens)(Position{Line: line - 1, Character: column - 1}) {
		return set
	}
	if dp := dottedProcedureAt(tokens, line, column, procedures); dp != nil {
		word := strings.ToLower(dp.Name)
		set.family = familyProcedure
		for _, o := range set.all {
			if o.inInline {
				continue
			}
			if o.lower == word && o.binding == 0 && rolesReferToSameSymbol(parser.RoleProcedureName, o.role) {
				set.matches = append(set.matches, o)
			}
		}
		return set
	}
	if dotted, rng, _, ok := dottedIdentifierAt(tokens, line, column); ok {
		lower := strings.ToLower(dotted)
		cursor := occurrenceAt(set.all, rng.Start)
		if cursor == nil || cursor.lower != lower {
			return set
		}
		set.family = familyVariable
		if cursor.binding != 0 {
			for _, o := range set.all {
				if o.binding == cursor.binding {
					set.matches = append(set.matches, o)
				}
			}
			return set
		}
		if dottedVariableDeclInfo(tokens, dotted, procedures, line, column) == nil {
			return set
		}
		if sp := findProcSpan(spans, line, column); sp != nil && declaresDottedLocalInSpan(tokens, *sp, lower) {
			set.scope = sp.proc
			set.scopeSpan = sp
		}
		var shadowingSpans []procSpan
		if set.scope == nil {
			for _, sp := range spans {
				if declaresDottedLocalInSpan(tokens, sp, lower) {
					shadowingSpans = append(shadowingSpans, sp)
				}
			}
		}
		for _, o := range set.all {
			if o.inInline || o.lower != lower || o.binding != 0 {
				continue
			}
			at, col := o.Range.Start.Line+1, o.Range.Start.Character+1
			if set.scopeSpan != nil {
				if !procSpanContains(*set.scopeSpan, at, col) {
					continue
				}
			} else if len(shadowingSpans) > 0 {
				if sp := findProcSpan(shadowingSpans, at, col); sp != nil {
					continue
				}
			}
			set.matches = append(set.matches, o)
		}
		return set
	}
	word := strings.ToLower(lexer.GetWordAtPosition(text, line, column))
	startCol, ok := wordStartColumn(text, line, column)
	if word == "" || !ok {
		return set
	}
	// A word in a comment or in the text of a string is not a use of the
	// symbol it spells, so nothing is asked about from there.
	if use, inText := useInText(tokens, text, line, column); inText && use == nil {
		return set
	}

	cursorRole := parser.RoleUnclassified
	if cursor := occurrenceAt(set.all, Position{Line: line - 1, Character: startCol - 1}); cursor != nil && cursor.lower == word {
		cursorRole = cursor.role
		// A code-block parameter lives and dies with its block.
		if cursor.binding != 0 {
			set.family = familyVariable
			for _, o := range set.all {
				if o.binding == cursor.binding {
					set.matches = append(set.matches, o)
				}
			}
			return set
		}
	}
	set.family = symbolFamily(cursorRole)

	// Only a variable can be local to a procedure. A procedure that
	// declares a local of its own name is still the procedure when the
	// cursor is on its header, a call or a dispatch string.
	mayBeVariable := set.family == familyVariable || set.family == familyNone
	if mayBeVariable {
		if len(spans) > 0 {
			if sp := findProcSpan(spans, line, column); sp != nil && declaresLocalInSpan(variables, *sp, word) {
				set.scope = sp.proc
				set.scopeSpan = sp
			}
		} else if proc := parser.FindProcedureAtLine(procedures, line); proc != nil && declaresLocal(variables, proc, word) {
			set.scope = proc
		}
	}

	// A file-wide subject (a top-level or :PUBLIC variable) is shadowed
	// inside any procedure that declares the same name as a local or
	// parameter — mirroring definition's local-over-global precedence
	// (A4). Those procedures' variable occurrences belong to their own
	// local (issue #258).
	var shadowing []parser.ProcedureInfo
	var shadowingSpans []procSpan
	if set.scope == nil {
		if len(spans) > 0 {
			for _, sp := range spans {
				if declaresLocalInSpan(variables, sp, word) {
					shadowingSpans = append(shadowingSpans, sp)
				}
			}
		} else {
			for i := range procedures {
				if declaresLocal(variables, &procedures[i], word) {
					shadowing = append(shadowing, procedures[i])
				}
			}
		}
	}

	var inlineSubstBlocks map[string]bool
	if symbolFamily(cursorRole) != familyProcedure {
		for _, f := range inlineFetches(tokens) {
			for _, name := range f.list {
				if strings.EqualFold(name, word) {
					if inlineSubstBlocks == nil {
						inlineSubstBlocks = map[string]bool{}
					}
					inlineSubstBlocks[f.block] = true
					break
				}
			}
		}
	}

	for _, o := range set.all {
		if o.lower != word || o.binding != 0 || !rolesReferToSameSymbol(cursorRole, o.role) {
			continue
		}
		if o.inInline && !inlineSubstBlocks[inlineBlockAtPos(tokens, o.Range.Start)] {
			continue
		}
		at, col := o.Range.Start.Line+1, o.Range.Start.Character+1
		if set.scopeSpan != nil {
			if !procSpanContains(*set.scopeSpan, at, col) {
				continue
			}
		} else if set.scope != nil && (at < set.scope.StartLine || at > set.scope.EndLine) {
			continue
		}
		if f := symbolFamily(o.role); f == familyVariable || f == familyNone {
			shadowed := false
			if len(shadowingSpans) > 0 {
				for _, sp := range shadowingSpans {
					if procSpanContains(sp, at, col) {
						shadowed = true
						break
					}
				}
			} else {
				for _, proc := range shadowing {
					shadowed = shadowed || (at >= proc.StartLine && at <= proc.EndLine)
				}
			}
			if shadowed {
				continue
			}
		}
		set.matches = append(set.matches, o)
	}
	return set
}

// declarationPosition resolves where the symbol under the cursor is
// declared, from the parsed symbols so it can be excluded under
// includeDeclaration=false regardless of where the request originated
// (issue #42).
func declaresDottedLocalInSpan(tokens []lexer.Token, span procSpan, lower string) bool {
	inline := InlineBodyAt(tokens)
	for _, decl := range parser.CollectDeclarations(tokens) {
		if decl.Scope == parser.ScopePublic {
			continue
		}
		for _, idx := range decl.Indices {
			tok := tokens[idx]
			if inline(Position{Line: tok.Line - 1, Character: tok.Column - 1}) {
				continue
			}
			if !procSpanContains(span, tok.Line, tok.Column) {
				continue
			}
			if raw, _ := dottedNameFromOpt(tokens, idx, false); raw == lower {
				return true
			}
		}
	}
	return false
}

func declarationPosition(tokens []lexer.Token, text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) (Position, bool) {
	if dp := dottedProcedureAt(tokens, line, column, procedures); dp != nil {
		return ProcedureNameRange(tokens, *dp).Start, true
	}
	if dotted, _, block, ok := dottedIdentifierAt(tokens, line, column); ok {
		if p := block.parameter(dotted); p != nil {
			return Position{Line: p.Line - 1, Character: p.Column - 1}, true
		}
		if info := dottedVariableDeclInfo(tokens, dotted, procedures, line, column); info != nil {
			return Position{Line: info.Line - 1, Character: info.Column - 1}, true
		}
		return Position{}, false
	}
	word := lexer.GetWordAtPosition(text, line, column)
	lines := strings.Split(text, "\n")
	family := symbolFamily(roleAtTextPosition(text, line, column))

	// Procedure declaration: the name after its :PROCEDURE, on a later
	// line or past a comment as well. A variable that shares a
	// procedure's name has its own declaration.
	if family != familyVariable {
		inline := InlineBodyAt(tokens)
		for _, proc := range procedures {
			if strings.EqualFold(proc.Name, word) && !inline(ProcedureNameRange(tokens, proc).Start) {
				return ProcedureNameRange(tokens, proc).Start, true
			}
		}
	}

	spans := buildProcSpans(tokens, procedures)
	if declLine, declChar, found := resolveDeclarationPosition(
		strings.ToLower(word), nonInlineVariables(tokens, variables), procedures, spans, line, column); found {
		return Position{Line: declLine, Character: declChar}, true
	}

	// Fallback: without parsed symbol info (or when the symbol has no known
	// declaration), keep the original cursor-line heuristic — the declaration
	// is only detected when the request position sits on it.
	if line > 0 && line <= len(lines) {
		cursorLine := strings.ToLower(lines[line-1])
		for _, keyword := range []string{":declare", ":parameters", ":public", ":procedure"} {
			if strings.Contains(cursorLine, keyword) {
				return Position{Line: line - 1, Character: column - 1}, true
			}
		}
	}
	return Position{}, false
}

// resolveDeclarationPosition locates a variable's declaration from the
// parsed variables (0-based line, rune column within the line). Scope
// precedence mirrors FindDefinition: local/parameter in the cursor's
// procedure, then public, then any declared variable. Returns found=false
// when the variable has no known declaration.
func resolveDeclarationPosition(wordLower string, variables []parser.VariableInfo, procedures []parser.ProcedureInfo, spans []procSpan, line, column int) (int, int, bool) {
	match := func(v parser.VariableInfo) (int, int, bool) {
		return v.Line - 1, v.Column - 1, true
	}

	var cursorSpan *procSpan
	var cursorProc *parser.ProcedureInfo
	if len(spans) > 0 {
		cursorSpan = findProcSpan(spans, line, column)
		if cursorSpan != nil {
			cursorProc = cursorSpan.proc
		}
	} else {
		cursorProc = parser.FindProcedureAtLine(procedures, line)
	}

	// Local/parameter variable declared in the cursor's procedure.
	if cursorProc != nil {
		for _, v := range variables {
			if strings.ToLower(v.Name) == wordLower &&
				(v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter) {
				inProc := false
				if cursorSpan != nil {
					inProc = procSpanContains(*cursorSpan, v.Line, v.Column)
				} else {
					inProc = v.Line >= cursorProc.StartLine && v.Line <= cursorProc.EndLine
				}
				if inProc {
					return match(v)
				}
			}
		}
	}

	// Public variable.
	for _, v := range variables {
		if strings.ToLower(v.Name) == wordLower && v.Scope == parser.ScopePublic {
			return match(v)
		}
	}

	// Top-level variable (outside every procedure), matching FindDefinition
	// Step 3 so a local inside an earlier procedure never shadows a top-level
	// :DECLARE (feature.references A2/A8).
	for _, v := range variables {
		if strings.ToLower(v.Name) == wordLower && findProcAtPos(spans, procedures, v.Line, v.Column) == nil {
			return match(v)
		}
	}

	// Fallback: any declared variable.
	for _, v := range variables {
		if strings.ToLower(v.Name) == wordLower {
			return match(v)
		}
	}

	return 0, 0, false
}

// wordInKeywordOrOperatorToken reports whether the word at a 1-based
// line/column (as lexer.GetWordAtPosition reads it) is the lettered part of
// a keyword, literal or operator token: the `T` of `.T.`, the `AND` of
// `.AND.`, the `IF` of `:IF`, or `NIL`. The word is taken without the
// token's punctuation, so it looks like an identifier and is not one
// (issue #378). A cursor that also touches an adjacent identifier — the end
// of `.NOT.` in `.NOT.bDone` — reads that identifier as its word, and this
// reports false for it.
// dotGluedIdent reports whether tokens[i] is a TokenIdentifier (or NIL literal
// keyword) glued with zero whitespace directly after a dot-ended TokenUnknown
// (`.b.` of `o.b.AND`, `o.b.NIL`) or a dotted boolean literal `.T.`/`.F.`
// (`o.t.AND`, `o.t.NIL`). Such a token is never a standalone variable or
// literal (unlike `.NOT.bDone`, `.AND.bA`, `.NOT.NIL`, which follow a
// TokenOperator).
func dotGluedIdent(tokens []lexer.Token, i int) bool {
	if i <= 0 || i >= len(tokens) {
		return false
	}
	t := tokens[i]
	if t.Type != lexer.TokenIdentifier && !(t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, "NIL")) {
		return false
	}
	prev := tokens[i-1]
	if prev.Offset+prev.RuneLen() != t.Offset {
		return false
	}
	if prev.Type == lexer.TokenUnknown && strings.HasSuffix(prev.Text, ".") {
		return true
	}
	if prev.Type == lexer.TokenKeyword && (strings.EqualFold(prev.Text, ".T.") || strings.EqualFold(prev.Text, ".F.")) {
		return true
	}
	// Glued-left `.AND.`/`.OR.`/`.NOT.` (`o.AND.Request`, `o.AND.b`,
	// `Request.AND.Response`) fuses into one name in SSL (diag.glued_logical_operator).
	// Spaced-left `o .AND.Request` and `.NOT.bDone` have gluedLogicalOperator == false.
	if gluedLogicalOperator(tokens, i-1) {
		return true
	}
	if isDotGluedLogicalOp(tokens, i-1) {
		return true
	}
	// SSL has no implicit multiplication: an identifier (or NIL) glued with
	// zero whitespace after any TokenNumber (`GetObj().v2_3`, `GetObj().t.2_3`,
	// `o.2_3`, `o.b.2.5_3`, `7e2`, `.5e2`, `2_3`) is never a standalone symbol.
	return prev.Type == lexer.TokenNumber
}

// hasAdjacentDotNumber reports whether tokens[i] is a TokenIdentifier
// immediately followed (zero whitespace) by a dot-leading TokenNumber
// (`.2` in `o.2`, `o.2_3`, `Request.2_3`). SSL has no implicit multiplication,
// so this is a dot-access chain rather than a standalone variable or ambient.
func hasAdjacentDotNumber(tokens []lexer.Token, i int) bool {
	if i < 0 || i+1 >= len(tokens) || tokens[i].Type != lexer.TokenIdentifier {
		return false
	}
	next := tokens[i+1]
	return next.Type == lexer.TokenNumber && strings.HasPrefix(next.Text, ".") &&
		tokens[i].Offset+tokens[i].RuneLen() == next.Offset
}

// hasGluedLogicalOrBareDotAfter reports whether tokens[i] (a TokenIdentifier)
// is immediately followed (zero whitespace) by a glued-left logical operator
// (`o.AND.b`, `Request.AND.Response`) or a malformed trailing/double dot chain
// (`o.;`, `o..;`, `o.b.;`, `o.b.t.;`, `o.b.c.;`, `o.b..c;`, `o.v2.;`,
// `Request.b.;`) where dottedNameFromOpt returns "".
func hasGluedLogicalOrBareDotAfter(tokens []lexer.Token, i int) bool {
	if i < 0 || i+1 >= len(tokens) || tokens[i].Type != lexer.TokenIdentifier {
		return false
	}
	next := tokens[i+1]
	if tokens[i].Offset+tokens[i].RuneLen() != next.Offset {
		return false
	}
	if gluedLogicalOperator(tokens, i+1) {
		return true
	}
	if next.Type == lexer.TokenUnknown && strings.HasPrefix(next.Text, ".") {
		if _, end := dottedNameFromOpt(tokens, i, false); gluedLogicalOperator(tokens, end) {
			return true
		}
	}
	if next.Type == lexer.TokenUnknown && strings.HasPrefix(next.Text, ".") {
		name, _ := dottedNameFromOpt(tokens, i, false)
		return name == ""
	}
	return false
}

// hasUnclosedLogicalOpAfter reports whether tokens[i] (or the dotted chain
// starting at i) is immediately followed without whitespace by an unclosed
// logical operator (`.AND d`, `.OR d`, `.NOT d`). Callers only consult this
// after dottedIdentifierAt has already matched any declared dotted variable
// such as `a.AND` or `o.b.c.AND`.
func hasUnclosedLogicalOpAfter(tokens []lexer.Token, i int) bool {
	if i < 0 || i+1 >= len(tokens) || tokens[i].Type != lexer.TokenIdentifier {
		return false
	}
	_, end := dottedNameFrom(tokens, i)
	return isUnclosedLogicalOpAt(tokens, end)
}

func wordInKeywordOrOperatorToken(tokens []lexer.Token, text string, line, column int) bool {
	startCol, ok := wordStartColumn(text, line, column)
	if !ok {
		return false
	}
	// Keyword, operator, unknown dot-prefixed, and dot-glued tail tokens never span lines.
	tokens, _ = tokensAround(tokens, line, column)
	if idx := tokenIndexAtPosition(tokens, line, startCol); idx >= 0 && (hasAdjacentDotNumber(tokens, idx) || hasGluedLogicalOrBareDotAfter(tokens, idx) || hasUnclosedLogicalOpAfter(tokens, idx)) {
		return true
	}
	i := tokenIndexAtPosition(tokens, line, startCol)
	if i >= 0 && isParityShiftedDotKeyword(tokens, i+1) {
		return true
	}
	return i >= 0 && (tokens[i].Type == lexer.TokenKeyword || tokens[i].Type == lexer.TokenOperator || tokens[i].Type == lexer.TokenUnknown || dotGluedIdent(tokens, i) || dottedNameAround(tokens, i) != "")
}

func wordInUnknownToken(tokens []lexer.Token, text string, line, column int) bool {
	startCol, ok := wordStartColumn(text, line, column)
	if !ok {
		return false
	}
	tokens, _ = tokensAround(tokens, line, column)
	i := tokenIndexAtPosition(tokens, line, startCol)
	if i >= 0 && isParityShiftedDotKeyword(tokens, i+1) {
		return true
	}
	if i >= 0 && (hasAdjacentDotNumber(tokens, i) || hasGluedLogicalOrBareDotAfter(tokens, i) || hasUnclosedLogicalOpAfter(tokens, i)) {
		return true
	}
	return i >= 0 && (tokens[i].Type == lexer.TokenUnknown || dotGluedIdent(tokens, i) || dottedNameAround(tokens, i) != "")
}

// wordStartColumn returns the 1-based rune column where the word at a
// 1-based line/column starts, using lexer.GetWordAtPosition's boundaries;
// ok is false when no word is there.
func wordStartColumn(text string, line, column int) (int, bool) {
	lines := strings.Split(text, "\n")
	if line < 1 || line > len(lines) {
		return 0, false
	}
	runes := []rune(lines[line-1])
	if column < 1 || column > len(runes)+1 {
		return 0, false
	}
	start, end := column-1, column-1
	for start > 0 && isIdentifierRune(runes[start-1]) {
		start--
	}
	for end < len(runes) && isIdentifierRune(runes[end]) {
		end++
	}
	if start == end {
		return 0, false
	}
	return start + 1, true
}

// isDispatchTargetMatch reports whether the match inside the string token at
// stringIdx is a DoProc target that names a procedure of the script: the
// string must be the first argument of a DoProc call and the match must
// cover the whole string content (a string merely mentioning the name is
// not a call). A one-part ExecFunction name is a script's, never a
// procedure's (the SSL runner: it never reaches the caller's own or
// included procedures).
func isDispatchTargetMatch(tokens []lexer.Token, stringIdx, matchOffset, matchLen int) bool {
	tok := tokens[stringIdx]

	// One string literal alone, as the cross-file readers take it
	// (targetLiteral): a bracket string is a target, a piece of a
	// concatenation is not.
	content, ok := targetLiteral(tokens, stringIdx)
	if !ok {
		return false
	}

	// The match must be the entire string content.
	if matchOffset != tok.Offset+1 || matchLen != utf8.RuneCountInString(content) {
		return false
	}

	// Walk back: the string must directly follow "(" which follows a
	// DoProc/ExecFunction identifier.
	i := stringIdx - 1
	for i >= 0 && (tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment) {
		i--
	}
	if i < 0 || tokens[i].Type != lexer.TokenPunctuation || tokens[i].Text != "(" {
		return false
	}
	i--
	for i >= 0 && (tokens[i].Type == lexer.TokenWhitespace || tokens[i].Type == lexer.TokenComment) {
		i--
	}
	if i < 0 || tokens[i].Type != lexer.TokenIdentifier || followsMemberColon(tokens, i) {
		return false
	}
	if IsDotGluedName(tokens, i) {
		return false
	}
	return strings.EqualFold(tokens[i].Text, "doproc")
}

// findDoProcDefinition checks if the cursor is inside a 1-part DoProc
// string target and returns the same-file procedure it
// names. The target is found by the token walk (ExtractCallSites), so a call
// split across lines resolves and a call-shaped comment never does
// (issue #255).
func findDoProcDefinition(text string, line, column int, uri string, procedures []parser.ProcedureInfo) *Location {
	tokens := lexText(text)
	dt := DispatchTargetAt(tokens, line, column)
	if dt == nil || len(dt.Parts) != 1 || !dt.IsDoProc {
		return nil
	}
	return procedureLocation(tokens, dt.Parts[0], uri, procedures)
}

// procedureLocation returns the location of the same-file procedure named
// name (case-insensitive), ranged over exactly the name on its :PROCEDURE
// line, or nil.
func procedureLocation(tokens []lexer.Token, name, uri string, procedures []parser.ProcedureInfo) *Location {
	inline := InlineBodyAt(tokens)
	for _, proc := range procedures {
		if strings.EqualFold(proc.Name, name) {
			r := ProcedureNameRange(tokens, proc)
			if inline(r.Start) {
				continue
			}
			return &Location{URI: uri, Range: r}
		}
	}
	return nil
}

// rolesReferToSameSymbol reports whether an occurrence playing role `other`
// can be the same symbol as the one under the cursor playing role `cursor`.
// Either role being unclassified means the tree makes no claim, so the
// word match stands.
func rolesReferToSameSymbol(cursor, other parser.IdentifierRole) bool {
	if cursor == parser.RoleUnclassified || other == parser.RoleUnclassified {
		return true
	}
	return symbolFamily(cursor) == symbolFamily(other)
}

// Symbol families, see symbolFamily.
const (
	familyNone = iota
	familyVariable
	familyProcedure
	familyMember
	familyClass
	familyLabel
	familyModule
	familyBlock
)

// symbolFamily groups roles that can denote the same symbol. A variable
// and its declaration are one symbol; a procedure and its call sites are
// another; a member name belongs to whatever object supplies it, and a
// class name to the inventory — neither can be the file's variable or
// procedure of the same spelling. Neither can a label, a word of an
// :INCLUDE or :INHERIT path, or the name of a :REGION.
func symbolFamily(role parser.IdentifierRole) int {
	switch role {
	case parser.RoleVariable, parser.RoleDeclaredName:
		return familyVariable
	case parser.RoleCall, parser.RoleProcedureName:
		return familyProcedure
	case parser.RoleMember:
		return familyMember
	case parser.RoleInstantiation, parser.RoleClassName:
		return familyClass
	case parser.RoleLabelName:
		return familyLabel
	case parser.RoleModulePath:
		return familyModule
	case parser.RoleBlockName:
		return familyBlock
	default:
		return familyNone
	}
}

// CursorMayNameProcedure reports whether the identifier at a 1-based
// line/column of text can name a procedure: a procedure header, a call
// callee, or a position the expression tree makes no claim about (a word
// inside a DoProc/ExecFunction string is unclassified). A member name, a
// variable, a declared name, or a class name never names the file's
// procedure of the same spelling (issue #255). Neither do the letters of
// a keyword, literal or operator token, which are unclassified only
// because they are not an identifier at all (issue #378), nor does a word
// of a comment or of a string that is no dispatch target.
func CursorMayNameProcedure(text string, line, column int) bool {
	tokens := lexText(text)
	if wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return false
	}
	// In a comment or a string only a dispatch target names a procedure.
	if use, inText := useInText(tokens, text, line, column); inText {
		return use != nil && symbolFamily(use.role) == familyProcedure
	}
	switch roleAtTextPosition(text, line, column) {
	case parser.RoleUnclassified, parser.RoleProcedureName, parser.RoleCall:
		return true
	default:
		return false
	}
}

// cursorOnMember reports whether the identifier at a 1-based line/column is
// the member name of a `:` access.
func cursorOnMember(text string, line, column int) bool {
	return roleAtTextPosition(text, line, column) == parser.RoleMember
}

// roleAtTextPosition classifies the identifier whose word touches a 1-based
// line/column of a source text. The word is found first, so a cursor at its
// end reads the same role as one inside it.
func roleAtTextPosition(text string, line, column int) parser.IdentifierRole {
	startCol, ok := wordStartColumn(text, line, column)
	if !ok {
		return parser.RoleUnclassified
	}
	whole, roles := lexRoles(text)
	tokens, block := tokensAround(whole, line, column)
	i := tokenIndexAtPosition(tokens, line, startCol)
	switch {
	case i < 0:
		return parser.RoleUnclassified
	case block != nil:
		return block.role(i)
	default:
		return roles[i]
	}
}
