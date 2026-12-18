package providers

import (
	"regexp"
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
	tokens := lexer.NewLexer(text).Tokenize()
	use, inText := useInText(tokens, text, line, column)
	if inText && (use == nil || use.role != parser.RoleVariable) {
		return nil
	}

	word := lexer.GetWordAtPosition(text, line, column)

	if word == "" {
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
	if cursorRole == parser.RoleInstantiation {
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

	// Find which procedure contains the cursor position (for scope awareness)
	var cursorProc *parser.ProcedureInfo
	if procedures != nil {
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
					// Check if this variable is declared within the current procedure
					if v.Line >= cursorProc.StartLine && v.Line <= cursorProc.EndLine {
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
		if procedures != nil && parser.FindProcedureAtLine(procedures, v.Line) != nil {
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

// FindReferences finds all references to a symbol.
// This is a simple text-based search without scope awareness.
// API (no production caller): the text-input form of FindReferencesWithScope, which the server calls.
func FindReferences(text string, line, column int, uri string, includeDeclaration bool) []Location {
	return FindReferencesWithScope(text, line, column, uri, includeDeclaration, nil, nil)
}

// FindReferencesWithScope finds all references to a symbol with scope awareness.
// For local variables and parameters, only returns references within the same procedure.
// For public variables and procedures, returns all references in the document.
func FindReferencesWithScope(text string, line, column int, uri string, includeDeclaration bool, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) []Location {
	word := lexer.GetWordAtPosition(text, line, column)

	if word == "" {
		return nil
	}

	tokens := lexer.NewLexer(text).Tokenize()

	// The letters of `.T.`, `.AND.` or `:IF` are part of their token, not
	// an identifier: no symbol is under the cursor (issue #378).
	if wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return nil
	}

	var locations []Location
	matches := findReferenceOccurrences(tokens, text, line, column, procedures, variables).matches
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
	// family is the cursor's symbol family, familyNone when the cursor's
	// position says nothing about which symbol is meant.
	family int
	// scope is the procedure the symbol is local to, nil when file-wide.
	scope *parser.ProcedureInfo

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

// findReferenceOccurrences resolves the symbol under a 1-based line/column
// and collects its occurrences.
func findReferenceOccurrences(tokens []lexer.Token, text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) referenceSet {
	set := referenceSet{all: scanOccurrences(tokens), procedures: procedures, variables: variables}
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
		if proc := parser.FindProcedureAtLine(procedures, line); proc != nil && declaresLocal(variables, proc, word) {
			set.scope = proc
		}
	}

	// A file-wide subject (a top-level or :PUBLIC variable) is shadowed
	// inside any procedure that declares the same name as a local or
	// parameter — mirroring definition's local-over-global precedence
	// (A4). Those procedures' variable occurrences belong to their own
	// local (issue #258).
	var shadowing []parser.ProcedureInfo
	if set.scope == nil {
		for i := range procedures {
			if declaresLocal(variables, &procedures[i], word) {
				shadowing = append(shadowing, procedures[i])
			}
		}
	}

	for _, o := range set.all {
		if o.lower != word || o.binding != 0 || !rolesReferToSameSymbol(cursorRole, o.role) {
			continue
		}
		at := o.Range.Start.Line + 1
		if set.scope != nil && (at < set.scope.StartLine || at > set.scope.EndLine) {
			continue
		}
		if f := symbolFamily(o.role); f == familyVariable || f == familyNone {
			shadowed := false
			for _, proc := range shadowing {
				shadowed = shadowed || (at >= proc.StartLine && at <= proc.EndLine)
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
func declarationPosition(tokens []lexer.Token, text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) (Position, bool) {
	word := lexer.GetWordAtPosition(text, line, column)
	lines := strings.Split(text, "\n")
	wordRegex := regexp.MustCompile(`(?i)\b` + escapeRegex(word) + `\b`)
	family := symbolFamily(roleAtTextPosition(text, line, column))

	if declLine, declChar, found := resolveDeclarationPosition(
		strings.ToLower(word), wordRegex, lines, procedures, variables,
		parser.FindProcedureAtLine(procedures, line), family); found {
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

// resolveDeclarationPosition locates the symbol's declaration from the parsed
// procedures/variables (0-based line, rune column within the line). Scope
// precedence mirrors FindDefinition: local/parameter in the cursor's
// procedure, then public, then any declared variable. Returns found=false
// when the symbol has no known declaration or no symbol info was provided.
func resolveDeclarationPosition(wordLower string, wordRegex *regexp.Regexp, lines []string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo, cursorProc *parser.ProcedureInfo, family int) (int, int, bool) {
	// Procedure declaration: the name on its :PROCEDURE line. A variable
	// that shares a procedure's name has its own declaration.
	for _, proc := range procedures {
		if family == familyVariable || strings.ToLower(proc.Name) != wordLower {
			continue
		}
		declLine := proc.StartLine - 1
		if declLine < 0 || declLine >= len(lines) {
			return 0, 0, false
		}
		if m := wordRegex.FindStringIndex(lines[declLine]); m != nil {
			return declLine, utf8.RuneCountInString(lines[declLine][:m[0]]), true
		}
		return declLine, 0, true
	}

	match := func(v parser.VariableInfo) (int, int, bool) {
		return v.Line - 1, v.Column - 1, true
	}

	// Local/parameter variable declared in the cursor's procedure.
	if cursorProc != nil {
		for _, v := range variables {
			if strings.ToLower(v.Name) == wordLower &&
				(v.Scope == parser.ScopeLocal || v.Scope == parser.ScopeParameter) &&
				v.Line >= cursorProc.StartLine && v.Line <= cursorProc.EndLine {
				return match(v)
			}
		}
	}

	// Public variable.
	for _, v := range variables {
		if strings.ToLower(v.Name) == wordLower && v.Scope == parser.ScopePublic {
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
func wordInKeywordOrOperatorToken(tokens []lexer.Token, text string, line, column int) bool {
	startCol, ok := wordStartColumn(text, line, column)
	if !ok {
		return false
	}
	// Keyword and operator tokens never span lines.
	tokens, _ = tokensAround(tokens, line, column)
	i := tokenIndexAtPosition(tokens, line, startCol)
	return i >= 0 && (tokens[i].Type == lexer.TokenKeyword || tokens[i].Type == lexer.TokenOperator)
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
// stringIdx is a DoProc/ExecFunction dispatch target: the string must be the
// first argument of a DoProc/ExecFunction call and the match must cover the
// whole string content (a string merely mentioning the name is not a call).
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
	if i < 0 || tokens[i].Type != lexer.TokenIdentifier {
		return false
	}
	name := strings.ToLower(tokens[i].Text)
	return name == "doproc" || name == "execfunction"
}

// escapeRegex escapes special regex characters.
func escapeRegex(s string) string {
	special := regexp.MustCompile(`[.*+?^${}()|[\]\\]`)
	return special.ReplaceAllStringFunc(s, func(m string) string {
		return `\` + m
	})
}

// findDoProcDefinition checks if the cursor is inside a 1-part
// DoProc/ExecFunction string target and returns the same-file procedure it
// names. The target is found by the token walk (ExtractCallSites), so a call
// split across lines resolves and a call-shaped comment never does
// (issue #255).
func findDoProcDefinition(text string, line, column int, uri string, procedures []parser.ProcedureInfo) *Location {
	tokens := lexer.NewLexer(text).Tokenize()
	dt := DispatchTargetAt(tokens, line, column)
	if dt == nil || len(dt.Parts) != 1 {
		return nil
	}
	return procedureLocation(tokens, dt.Parts[0], uri, procedures)
}

// procedureLocation returns the location of the same-file procedure named
// name (case-insensitive), ranged over exactly the name on its :PROCEDURE
// line, or nil.
func procedureLocation(tokens []lexer.Token, name, uri string, procedures []parser.ProcedureInfo) *Location {
	for _, proc := range procedures {
		if strings.EqualFold(proc.Name, name) {
			return &Location{URI: uri, Range: procedureNameSelectionRange(tokens, proc)}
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
	tokens := lexer.NewLexer(text).Tokenize()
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
	tokens, block := tokensAround(lexer.NewLexer(text).Tokenize(), line, column)
	i := tokenIndexAtPosition(tokens, line, startCol)
	switch {
	case i < 0:
		return parser.RoleUnclassified
	case block != nil:
		return block.role(i)
	default:
		return parser.IdentifierRoles(tokens)[i]
	}
}
