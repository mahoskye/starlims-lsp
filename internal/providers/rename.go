package providers

import (
	"fmt"
	"maps"
	"slices"
	"strings"
	"sync"
	"unicode"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// RenameResult contains the result of a rename operation.
type RenameResult struct {
	// Changes maps document URIs to the text edits for that document.
	Changes map[string][]TextEdit
}

// PrepareRenameResult contains the result of a prepare rename operation.
type PrepareRenameResult struct {
	Range       Range
	Placeholder string
}

// PrepareRename checks if a rename is valid at the given position.
// Returns nil if renaming is not allowed at this position.
func PrepareRename(text string, line, column int, uri string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) *PrepareRenameResult {
	tokens := lexText(text)

	// Dispatch-target last segment (issue #125): the procedure segment of a
	// dotted DoProc/ExecFunction string is renameable — the server carries
	// the edit workspace-wide. Category/script segments are not (script
	// rename is a file rename, out of scope), and 1-part targets keep the
	// string rejection below — same-file rename starts from the identifier.
	if dt := DispatchTargetAt(tokens, line, column); dt != nil && len(dt.Parts) >= 2 {
		lastSeg := dt.Parts[len(dt.Parts)-1]
		segStart := dt.Range.End.Character - utf8.RuneCountInString(lastSeg)
		if column-1 >= segStart && column-1 <= dt.Range.End.Character {
			return &PrepareRenameResult{
				Range: Range{
					Start: Position{Line: dt.Range.Start.Line, Character: segStart},
					End:   Position{Line: dt.Range.Start.Line, Character: dt.Range.End.Character},
				},
				Placeholder: lastSeg,
			}
		}
		return nil
	}

	// Check if we're inside a string or comment
	if cursorInText(tokens, line, column) {
		return nil
	}

	word := lexer.GetWordAtPosition(text, line, column)
	if word == "" {
		return nil
	}

	// A member name belongs to its receiver's type, which is not resolved
	// here: renaming it would edit every like-spelled member in the file,
	// built-in .NET properties included (D10, issue #255).
	if cursorOnMember(text, line, column) || cursorOnStatementName(text, line, column) {
		return nil
	}

	// The letters of `.T.`, `.F.`, `.AND.`, `.OR.` and `.NOT.` reach here
	// as a bare word (`T`, `AND`) that looks like an identifier. The token
	// decides: a keyword, literal or operator is never renamed (issue #378).
	if wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return nil
	}

	// Check if this is a renameable symbol. A keyword token was refused
	// above: a name spelled like one without its colon (`Step`) is a name,
	// which the SSL runner runs as a variable and as a procedure.
	if !sourceName(word) {
		return nil
	}

	// A class field's uses are member accesses, which are never renamed.
	if classFieldAt(tokens, text, line, column, procedures, variables) {
		return nil
	}

	// Find the exact range of the word
	wordRange := getWordRange(text, line, column, word)
	if wordRange == nil {
		return nil
	}

	return &PrepareRenameResult{
		Range:       *wordRange,
		Placeholder: word,
	}
}

// Rename performs a rename operation, returning all text edits needed.
func Rename(text string, line, column int, newName string, uri string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) *RenameResult {
	// Validate the new name
	if !isValidIdentifier(newName) {
		return nil
	}

	word := lexer.GetWordAtPosition(text, line, column)
	if word == "" {
		return nil
	}

	// Rename repeats PrepareRename's guards — a client may skip prepare
	// (issue #258): no edits from inside a comment or a string, member
	// names are never renamed, and neither are the letters of a keyword,
	// literal or operator token (issue #378), nor a class field.
	tokens := lexText(text)
	if cursorInText(tokens, line, column) {
		return nil
	}
	if cursorOnMember(text, line, column) || cursorOnStatementName(text, line, column) {
		return nil
	}
	if wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return nil
	}

	// Check if this is a renameable symbol. A keyword token was refused
	// above: a name spelled like one without its colon (`Step`) is a name,
	// which the SSL runner runs as a variable and as a procedure.
	if !sourceName(word) {
		return nil
	}
	if classFieldAt(tokens, text, line, column, procedures, variables) {
		return nil
	}

	// Find all references using scope-aware search (always include declaration)
	refs := findReferenceOccurrences(text, line, column, procedures, variables)
	if len(refs.matches) == 0 || refs.conflictsWith(newName) || refs.splitsABinding() != "" {
		return nil
	}

	// Convert the occurrences to text edits
	edits := make([]TextEdit, 0, len(refs.matches))
	for _, o := range refs.matches {
		edits = append(edits, TextEdit{
			Range:   o.Range,
			NewText: newName,
		})
	}

	return &RenameResult{
		Changes: map[string][]TextEdit{
			uri: edits,
		},
	}
}

// RenameMakesAMarkerANumber reports whether renaming the symbol at
// line/column, as Rename takes them, to newName writes it in a `?name?` marker as a name
// SqlParamsSsl reads as a number, not a variable: the marker's text,
// spaces trimmed, is then `NaN`, `Infinity` or `-Infinity`, in that case
// (the SSL runner gave [[5]], then [[Infinity]]; `?+Infinity?`, `?-NaN?`
// and `?infinity?` read the variable).
func RenameMakesAMarkerANumber(text string, line, column int, newName string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	if newName != "NaN" && newName != "Infinity" {
		return false
	}
	refs := findReferenceOccurrences(text, line, column, procedures, variables)
	return slices.ContainsFunc(refs.matches, func(o occurrence) bool { return o.marker && sqlConstant(o.sign+newName) })
}

// RenameConflicts reports whether renaming the symbol at a 1-based
// line/column to newName is refused because the name is already taken where
// the symbol is used: the two would become one symbol. Rename answers no
// edits then; the server uses this to say why.
func RenameConflicts(text string, line, column int, newName string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	if !isValidIdentifier(newName) {
		return false
	}
	refs := findReferenceOccurrences(text, line, column, procedures, variables)
	return refs.conflictsWith(newName)
}

// RenameNameMayBeBuilt reports whether the variable at a 1-based
// line/column renamed to newName may be found by a name the file builds
// where it runs (`GetByName("n" + s)`, a `?name?` placeholder built of
// pieces): the lookup that missed it would find it. RenameConflicts
// refuses it too; this gives the reason.
func RenameNameMayBeBuilt(text string, line, column int, newName string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	if !isValidIdentifier(newName) {
		return false
	}
	refs := findReferenceOccurrences(text, line, column, procedures, variables)
	return len(refs.matches) > 0 && refs.lookupMayBuild(strings.ToLower(newName))
}

// lookupMayBuild reports whether the variable renamed is one and lower, a
// name in lower case, may be one a lookup or a `?name?` placeholder of
// the file builds where it runs (textBuiltMayHold).
func (r referenceSet) lookupMayBuild(lower string) bool {
	return symbolFamily(r.matches[0].role) == familyVariable &&
		(BuildsText(r.tokens) && (BuiltTextWords(r.tokens)[lower] || StringsMayName(r.tokens, lower)) || markerMayBuild(r.tokens, lower))
}

// RenameSplitsABinding says why renaming the variable at a 1-based
// line/column is refused, or "". SSL looks a name up where the reading
// line runs: in its procedure once that has the name as a parameter or
// has run a :DECLARE of it, and otherwise in the procedures that called it,
// nearest first, and then the script's own variables
// (diag.undeclared_variable; the SSL runner gives "6/2" for one procedure
// called from one with its own `x` and from the script body). A `?name?`
// placeholder and a name in a code block are read where SQLExecute,
// GetRegion or Eval runs them: inside a procedure, there or in what it
// passes them to, which looks the name up through the same callers; outside
// every procedure, anywhere. A rename that puts such a free read and a
// variable it can find on different sides of the edit makes the read fail
// ("Variable [x] is undefined!") or read another value, so it is refused.
func RenameSplitsABinding(text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) string {
	return findReferenceOccurrences(text, line, column, procedures, variables).splitsABinding()
}

// RenamePassesOn reports whether renaming the variable at a 1-based
// line/column edits a `?name?` string or code block that may be passed on
// and read where it runs, perhaps in another script, which looks the name
// up there (feature.rename). A code block's own parameter is read nowhere
// else: the SSL runner gives "8x!" before and after `{|a|` becomes
// `{|sTag|` in a block passed to a procedure with a parameter sTag.
func RenamePassesOn(text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	r := findReferenceOccurrences(text, line, column, procedures, variables)
	return len(r.matches) > 0 && symbolFamily(r.matches[0].role) == familyVariable &&
		slices.ContainsFunc(r.matches, func(o occurrence) bool { return o.deferred && !o.kept && o.binding == 0 })
}

// RenameUnboundReads returns the reads that renaming the variable at a
// 1-based line/column edits and this file does not bind: the procedures
// that read it neither taking nor declaring it, and top when it is read
// outside every procedure (a `?name?` placeholder or code block there
// among them) where the file declares it nowhere. Such a read takes the name from
// whatever runs it, which another script may be (feature.rename).
func RenameUnboundReads(text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) (procs []string, top bool) {
	r := findReferenceOccurrences(text, line, column, procedures, variables)
	b := r.sides()
	if b == nil {
		return nil, false
	}
	top = (b.freeAnywhere[1] || b.scriptUse[1]) && !b.scriptDeclares || b.topFree[1]
	if len(b.freeIn[1]) == 0 {
		return nil, top
	}
	// What runs a procedure that calls one of them, directly or not, runs
	// that read too (the SSL runner: 41 before, "Variable [zz] is
	// undefined!" after); so does what runs the script, whose code calls
	// one of them.
	callers := r.callGraph().reaching(b.freeIn[1], func(int) bool { return false })
	for _, p := range procedures {
		if b.freeIn[1][p.StartLine] != nil || callers[p.StartLine] {
			procs = append(procs, p.Name)
		}
	}
	// A call the script's code makes after it declares the name reads
	// the script's own variable (the SSL runner: 4 before and after
	// renaming `nIn` in `:PARAMETERS nIn;` and a procedure the script
	// calls, though another script runs it).
	// A Branch may jump over the :DECLARE (the SSL runner: 8 before,
	// "Variable [gY] is undefined!" after): then every call counts.
	before := b.scriptFrom
	if slices.ContainsFunc(r.tokens, func(t lexer.Token) bool {
		return t.Type == lexer.TokenIdentifier && strings.EqualFold(t.Text, "Branch")
	}) {
		before = 1 << 30
	}
	return procs, top || scriptCalls(r.tokens, procedures, procs, before)
}

// scriptCalls reports whether code outside every procedure, up to the
// line before, names one of procs, as a call or in a string
// (`DoProc("Q2")`), or runs a target it builds, which may be any of them.
// A code block's calls count wherever it is written: it runs where it is
// evaluated (the SSL runner: `Eval({|z| DoProc("P")}, 1)` before the
// :DECLARE reads the caller's variable).
func scriptCalls(tokens []lexer.Token, procedures []parser.ProcedureInfo, procs []string, before int) bool {
	next := 0 // the first procedure that does not end before this token
	for i, t := range tokens {
		for next < len(procedures) && procedures[next].EndLine < t.Line {
			next++
		}
		if next < len(procedures) && procedures[next].StartLine <= t.Line {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if block := readCodeBlock(t); block != nil && scriptCalls(block.body(), nil, procs, 1<<30) {
				return true
			}
			continue
		}
		if t.Line > before {
			continue
		}
		switch t.Type {
		case lexer.TokenIdentifier:
			lower := strings.ToLower(t.Text)
			if slices.ContainsFunc(procs, func(p string) bool { return strings.EqualFold(p, lower) }) {
				return true
			}
			if lower == "doproc" || lower == "execfunction" || lower == "execudf" {
				if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
					if arg := nextSignificantToken(tokens, open+1); arg < 0 || tokens[arg].Type != lexer.TokenString {
						return true
					}
				}
			}
		case lexer.TokenString:
			for _, word := range strings.FieldsFunc(strings.ToLower(t.Text), func(r rune) bool { return !isIdentifierRune(r) }) {
				if slices.ContainsFunc(procs, func(p string) bool { return strings.EqualFold(p, word) }) {
					return true
				}
			}
		}
	}
	return false
}

// bindingSides sorts the uses of a variable by the side of a rename they
// are on, 1 what it edits and 0 what it leaves, and by what binds them.
type bindingSides struct {
	bindsFrom map[int]int // procedure start -> line from which it has the name
	// hidesFrom is bindsFrom without a :DECLARE inside a block: one in a
	// branch that does not run binds nothing.
	hidesFrom      map[int]int
	branches       map[int][][2]int // each procedure's nested :DECLAREs: the lines from it to its branch's end
	freeIn         [2]map[int]*parser.ProcedureInfo
	freeAnywhere   [2]bool
	binders        [2][]*parser.ProcedureInfo
	deferredIn     [2][]*parser.ProcedureInfo // procedures whose placeholder or code block may run elsewhere
	storedIn       map[int]bool               // of those, the ones that keep one in a variable, a field or an array
	scriptUse      [2]bool
	scriptDeclares bool
	// scriptFrom: the line of the script's first :PARAMETERS, :DECLARE or
	// :PUBLIC of the name outside every procedure and block. A procedure
	// the script's code calls after it reads the script's own variable.
	scriptFrom int
	// topFree: a read outside every procedure before the script's
	// :DECLARE or :PUBLIC of the name there has run (one in a block binds
	// only its own branch): it takes the name from what runs the script.
	topFree [2]bool
}

func (r referenceSet) sides() *bindingSides {
	if len(r.matches) == 0 || symbolFamily(r.matches[0].role) != familyVariable {
		return nil
	}
	name := r.matches[0].lower
	edited := make(map[Position]bool, len(r.matches))
	for _, o := range r.matches {
		edited[o.Range.Start] = true
	}
	b := &bindingSides{bindsFrom: map[int]int{}, hidesFrom: map[int]int{}, branches: map[int][][2]int{}, storedIn: map[int]bool{}, freeIn: [2]map[int]*parser.ProcedureInfo{{}, {}}, scriptFrom: 1 << 30}
	nested := nestedDeclareLines(r.tokens)
	// The line from which each procedure has the name: its :PARAMETERS
	// or its first :DECLARE of it.
	public := map[int]bool{} // lines of a :PUBLIC of the name, a global
	topFrom := 1 << 30       // the line of the script's first :DECLARE or :PUBLIC of it outside every procedure and block
	var topBranches [][2]int // its :DECLAREs in a block, to their branch's end
	for _, v := range r.variables {
		if !strings.EqualFold(v.Name, name) {
			continue
		}
		p := parser.FindProcedureAtLine(r.procedures, v.Line)
		if v.Scope == parser.ScopePublic {
			public[v.Line] = true
		}
		if p == nil || v.Scope == parser.ScopePublic {
			b.scriptDeclares = true
			// A :PUBLIC in a procedure binds no read of the script's
			// own code before that procedure runs (the SSL runner: 6
			// before, "Variable [zQ] is undefined!" after renaming one).
			if p != nil {
				continue
			}
			if end, ok := nested[v.Line]; ok {
				topBranches = append(topBranches, [2]int{v.Line, end})
			} else {
				topFrom = min(topFrom, v.Line)
				b.scriptFrom = min(b.scriptFrom, v.Line)
			}
			continue
		}
		if at, ok := b.bindsFrom[p.StartLine]; !ok || v.Line < at {
			b.bindsFrom[p.StartLine] = v.Line
		}
		if end, ok := nested[v.Line]; ok {
			b.branches[p.StartLine] = append(b.branches[p.StartLine], [2]int{v.Line, end})
		} else if at, ok := b.hidesFrom[p.StartLine]; !ok || v.Line < at {
			b.hidesFrom[p.StartLine] = v.Line
		}
	}
	seen := map[int]bool{}
	for _, o := range r.all {
		if o.lower != name || o.binding != 0 || symbolFamily(o.role) != familyVariable {
			continue
		}
		at, s := o.Range.Start.Line+1, 0
		if edited[o.Range.Start] {
			s = 1
		}
		p := parser.FindProcedureAtLine(r.procedures, at)
		binds := false
		if p != nil {
			_, binds = b.bindsFrom[p.StartLine]
		}
		// A read before the procedure's :DECLARE is free: it stands before
		// hidesFrom, as one a :DECLARE in a block may not cover.
		switch {
		case binds:
			if !seen[p.StartLine] {
				seen[p.StartLine] = true
				b.binders[s] = append(b.binders[s], p)
			}
			// A :DECLARE in a block may not have run: the read may be
			// free too, unless one in its own branch has.
			if top, ok := b.hidesFrom[p.StartLine]; (!ok || at < top) && !slices.ContainsFunc(b.branches[p.StartLine], func(r [2]int) bool { return r[0] <= at && at <= r[1] }) {
				b.freeIn[s][p.StartLine] = p
			}
			if o.deferred && !o.kept && !slices.Contains(b.deferredIn[s], p) {
				b.deferredIn[s] = append(b.deferredIn[s], p)
			}
		case o.deferred && p == nil:
			// Outside every procedure: read wherever it is run.
			b.freeAnywhere[s] = true
		case p == nil || public[at]:
			b.scriptUse[s] = true
			if p == nil && at < topFrom && !slices.ContainsFunc(topBranches, func(r [2]int) bool { return r[0] <= at && at <= r[1] }) {
				b.topFree[s] = true
			}
		default:
			b.freeIn[s][p.StartLine] = p
			// Passed down, it is read where it runs: maybe under a
			// procedure that has the name.
			if o.deferred && !o.kept && !slices.Contains(b.deferredIn[s], p) {
				b.deferredIn[s] = append(b.deferredIn[s], p)
			}
			if o.deferred && o.stored {
				b.storedIn[p.StartLine] = true
			}
		}
	}
	return b
}

// nestedDeclareLines returns the lines of the :DECLARE and :PUBLIC
// statements inside an :IF, loop, :BEGINCASE or :TRY block, each with the last line of the
// branch it stands in: the reads up to there come after it has run.
func nestedDeclareLines(tokens []lexer.Token) map[int]int {
	lines := map[int]int{}
	depth := 0
	open := map[int][]int{} // the nested declares of each depth, branch not yet closed
	closeBranch := func(at int) {
		for _, d := range open[depth] {
			lines[d] = max(d, at-1)
		}
		open[depth] = nil
	}
	for _, t := range tokens {
		if t.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(t.Text) {
		case ":PROCEDURE", ":ENDPROC":
			for ; depth > 0; depth-- {
				closeBranch(t.Line)
			}
		case ":IF", ":WHILE", ":FOR", ":BEGINCASE", ":TRY":
			depth++
		case ":ELSE", ":CASE", ":OTHERWISE", ":CATCH", ":FINALLY":
			closeBranch(t.Line)
		case ":ENDIF", ":ENDWHILE", ":NEXT", ":ENDCASE", ":ENDTRY":
			if depth > 0 {
				closeBranch(t.Line)
				depth--
			}
		case ":DECLARE", ":PUBLIC":
			if depth > 0 {
				lines[t.Line] = t.Line
				open[depth] = append(open[depth], t.Line)
			}
		}
	}
	for ; depth > 0; depth-- {
		closeBranch(1 << 30)
	}
	return lines
}

// inlineBodyReadAsText reports whether the rename edits a word of a
// :BEGININLINECODE body that a GetInlineCode call here may return as text
// (FetchesInlineAsText).
func (r referenceSet) inlineBodyReadAsText() bool {
	blocks, spellings := InlineBlocksNaming(r.tokens, r.matches[0].lower)
	return blocks != nil && FetchesInlineAsText(r.tokens, blocks, spellings)
}

// listsIntoABodyWord reports whether a :BEGININLINECODE body of the file
// has newName as a word GetInlineCode fills in (inlineWords), where a list
// of the file names the name being renamed: the rename writes newName
// into the list, and GetInlineCode then fills the body's word in (the SSL
// runner: "x 1 nA" before renaming `nX` to `nA`, "x 1 1" after).
func (r referenceSet) listsIntoABodyWord(newName string) bool {
	for _, f := range inlineFetches(r.tokens) {
		if !slices.ContainsFunc(f.list, func(s string) bool { return strings.EqualFold(s, r.matches[0].lower) }) {
			continue
		}
		for _, body := range inlineBodies(r.tokens, f.block) {
			if len(inlineWords(body, newName)) > 0 {
				return true
			}
		}
	}
	return false
}

// inlineListGap reports whether the rename edits a name of a GetInlineCode
// list without every word of the body it fills in, or such a word without
// the list's name, or a word of a body the runner does not fill in. The
// runner replaces the list's name, case kept, wherever it stands as a
// word, in strings and comments too (the SSL runner: "x 7 y" before,
// "x nA y" after renaming a fetcher's variable alone). A list whose body
// is not in the file is not followed: the rename is refused.
func (r referenceSet) inlineListGap() bool {
	edited := map[Position]bool{}
	for _, o := range r.matches {
		edited[o.Range.Start] = true
	}
	own := ownInlineFetches(r.tokens)
	for _, f := range inlineFetches(r.tokens) {
		for k, e := range f.entries {
			name := f.list[k]
			if !strings.EqualFold(name, r.matches[0].lower) {
				continue
			}
			listed := edited[Position{Line: e.Line - 1, Character: e.Column}]
			bodies := inlineBodies(r.tokens, f.block)
			// A fetch that is not surely of this file's body may get the
			// body another script registers, which this rename does not
			// read (the SSL runner: a script run between the two
			// registered its own, and "x 7 y" became "x nA y").
			if listed && (len(bodies) == 0 || !own[f.at]) {
				return true
			}
			for _, body := range bodies {
				for _, h := range inlineWords(body, name) {
					if edited[h] != listed {
						return true
					}
				}
			}
		}
		// A word edited in a body the list fills in must be one it fills.
		for _, body := range inlineBodies(r.tokens, f.block) {
			var hits []Position
			named := false
			for _, name := range f.list {
				if strings.EqualFold(name, r.matches[0].lower) {
					named = true
					hits = append(hits, inlineWords(body, name)...)
				}
			}
			if !named {
				continue
			}
			for _, o := range r.matches {
				if inBody(body, o.Range.Start) && !slices.Contains(hits, o.Range.Start) {
					return true
				}
			}
		}
	}
	return false
}

// inlineBodies returns the tokens of the bodies of the :BEGININLINECODE
// blocks named block (lower case) in tokens, none for "".
func inlineBodies(tokens []lexer.Token, block string) [][]lexer.Token {
	if block == "" {
		return nil
	}
	var out [][]lexer.Token
	for i, t := range tokens {
		if t.Type != lexer.TokenKeyword || !strings.EqualFold(t.Text, ":BEGININLINECODE") {
			continue
		}
		n := nextSignificantToken(tokens, i+1)
		if n < 0 {
			continue
		}
		name := tokens[n].Text
		if s, ok := stringContent(tokens[n]); ok && tokens[n].Type == lexer.TokenString {
			name = s
		}
		semi := nextSignificantToken(tokens, n+1)
		if !strings.EqualFold(name, block) || semi < 0 || tokens[semi].Text != ";" {
			continue
		}
		end := semi + 1
		for end < len(tokens) && !(tokens[end].Type == lexer.TokenKeyword && strings.EqualFold(tokens[end].Text, ":ENDINLINECODE")) && tokens[end].Type != lexer.TokenEOF {
			end++
		}
		out = append(out, tokens[semi+1:end])
	}
	return out
}

// inlineWords lists where name stands in body as GetInlineCode fills it
// in: spelled as it is, with no letter, digit or `_` either side.
func inlineWords(body []lexer.Token, name string) []Position {
	var runes []rune
	var at []Position
	for _, t := range body {
		pos := Position{Line: t.Line - 1, Character: t.Column - 1}
		for _, c := range t.Text {
			runes = append(runes, c)
			at = append(at, pos)
			pos = advancePosition(pos, string(c))
		}
	}
	word := func(k int) bool {
		return k >= 0 && k < len(runes) && (unicode.IsLetter(runes[k]) || unicode.IsDigit(runes[k]) || runes[k] == '_')
	}
	want := []rune(name)
	var out []Position
	for k := 0; k+len(want) <= len(runes); k++ {
		if string(runes[k:k+len(want)]) == name && !word(k-1) && !word(k+len(want)) {
			out = append(out, at[k])
		}
	}
	return out
}

// inBody reports whether p stands in body.
func inBody(body []lexer.Token, p Position) bool {
	if len(body) == 0 {
		return false
	}
	first, last := body[0], body[len(body)-1]
	from := Position{Line: first.Line - 1, Character: first.Column - 1}
	to := advancePosition(Position{Line: last.Line - 1, Character: last.Column - 1}, last.Text)
	return (p.Line > from.Line || p.Line == from.Line && p.Character >= from.Character) &&
		(p.Line < to.Line || p.Line == to.Line && p.Character < to.Character)
}

// InlineBlocksNaming lists, in lower case, the :BEGININLINECODE blocks of
// tokens whose body has lower as a word, and the spellings it has there.
func InlineBlocksNaming(tokens []lexer.Token, lower string) (map[string]bool, []string) {
	inline := InlineCodeLines(tokens)
	var blocks map[string]bool
	var spellings []string
	for _, t := range tokens {
		if t.Type == lexer.TokenIdentifier && inline(t.Line) && strings.EqualFold(t.Text, lower) {
			if blocks == nil {
				blocks = map[string]bool{}
			}
			blocks[inlineBlockAt(tokens, t.Line)] = true
			if !slices.Contains(spellings, t.Text) {
				spellings = append(spellings, t.Text)
			}
		}
	}
	return blocks, spellings
}

// inlineFetch is a GetInlineCode call: the block it names, in lower case,
// "" when the name is not one string, and the names its list writes, nil
// when there is none or it is not written in the call.
type inlineFetch struct {
	at      int // the token index of GetInlineCode
	block   string
	list    []string
	entries []lexer.Token // the list's strings
}

// inlineFetches lists the GetInlineCode calls of tokens.
func inlineFetches(tokens []lexer.Token) []inlineFetch {
	var out []inlineFetch
	for i, t := range tokens {
		if t.Type != lexer.TokenIdentifier || !strings.EqualFold(t.Text, "GetInlineCode") {
			continue
		}
		open := nextSignificantToken(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		f := inlineFetch{at: i}
		parts := callArguments(tokens, open)
		if len(parts) > 0 {
			if name, ok := oneString(parts[0]); ok {
				f.block = strings.ToLower(name)
			}
		}
		if len(parts) > 1 {
			for _, n := range parts[1] {
				if s, ok := stringContent(n); ok && n.Type == lexer.TokenString {
					f.list = append(f.list, s)
					f.entries = append(f.entries, n)
				}
			}
		}
		out = append(out, f)
	}
	return out
}

// InlineFetchesOf lists the blocks the GetInlineCode calls of tokens may
// fetch from another script, in lower case, "" for a name not written as
// one string: a fetch of the file's own body (ownInlineFetches) is left
// out.
func InlineFetchesOf(tokens []lexer.Token) []string {
	var out []string
	own := ownInlineFetches(tokens)
	for _, f := range inlineFetches(tokens) {
		if !own[f.at] && !slices.Contains(out, f.block) {
			out = append(out, f.block)
		}
	}
	return out
}

// FetchesInline reports whether a GetInlineCode call of tokens may fetch
// one of blocks, in any way: from another script of the run, which keeps
// inline code for the whole request, the body is text or code there, read
// with that script's own variables.
// A fetch that reads the file's own body, registered before it
// (ownInlineFetches), is not another script's.
func FetchesInline(tokens []lexer.Token, blocks map[string]bool) bool {
	own := ownInlineFetches(tokens)
	return slices.ContainsFunc(inlineFetches(tokens), func(f inlineFetch) bool { return (f.block == "" || blocks[f.block]) && !own[f.at] })
}

// ownInlineFetches marks, by the token index of its GetInlineCode, each
// fetch outside every procedure, and not in a block of control flow, that
// names a block the file registers before it the same way, with no call
// or :INCLUDE between them: it fetches the
// file's own body, which the compiler registers as the statement runs
// (the SSL runner: each of two scripts that register a body `B` and fetch
// it gets its own).
func ownInlineFetches(tokens []lexer.Token) map[int]bool {
	var own map[int]bool
	registered := map[string]bool{}
	depth, inProc := 0, false
	// A call that may run code runs after its arguments: a fetch in them
	// is judged before it (`SQLExecute(GetInlineCode("B", {"nA"}))`).
	var pending []int
	branches := slices.ContainsFunc(tokens, func(t lexer.Token) bool {
		return t.Type == lexer.TokenIdentifier && strings.EqualFold(t.Text, "Branch")
	})
	for i, t := range tokens {
		if len(pending) > 0 && slices.ContainsFunc(pending, func(end int) bool { return end < i }) {
			clear(registered)
			pending = slices.DeleteFunc(pending, func(end int) bool { return end < i })
		}
		switch {
		case t.Type == lexer.TokenKeyword:
			switch strings.ToUpper(t.Text) {
			case ":PROCEDURE":
				inProc = true
			case ":ENDPROC":
				inProc = false
			case ":IF", ":WHILE", ":FOR", ":BEGINCASE", ":TRY":
				depth++
			case ":ENDIF", ":ENDWHILE", ":NEXT", ":ENDCASE", ":ENDTRY":
				depth = max(depth-1, 0)
			case ":INCLUDE":
				clear(registered)
			case ":LABEL":
				// A Branch() of the file may arrive at a label from code
				// that ran another script, or that did not register the
				// body (the SSL runner: "x 7 y x nA y" after the rename);
				// one of another script cannot ("Bad label content").
				if branches {
					clear(registered)
				}
			case ":BEGININLINECODE":
				if n := nextSignificantToken(tokens, i+1); n >= 0 && depth == 0 && !inProc {
					name := tokens[n].Text
					if s, ok := stringContent(tokens[n]); ok && tokens[n].Type == lexer.TokenString {
						name = s
					}
					registered[strings.ToLower(name)] = true
				}
			}
		case t.Type == lexer.TokenIdentifier && depth == 0 && !inProc && strings.EqualFold(t.Text, "GetInlineCode"):
			if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
				if parts := callArguments(tokens, open); len(parts) > 0 {
					if name, ok := oneString(parts[0]); ok && registered[strings.ToLower(name)] {
						if own == nil {
							own = map[int]bool{}
						}
						own[i] = true
					}
				}
			}
		case t.Type == lexer.TokenIdentifier && !inProc:
			// Any other call that may run code may register the name
			// again, whose body is then the one fetched (the SSL runner: a
			// script ExecFunction runs between the two, "x nA y" fetched).
			// A built-in that runs none (Len, SQLExecute) does not.
			// So may a property read or set, through the object's
			// property handlers (OverridePropertyHandlers).
			open := nextSignificantToken(tokens, i+1)
			switch {
			case open >= 0 && tokens[open].Text == "(" && mayRunCode(tokens, i):
				if closing := matchingClose(tokens, open); closing > 0 {
					pending = append(pending, closing)
				} else {
					clear(registered)
				}
			case memberAt(tokens, i) && (open < 0 || tokens[open].Text != "("):
				clear(registered)
			}
		}
	}
	return own
}

// mayRunCode reports whether the call named at tokens[i] may run code of a
// script: a method, a procedure, or a built-in that runs code, a block or
// text (DoProc, ExecFunction, ExecUdf, Eval, RunDS, CreateUdObject,
// Branch, ...); not one of the other built-ins.
func mayRunCode(tokens []lexer.Token, i int) bool {
	if prev := previousSignificantTokenIndex(tokens, i-1); prev >= 0 && tokens[prev].Text == ":" {
		return true
	}
	name := strings.ToLower(tokens[i].Text)
	// codeBuiltins' block takers; of its SQL built-ins, SQLExecute runs a
	// `?...?` span that is a call through ExecUdf (the SSL runner: a
	// script ExecFunction runs there reads a variable of the caller).
	if at, ok := codeBuiltins[name]; ok && (at > 0 || name == "eval") {
		return true
	}
	if name == "sqlexecute" {
		return !literalSQLWithoutCalls(tokens, i)
	}
	if _, text := textBuiltins[name]; text && name != "getinlinecode" {
		return true
	}
	switch name {
	case "doproc", "execfunction", "execinternal", "createudobject", "runds", "branch":
		return true
	}
	return !sslFunctionNames()[name]
}

// literalSQLWithoutCalls reports whether the SQL text of the SQLExecute
// call named at tokens[i] is literals alone, none of whose spans holds a
// call: text that runs no code.
func literalSQLWithoutCalls(tokens []lexer.Token, i int) bool {
	open := nextSignificantToken(tokens, i+1)
	if open < 0 || tokens[open].Text != "(" {
		return false
	}
	closing := matchingClose(tokens, open)
	if closing < 0 {
		return false
	}
	end := argumentEnds(tokens, open, closing)[0]
	var text strings.Builder
	for j := open + 1; j < end; j++ {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment || t.Text == "+":
		case t.Type == lexer.TokenString:
			text.WriteString(literalContent(t))
		default:
			return false
		}
	}
	for _, m := range sqlMarkers(text.String(), true) {
		if strings.Contains(text.String()[m.start:m.end], "(") {
			return false
		}
	}
	return true
}

// sslFunctionNames is the set of SSL's built-in functions, in lower case.
var sslFunctionNames = sync.OnceValue(func() map[string]bool {
	names := make(map[string]bool, len(constants.SSLFunctionNames))
	for _, name := range constants.SSLFunctionNames {
		names[strings.ToLower(name)] = true
	}
	return names
})

// FetchesInlineAsText reports whether a GetInlineCode call of tokens may
// return one of blocks as text with a word of the given spellings left as
// written: one that names the block, or any block, without every spelling
// in a list of names written in the call. (A file that runs a body with
// ExecUdf runs text it builds, which splitsABinding refuses first.) GetInlineCode fills in a word spelled as
// the list writes it, case and all (the SSL runner: `{"NA"}` leaves `nA`
// as written); a word it does not fill in stays as written (the SSL
// runner: "x nA y" before, "x nB y" after renaming `nA` in a body fetched
// plain).
func FetchesInlineAsText(tokens []lexer.Token, blocks map[string]bool, spellings []string) bool {
	for _, f := range inlineFetches(tokens) {
		if f.block != "" && !blocks[f.block] {
			continue
		}
		if !slices.ContainsFunc(spellings, func(s string) bool { return !slices.Contains(f.list, s) }) {
			continue
		}
		return true
	}
	return false
}

// inlineBlockAt names, in lower case, the :BEGININLINECODE block whose
// body holds line.
func inlineBlockAt(tokens []lexer.Token, line int) string {
	name := ""
	for i, t := range tokens {
		if t.Line >= line {
			break
		}
		if t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":BEGININLINECODE") {
			if n := nextSignificantToken(tokens, i+1); n >= 0 {
				name = tokens[n].Text
				if s, ok := stringContent(tokens[n]); ok && tokens[n].Type == lexer.TokenString {
					name = s
				}
			}
		}
	}
	return strings.ToLower(name)
}

// oneString is the text of tokens when they are one string.
func oneString(tokens []lexer.Token) (string, bool) {
	if len(tokens) != 1 || tokens[0].Type != lexer.TokenString {
		return "", false
	}
	return stringContent(tokens[0])
}

func (r referenceSet) splitsABinding() string {
	if len(r.matches) == 0 {
		return ""
	}
	// A word of an inline-code body that is no code is unclassified, and
	// is what GetInlineCode fills in all the same.
	if r.matches[0].role == parser.RoleUnclassified || symbolFamily(r.matches[0].role) == familyVariable {
		if r.inlineBodyReadAsText() {
			return "this name stands in a :BEGININLINECODE body that GetInlineCode may return as text, without the name in its list, where it would stay as written; rename does not edit that"
		}
		if r.inlineListGap() {
			return "this name stands in a GetInlineCode list whose body may be one another script registers, which rename does not read, or one here that holds the name where the rename does not edit, or the other way round; rename does not edit that"
		}
	}
	b := r.sides()
	if b == nil {
		return ""
	}
	if r.textBuiltMayHold() && !builtinBuildsText(r.tokens) {
		return "this name may be one a ?name? placeholder of SQL builds from text that is not a literal (`\"?\" + s + \"?\"`, a built-in's text), which SQLExecute reads where it runs; rename does not edit that"
	}
	if r.textBuiltMayHold() {
		return "this name stands in a string or a body of this file, and a call here (ExecUdf, GetByName and the like) runs or looks up text built where it runs, which may hold it; rename does not edit that"
	}
	if slices.ContainsFunc(r.matches, func(o occurrence) bool { return o.split }) {
		return "this name stands in a ?name? placeholder split across strings joined into SQL, which no edit of one string renames; rename does not edit that"
	}
	if slices.ContainsFunc(r.matches, func(o occurrence) bool { return o.quoted }) {
		return "this name stands in a ?...? span of SQL text that may run as part of a quoted value, where SQLExecute does not read it: text joined to it may hold a quote this file does not show (a variable, a call, a built-in given a quote), or its use is not seen here (kept in a variable or returned, with spaces in the span); rename does not edit that"
	}
	edited := 0
	if r.scope == nil {
		edited = 1
	}
	if b.scriptUse[1] {
		edited = 1
	} else if b.scriptUse[0] {
		edited = 0
	}
	scriptUse := b.scriptUse[0] || b.scriptUse[1]
	// Free reads edited with nothing they could find: the variable they
	// read is another procedure's, the script's or a caller's, and stays.
	if len(b.binders[1]) == 0 && !b.scriptUse[1] {
		if reader := firstProcedure(b.freeIn[1]); reader != nil {
			if !scriptUse && len(b.binders[0]) == 0 {
				// Never declared in the file: ExecFunction runs a
				// procedure in its caller's scope, or it is a global.
				return fmt.Sprintf("procedure '%s' uses this name and nothing in this file declares it, so it comes from a script that calls this one, or is a global; rename does not edit those", reader.Name)
			}
			return fmt.Sprintf("procedure '%s' uses this name without declaring it, so it takes it from the procedure that called it or from the script; rename does not edit that", reader.Name)
		}
	}
	var graph *callGraph
	never := func(int) bool { return false }
	for s := range 2 {
		other := 1 - s
		// A placeholder or code block a binder writes may be passed to a
		// procedure it calls, or returned to one that calls it and passed
		// on from there, and read where it runs: under a procedure with
		// its own variable of the name, when the two are joined by a call.
		if len(b.deferredIn[s]) > 0 && len(b.binders[other]) > 0 {
			if graph == nil {
				graph = r.callGraph()
			}
			for _, p := range b.deferredIn[s] {
				above := graph.reaching(map[int]*parser.ProcedureInfo{p.StartLine: p}, never)
				for _, o := range b.binders[other] {
					aboveO := graph.reaching(map[int]*parser.ProcedureInfo{o.StartLine: o}, never)
					// Kept in a variable, it may be run from anywhere.
					joined := b.storedIn[p.StartLine] || aboveO[p.StartLine] || above[o.StartLine]
					for c := range above {
						joined = joined || aboveO[c]
					}
					if joined {
						return fmt.Sprintf("a `?name?` placeholder or a code block in '%s' may run under '%s', which has its own variable of this name; rename does not edit that", p.Name, o.Name)
					}
				}
			}
		}
		// Returned to the script's code, or kept and run there, it reads
		// the script's variable of the name (the SSL runner: 30 before,
		// "Variable [nC] is undefined!" after).
		if len(b.deferredIn[s]) > 0 && b.scriptUse[other] {
			return fmt.Sprintf("a `?name?` placeholder or a code block in '%s' may be returned to the script's code, or kept, and run there, where it reads the script's variable of this name; rename does not edit that", b.deferredIn[s][0].Name)
		}
		if len(b.freeIn[other]) == 0 && !b.freeAnywhere[other] {
			continue
		}
		if edited == s && scriptUse {
			if reader := firstProcedure(b.freeIn[other]); reader != nil {
				return fmt.Sprintf("procedure '%s' uses this name before it declares it, so it takes it from the procedure that called it or from the script; rename does not edit that", reader.Name)
			}
			return "a `?name?` placeholder or a code block reads this name where it runs, which may take the script's variable; rename does not edit that"
		}
		if len(b.binders[s]) == 0 {
			continue
		}
		if b.freeAnywhere[other] {
			return fmt.Sprintf("a `?name?` placeholder or a code block reads this name where it runs, which may be in '%s' or below it, where it reads that procedure's own; rename does not edit that", b.binders[s][0].Name)
		}
		if graph == nil {
			graph = r.callGraph()
		}
		hides := func(start int) bool {
			from, binds := b.hidesFrom[start]
			first, calls := graph.firstCall[start]
			return binds && (!calls || from < first)
		}
		reaching := graph.reaching(b.freeIn[other], hides)
		for _, binder := range b.binders[s] {
			if reaching[binder.StartLine] {
				return fmt.Sprintf("'%s' has its own variable of this name and calls, itself or through others, a procedure that reads the name without declaring it, which then reads that one; rename does not edit that", binder.Name)
			}
		}
	}
	return ""
}

// callGraph is who may call whom among the procedures of a file, by their
// start lines. A call is a procedure's name written in a caller's body, or
// in a string there (`DoProc("Inner")`, `ExecFunction("Lab.Dyn.Inner")`,
// `ExecUdf("Inner()")`). A DoProc, ExecFunction or ExecUdf whose target is
// more than one string may call any of them. A call written in a code
// block may be made by any procedure, since the block runs where Eval is.
type callGraph struct {
	procedures []parser.ProcedureInfo
	callers    map[int][]int
	callsAny   []int        // procedures that may call any of them
	calledBy   map[int]bool // called from a code block: by any of them
	firstCall  map[int]int  // the line of each procedure's first call
}

func (r referenceSet) callGraph() *callGraph {
	g := &callGraph{procedures: r.procedures, callers: map[int][]int{}, calledBy: map[int]bool{}, firstCall: map[int]int{}}
	byName := make(map[string]int, len(r.procedures))
	for _, p := range r.procedures {
		byName[strings.ToLower(p.Name)] = p.StartLine
	}
	callsAny := map[int]bool{}
	var scan func(tokens []lexer.Token, caller int, line int)
	call := func(caller, callee, line int) {
		// A procedure's own name (its :PROCEDURE line, or recursion)
		// reaches nothing new.
		if caller == callee {
			return
		}
		if caller < 0 {
			g.calledBy[callee] = true
			return
		}
		g.callers[callee] = append(g.callers[callee], caller)
		if first, ok := g.firstCall[caller]; !ok || line < first {
			g.firstCall[caller] = line
		}
	}
	callAny := func(caller, line int) {
		for _, p := range r.procedures {
			call(caller, p.StartLine, line)
		}
		if caller >= 0 {
			callsAny[caller] = true
		}
	}
	scan = func(tokens []lexer.Token, caller int, line int) {
		for i, t := range tokens {
			at := line
			if caller >= 0 && line == 0 {
				at = t.Line
			}
			switch t.Type {
			case lexer.TokenIdentifier:
				lower := strings.ToLower(t.Text)
				if callee, ok := byName[lower]; ok {
					call(caller, callee, at)
				}
				if lower == "doproc" || lower == "execfunction" || lower == "execudf" {
					open := nextSignificantToken(tokens, i+1)
					if open < 0 || tokens[open].Text != "(" {
						continue
					}
					arg := nextSignificantToken(tokens, open+1)
					after := -1
					if arg >= 0 {
						after = nextSignificantToken(tokens, arg+1)
					}
					if arg < 0 || tokens[arg].Type != lexer.TokenString || after < 0 || (tokens[after].Text != ")" && tokens[after].Text != ",") {
						callAny(caller, at)
					}
				}
			case lexer.TokenString:
				if len(t.Text) < 2 {
					continue
				}
				inner := strings.ToLower(t.Text[1 : len(t.Text)-1])
				// Each word: "Inner", "Lab.Dyn.Inner", "W.Inner", "Inner()".
				for _, word := range strings.FieldsFunc(inner, func(r rune) bool { return !isIdentifierRune(r) }) {
					if callee, ok := byName[word]; ok {
						call(caller, callee, at)
					}
				}
			case lexer.TokenCodeBlock:
				scan(lexer.NewLexer(t.Text[1:max(1, len(t.Text)-1)]).Tokenize(), -1, at)
			}
		}
	}
	var proc *parser.ProcedureInfo
	start := 0
	flush := func(end int) {
		if proc != nil && start < end {
			scan(r.tokens[start:end], proc.StartLine, 0)
		}
	}
	for i, t := range r.tokens {
		if proc != nil && t.Line >= proc.StartLine && t.Line <= proc.EndLine {
			continue
		}
		flush(i)
		proc, start = parser.FindProcedureAtLine(r.procedures, t.Line), i
		if proc == nil {
			if t.Type == lexer.TokenCodeBlock {
				scan(r.tokens[i:i+1], -1, t.Line)
			}
		}
	}
	flush(len(r.tokens))
	for p := range callsAny {
		g.callsAny = append(g.callsAny, p)
	}
	return g
}

// ProceduresReachedFrom returns the procedures of the file the one starting
// at the 1-based line start may run, itself among them: what it calls, at
// any depth, as rename's call graph reads the file. Its own variables are
// seen there, and in what those run in other scripts.
func ProceduresReachedFrom(tokens []lexer.Token, procedures []parser.ProcedureInfo, start int) []parser.ProcedureInfo {
	g := referenceSet{tokens: tokens, procedures: procedures}.callGraph()
	calls := map[int][]int{}
	for callee, callers := range g.callers {
		for _, c := range callers {
			calls[c] = append(calls[c], callee)
		}
	}
	reached := map[int]bool{start: true}
	for queue := []int{start}; len(queue) > 0; queue = queue[1:] {
		if slices.Contains(g.callsAny, queue[0]) {
			return procedures
		}
		for _, callee := range calls[queue[0]] {
			if !reached[callee] {
				reached[callee] = true
				queue = append(queue, callee)
			}
		}
	}
	var out []parser.ProcedureInfo
	for _, p := range procedures {
		// One a code block calls may run wherever the block is passed.
		if reached[p.StartLine] || g.calledBy[p.StartLine] {
			out = append(out, p)
		}
	}
	return out
}

// reaching returns the procedures that may call one of targets, directly
// or through procedures that do not hide the name: one that has its own
// variable of it before it calls on hides the caller's from those below.
func (g *callGraph) reaching(targets map[int]*parser.ProcedureInfo, hides func(int) bool) map[int]bool {
	marked := map[int]bool{}
	queued := map[int]bool{}
	var queue []int
	for start := range targets {
		queued[start] = true
		queue = append(queue, start)
	}
	visit := func(caller int) {
		if marked[caller] {
			return
		}
		marked[caller] = true
		if !queued[caller] && !hides(caller) {
			queued[caller] = true
			queue = append(queue, caller)
		}
	}
	for len(queue) > 0 {
		at := queue[0]
		queue = queue[1:]
		for _, c := range g.callers[at] {
			visit(c)
		}
		for _, c := range g.callsAny {
			visit(c)
		}
		if g.calledBy[at] {
			for _, p := range g.procedures {
				visit(p.StartLine)
			}
		}
	}
	return marked
}

// conflictsWith reports whether newName already names another symbol of the
// same kind in the subject's scope, or a parameter of a code block the
// subject is used in. Changing only the case of the name never conflicts.
func (r referenceSet) conflictsWith(newName string) bool {
	if len(r.matches) == 0 {
		return false
	}
	lower := strings.ToLower(newName)
	if r.matches[0].lower == lower {
		return false
	}
	if r.listsIntoABodyWord(newName) {
		return true
	}
	for _, o := range r.matches {
		if _, captured := o.blockParams[lower]; captured && symbolFamily(o.role) == familyVariable {
			return true
		}
	}
	holders := map[int]*parser.ProcedureInfo{} // procedures that have newName of their own
	for _, o := range r.all {
		if o.lower != lower {
			continue
		}
		at := o.Range.Start.Line + 1
		proc := parser.FindProcedureAtLine(r.procedures, at)
		if o.binding != 0 {
			// A code block's parameter: the block's own while it runs,
			// and one written outside every procedure may run under any.
			if r.scope == nil && symbolFamily(o.role) == familyVariable {
				if proc == nil {
					proc = &parser.ProcedureInfo{StartLine: -1}
				}
				holders[proc.StartLine] = proc
			}
			continue
		}
		if r.scope != nil {
			if at < r.scope.StartLine || at > r.scope.EndLine {
				continue
			}
		} else if proc != nil && symbolFamily(o.role) == familyVariable && declaresLocal(r.variables, proc, lower) && !r.usedIn(proc) {
			// A local of a procedure the subject never appears in.
			holders[proc.StartLine] = proc
			continue
		}
		if family := symbolFamily(o.role); family == r.family || r.family == familyNone && family == familyVariable {
			return true
		}
	}
	// A lookup by a name built where it runs (`GetByName("g" + "E")`) may
	// find the variable under its new name, as it may under its old one
	// (textBuiltMayHold).
	if r.lookupMayBuild(lower) {
		return true
	}
	return len(holders) > 0 && r.readFreeUnder(holders) || r.capturesAFreeRead(lower)
}

// capturesAFreeRead reports whether a procedure's own variable, renamed to
// lower, would be found by a free read of lower in a procedure it calls,
// directly or not, or in a code block written outside every procedure:
// the read finds the variable by its name where it runs, and took the
// script's or a caller's before.
func (r referenceSet) capturesAFreeRead(lower string) bool {
	if r.scope == nil || symbolFamily(r.matches[0].role) != familyVariable {
		return false
	}
	free := map[int]*parser.ProcedureInfo{}
	passed := map[int]*parser.ProcedureInfo{} // procedures with a block or `?name?` string of lower
	for _, o := range r.all {
		if o.lower != lower || o.binding != 0 || symbolFamily(o.role) != familyVariable {
			continue
		}
		p := parser.FindProcedureAtLine(r.procedures, o.Range.Start.Line+1)
		switch {
		case p == nil:
			if o.deferred {
				return true
			}
		case p.StartLine == r.scope.StartLine:
		default:
			// A block or `?name?` string passed down to the scope, or
			// returned up to it, reads the name where it runs, which
			// finds the scope's own first, whether or not its writer has
			// the name (the SSL runner: 29 before, 2000 after; returned,
			// 30 before, 2001 after); kept in a variable, it may run
			// anywhere.
			if o.deferred && !o.kept {
				if o.stored {
					return true
				}
				passed[p.StartLine] = p
			}
			if !declaresLocal(r.variables, p, lower) {
				free[p.StartLine] = p
			}
		}
	}
	never := func(int) bool { return false }
	if len(passed) > 0 {
		graph := r.callGraph()
		if graph.reaching(passed, never)[r.scope.StartLine] {
			return true
		}
		above := graph.reaching(map[int]*parser.ProcedureInfo{r.scope.StartLine: r.scope}, never)
		for start := range passed {
			if above[start] {
				return true
			}
		}
	}
	return len(free) > 0 && r.callGraph().reaching(free, never)[r.scope.StartLine]
}

// readFreeUnder reports whether a free read of the subject, which finds
// the variable by its name where it runs, may run under one of holders:
// in a procedure one of them calls, directly or not, or in a code block
// written outside every procedure. Renamed, the read would find the
// holder's own variable of the new name.
func (r referenceSet) readFreeUnder(holders map[int]*parser.ProcedureInfo) bool {
	b := r.sides()
	if b == nil {
		return false
	}
	if b.freeAnywhere[1] {
		return true
	}
	if len(b.freeIn[1]) == 0 {
		return false
	}
	if holders[-1] != nil {
		return true
	}
	reached := r.callGraph().reaching(b.freeIn[1], func(int) bool { return false })
	for start := range holders {
		if reached[start] {
			return true
		}
	}
	return false
}

// usedIn reports whether the subject occurs inside proc.
func (r referenceSet) usedIn(proc *parser.ProcedureInfo) bool {
	for _, o := range r.matches {
		if at := o.Range.Start.Line + 1; at >= proc.StartLine && at <= proc.EndLine {
			return true
		}
	}
	return false
}

// cursorOnStatementName reports whether the identifier at a 1-based
// line/column names a label, a class, a :REGION or :BEGININLINECODE block,
// or is part of an :INCLUDE or :INHERIT path. Other text refers to those by
// name in ways no edit here can follow (`Branch("LABEL Done")`,
// `GetRegion("Sql")`, the script a path names), so they are not renamed.
func cursorOnStatementName(text string, line, column int) bool {
	switch symbolFamily(roleAtTextPosition(text, line, column)) {
	case familyLabel, familyModule, familyBlock:
		return true
	case familyClass:
		return roleAtTextPosition(text, line, column) == parser.RoleClassName
	}
	return false
}

// isUserDefinedIdentifier checks if the word appears to be a user-defined identifier
// (not a keyword, built-in function, etc.)
func isUserDefinedIdentifier(word string) bool {
	return word != "" && extractIdentifier(word) == word
}

// IsValidNewName reports whether name is acceptable as a rename target —
// the same validation Rename applies, exported for the server's cross-file
// orchestration (issue #125).
func IsValidNewName(name string) bool {
	return isValidIdentifier(name)
}

// isValidIdentifier reports whether name is a user identifier: the shape
// of one, and not a keyword, built-in function or class, NIL, or a
// class-context form (Me, Base, Constructor), any of which would no
// longer read as a user identifier (issue #258). The dotted literals and
// operators (`.T.`, `.AND.`) never arrive here whole; PrepareRename and
// Rename reject them by token (issue #378).
func isValidIdentifier(name string) bool {
	return userName(name) && !constants.IsKeyword(strings.ToUpper(name))
}

// userName is isValidIdentifier for a name already written: one spelled
// like a keyword counts, as the lexer reads it.
// sourceName reports whether a word at the cursor, whose token is no
// keyword, literal or operator, may be renamed: userName, NIL included,
// which the lexer gives as a name where it is one (`:PROCEDURE NIL;`,
// `Me:NIL()`).
func sourceName(name string) bool {
	return userName(name) || strings.EqualFold(name, "nil")
}

func userName(name string) bool {
	return isUserDefinedIdentifier(name) &&
		!constants.IsSSLFunction(name) &&
		!constants.IsSSLClass(name) &&
		!strings.EqualFold(name, "nil") &&
		!constants.IsSSLClassContextForm(name)
}

// getWordRange finds the range of the word at the given position. Columns
// are runes, matching the lexer and every other range the server emits —
// a byte column skews the range after any non-ASCII character on the line
// (issue #258).
func getWordRange(text string, line, column int, word string) *Range {
	lines := strings.Split(text, "\n")
	if line < 1 || line > len(lines) {
		return nil
	}

	runes := []rune(lines[line-1])
	wordRunes := []rune(strings.ToLower(word))
	n := len(wordRunes)
	if n == 0 {
		return nil
	}

	for start := 0; start+n <= len(runes); start++ {
		if strings.ToLower(string(runes[start:start+n])) != string(wordRunes) {
			continue
		}
		startCol := start + 1 // 1-based
		endCol := startCol + n
		if column < startCol || column > endCol {
			continue
		}
		isWordStart := start == 0 || !isIdentifierRune(runes[start-1])
		isWordEnd := start+n >= len(runes) || !isIdentifierRune(runes[start+n])
		if isWordStart && isWordEnd {
			return &Range{
				Start: Position{Line: line - 1, Character: start},
				End:   Position{Line: line - 1, Character: start + n},
			}
		}
	}

	return nil
}

// isIdentifierRune checks if a rune can be part of an identifier.
func isIdentifierRune(r rune) bool {
	return r < 128 && isIdentifierChar(byte(r))
}

// isIdentifierChar checks if a character can be part of an identifier.
func isIdentifierChar(c byte) bool {
	return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || (c >= '0' && c <= '9') || c == '_'
}

// RenamesClassField reports whether the symbol at a 1-based line/column is
// a field of the class the file declares. A field is never renamed: its
// uses are member accesses (Me:field in the class and its descendants,
// obj:field wherever an object of the class goes), which rename leaves
// alone (A20) and cannot all find, so only the declaration would change.
// Rename answers no edits then; the server uses this to say why.
func RenamesClassField(text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	tokens := lexText(text)
	if cursorInText(tokens, line, column) || cursorOnMember(text, line, column) {
		return false
	}
	return classFieldAt(tokens, text, line, column, procedures, variables)
}

// classFieldAt reports whether the name at the cursor resolves to a name
// a class file declares outside every procedure: one of its fields. A
// parameter or local of the same name is a symbol of its own and is not.
func classFieldAt(tokens []lexer.Token, text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	if !hasClassDeclaration(tokens) {
		return false
	}
	word := strings.ToLower(lexer.GetWordAtPosition(text, line, column))
	if word == "" {
		return false
	}
	decl, found := declarationPosition(tokens, text, line, column, procedures, variables)
	if !found {
		return false
	}
	for _, v := range variables {
		if v.Scope == parser.ScopeParameter || parser.FindProcedureAtLine(procedures, v.Line) != nil {
			continue
		}
		if v.Line == decl.Line+1 && strings.ToLower(v.Name) == word {
			return true
		}
	}
	return false
}

// textBuiltMayHold reports whether, while a built-in of the file runs or
// looks up text built where it runs (BuildsText), the name is a word of
// the file's strings or bodies (BuiltTextWords) or may be built from its
// strings (StringsMayName), or a marker of text whose use is not seen
// may build it (markerMayBuild).
func (r referenceSet) textBuiltMayHold() bool {
	if len(r.matches) == 0 {
		return false
	}
	lower := r.matches[0].lower
	return BuildsText(r.tokens) && (BuiltTextWords(r.tokens)[lower] || StringsMayName(r.tokens, lower)) || markerMayBuild(r.tokens, lower)
}

// firstProcedure returns the procedure of procs that starts first, so a
// reason names the same one each time; nil when there is none.
func firstProcedure(procs map[int]*parser.ProcedureInfo) *parser.ProcedureInfo {
	if len(procs) == 0 {
		return nil
	}
	return procs[slices.Min(slices.Collect(maps.Keys(procs)))]
}
