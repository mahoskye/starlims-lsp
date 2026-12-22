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

// PrepareRenameDispatchTarget returns the last-segment rename range for a
// dotted (2+ part) dispatch target string at 1-based (line, column), or nil.
func PrepareRenameDispatchTarget(tokens []lexer.Token, line, column int) *PrepareRenameResult {
	if InlineBodyAt(tokens)(Position{Line: line - 1, Character: column - 1}) {
		return nil
	}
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
	}
	return nil
}

// PrepareRename checks if a rename is valid at the given position.
// Returns nil if renaming is not allowed at this position.
func PrepareRename(text string, line, column int, uri string, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) *PrepareRenameResult {
	tokens := lexShared(text)
	if InlineBodyAt(tokens)(Position{Line: line - 1, Character: column - 1}) {
		return nil
	}

	// Dotted procedure names (`:PROCEDURE A.B;` or same-file `DoProc("A.B")`)
	// are not safely renameable: check before DispatchTargetAt so the last
	// segment of `DoProc("A.B")` does not offer a rename that fails or corrupts.
	if dottedProcedureAt(tokens, line, column, procedures) != nil {
		return nil
	}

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
	if _, _, _, ok := dottedIdentifierAt(tokens, line, column); ok {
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
	tokens := lexShared(text)
	if InlineBodyAt(tokens)(Position{Line: line - 1, Character: column - 1}) {
		return nil
	}
	if dottedProcedureAt(tokens, line, column, procedures) != nil {
		return nil
	}
	if _, _, _, ok := dottedIdentifierAt(tokens, line, column); ok {
		return nil
	}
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
	if symbolFamily(r.matches[0].role) != familyVariable {
		return false
	}
	if (BuildsText(r.tokens) || RunsPassedCode(r.tokens)) && r.fetchedInlineMayName(lower) {
		return true
	}
	return (BuildsText(r.tokens) && (BuiltTextWords(r.tokens)[lower] || StringsMayName(r.tokens, lower)) || markerMayBuild(r.tokens, lower))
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
	var fileTokens []lexer.Token
	if procedures != nil {
		fileTokens = tokens
	}
	return scriptCallsDepth(fileTokens, tokens, procedures, procs, before, 0, true)
}

func scriptCallsDepth(fileTokens, tokens []lexer.Token, procedures []parser.ProcedureInfo, procs []string, before int, depth int, skipInline bool) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	var inline func(Position) bool
	if depth == 0 && skipInline {
		inline = InlineBodyAt(tokens)
	}
	var ownFetches map[int]bool
	var ownComputed bool
	var seenChain map[int]bool
	next := 0 // the first procedure that does not end before this token
	for i, t := range tokens {
		for next < len(procedures) && procedures[next].EndLine < t.Line {
			next++
		}
		if next < len(procedures) && procedures[next].StartLine <= t.Line {
			continue
		}
		if inline != nil && inline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if block := readCodeBlock(t); block != nil && scriptCalls(block.body(), nil, procs, 1<<30) {
				return true
			}
			if fileTokens != nil {
				if block := readCodeBlock(t); block != nil && scriptCallsBlockRefs(fileTokens, block.body(), procs, depth+1) {
					return true
				}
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
			if memberAt(tokens, i) || IsDotGluedName(tokens, i) {
				continue
			}
			if lower == "doproc" || lower == "execfunction" || lower == "execudf" {
				if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
					arg := nextSignificantToken(tokens, open+1)
					if arg < 0 || tokens[arg].Type != lexer.TokenString {
						return true
					}
					nextTok := nextSignificantToken(tokens, arg+1)
					if nextTok < 0 || (tokens[nextTok].Text != ")" && tokens[nextTok].Text != ",") {
						return true
					}
				}
			}
			if lower == "limstype" || lower == "lcase" {
				if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
					parts := callArguments(tokens, open)
					args := []int{0}
					if lower == "lcase" {
						args = []int{1, 2}
					}
					for _, a := range args {
						if a < len(parts) && len(parts[a]) > 0 && !isSingleStaticLiteral(parts[a]) {
							return true
						}
					}
				}
			}
			if at, ok := codeBuiltins[lower]; ok && len(procs) > 0 {
				if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
					parts := callArguments(tokens, open)
					if at < len(parts) && holdsName(parts[at]) && !isRegionOrInlineCall(parts[at]) {
						return true
					}
				}
			}
			if lower == "getregion" || lower == "getregionex" || lower == "getinlinecode" {
				if fileTokens != nil {
					if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
						parts := callArguments(tokens, open)
						want := ""
						if len(parts) > 0 {
							if name, ok := oneString(parts[0]); ok {
								want = strings.ToLower(name)
							}
						}
						if lower == "getinlinecode" {
							matched := false
							for _, blk := range allInlineBlocks(fileTokens) {
								if want != "" && blk.name != want {
									continue
								}
								matched = true
								if scriptCallsDepth(fileTokens, blk.body, nil, procs, 1<<30, depth+1, false) {
									return true
								}
								var sb strings.Builder
								for _, u := range blk.body {
									sb.WriteString(u.Text)
								}
								if raw := sb.String(); strings.Count(raw, "?") > 1 {
									for _, m := range scanMarkers(raw, true, false) {
										if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built {
											mToks := markerTokens(raw[m.start+1 : m.end-1])
											if scriptCallsDepth(fileTokens, mToks, nil, procs, 1<<30, depth+1, false) {
												return true
											}
										}
									}
								}
							}
							if len(procs) > 0 {
								if want == "" || !matched {
									return true
								} else if depth > 0 {
									// D24: nested GetInlineCode inside dynamic contexts is conservatively refused.
									return true
								}
								if !ownComputed {
									ownFetches = ownInlineFetches(fileTokens)
									ownComputed = true
								}
								if !ownFetches[i] {
									return true
								}
							}
						} else {
							matched := false
							for ri, rt := range fileTokens {
								if rt.Type != lexer.TokenRegionBody {
									continue
								}
								regName := ""
								if prev := previousSignificantTokenIndex(fileTokens, ri-1); prev >= 0 && fileTokens[prev].Text == ";" {
									if nameIdx := previousSignificantTokenIndex(fileTokens, prev-1); nameIdx >= 0 && fileTokens[nameIdx].Type == lexer.TokenIdentifier {
										regName = strings.ToLower(fileTokens[nameIdx].Text)
									}
								}
								if want != "" && regName != want {
									continue
								}
								matched = true
								if strings.Count(rt.Text, "?") <= 1 {
									continue
								}
								for _, m := range scanMarkers(rt.Text, true, false) {
									if m.start >= 0 && m.end <= len(rt.Text) && m.end-m.start > 2 && !m.built {
										mToks := markerTokens(rt.Text[m.start+1 : m.end-1])
										if scriptCallsDepth(fileTokens, mToks, nil, procs, 1<<30, depth+1, false) {
											return true
										}
									}
								}
							}
							if len(procs) > 0 && (want == "" || !matched) {
								return true
							}
						}
					}
				}
			}
		case lexer.TokenString:
			for _, word := range strings.FieldsFunc(strings.ToLower(t.Text), func(r rune) bool { return !isIdentifierRune(r) }) {
				if slices.ContainsFunc(procs, func(p string) bool { return strings.EqualFold(p, word) }) {
					return true
				}
			}
			if codeToks, ok := textCodeInnerTokens(tokens, i); ok && scriptCallsDepth(fileTokens, codeToks, nil, procs, 1<<30, depth+1, false) {
				return true
			}
			if s, ok := closedStringContent(t); ok && strings.Count(s, "?") > 1 {
				for _, m := range scanMarkers(s, true, false) {
					if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && !m.built {
						mToks := markerTokens(s[m.start+1 : m.end-1])
						if scriptCallsDepth(fileTokens, mToks, nil, procs, 1<<30, depth+1, false) {
							return true
						}
					}
				}
			}
			if !seenChain[i] && strings.Contains(t.Text, "?") {
				if joined, count := joinedLiteralChain(tokens, i, &seenChain); count > 1 && strings.Count(joined, "?") > 1 {
					for _, m := range scanMarkers(joined, true, false) {
						if m.start >= 0 && m.end <= len(joined) && m.end-m.start > 2 && !m.built {
							mToks := markerTokens(joined[m.start+1 : m.end-1])
							if scriptCallsDepth(fileTokens, mToks, nil, procs, 1<<30, depth+1, false) {
								return true
							}
						}
					}
				}
			}
		}
	}
	return false
}

// isRegionOrInlineCall reports whether arg is a single GetRegion/GetRegionEx/GetInlineCode(...) call.
func isRegionOrInlineCall(arg []lexer.Token) bool {
	if len(arg) < 3 || arg[0].Type != lexer.TokenIdentifier {
		return false
	}
	lower := strings.ToLower(arg[0].Text)
	if lower != "getregion" && lower != "getregionex" && lower != "getinlinecode" {
		return false
	}
	if arg[1].Text != "(" || arg[len(arg)-1].Text != ")" {
		return false
	}
	depth := 0
	for i := 1; i < len(arg); i++ {
		switch arg[i].Text {
		case "(":
			depth++
		case ")":
			depth--
			if depth == 0 {
				return i == len(arg)-1
			}
		}
	}
	return false
}

// hasClobberBefore reports whether tokens[:stopIdx] contains a completed call
// that may run code, a property access, :INCLUDE, or :LABEL before stopIdx.
func hasClobberBefore(tokens []lexer.Token, stopIdx int) bool {
	var openCalls []int
	for j := 0; j < stopIdx && j < len(tokens); j++ {
		if len(openCalls) > 0 && slices.ContainsFunc(openCalls, func(end int) bool { return end < j }) {
			return true
		}
		t := tokens[j]
		switch {
		case t.Type == lexer.TokenKeyword:
			switch strings.ToUpper(t.Text) {
			case ":INCLUDE", ":LABEL":
				return true
			}
		case t.Type == lexer.TokenIdentifier:
			if strings.EqualFold(t.Text, "GetInlineCode") && !followsMemberColon(tokens, j) && !IsDotGluedName(tokens, j) {
				continue
			}
			open := nextSignificantToken(tokens, j+1)
			switch {
			case open >= 0 && tokens[open].Text == "(" && mayRunCode(tokens, j):
				if closing := matchingClose(tokens, open); closing > 0 {
					openCalls = append(openCalls, closing)
				} else {
					return true
				}
			case memberAt(tokens, j) && (open < 0 || tokens[open].Text != "("):
				return true
			}
		}
	}
	return len(openCalls) > 0 && slices.ContainsFunc(openCalls, func(end int) bool { return end < stopIdx })
}

// scriptCallsBlockRefs scans a code block's body solely for GetRegion,
// GetRegionEx, and GetInlineCode calls resolved against the enclosing
// fileTokens (which scriptCalls(block.body(), nil, ...) cannot see).
func scriptCallsBlockRefs(fileTokens, tokens []lexer.Token, procs []string, depth int) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	var seenChain map[int]bool
	for i, t := range tokens {
		switch t.Type {
		case lexer.TokenCodeBlock:
			if nested := readCodeBlock(t); nested != nil && scriptCallsBlockRefs(fileTokens, nested.body(), procs, depth+1) {
				return true
			}
		case lexer.TokenIdentifier:
			if memberAt(tokens, i) || IsDotGluedName(tokens, i) {
				continue
			}
			lower := strings.ToLower(t.Text)
			if lower != "getinlinecode" && lower != "getregion" && lower != "getregionex" {
				continue
			}
			open := nextSignificantToken(tokens, i+1)
			if open < 0 || tokens[open].Text != "(" {
				continue
			}
			parts := callArguments(tokens, open)
			want := ""
			if len(parts) > 0 {
				if name, ok := oneString(parts[0]); ok {
					want = strings.ToLower(name)
				}
			}
			if lower == "getinlinecode" {
				if len(procs) > 0 {
					// D24: GetInlineCode inside a code block is conservatively refused.
					return true
				}
			} else {
				matched := false
				for ri, rt := range fileTokens {
					if rt.Type != lexer.TokenRegionBody {
						continue
					}
					regName := ""
					if prev := previousSignificantTokenIndex(fileTokens, ri-1); prev >= 0 && fileTokens[prev].Text == ";" {
						if nameIdx := previousSignificantTokenIndex(fileTokens, prev-1); nameIdx >= 0 && fileTokens[nameIdx].Type == lexer.TokenIdentifier {
							regName = strings.ToLower(fileTokens[nameIdx].Text)
						}
					}
					if want != "" && regName != want {
						continue
					}
					matched = true
					if strings.Count(rt.Text, "?") <= 1 {
						continue
					}
					for _, m := range scanMarkers(rt.Text, true, false) {
						if m.start >= 0 && m.end <= len(rt.Text) && m.end-m.start > 2 && !m.built {
							mToks := markerTokens(rt.Text[m.start+1 : m.end-1])
							if scriptCallsDepth(fileTokens, mToks, nil, procs, 1<<30, depth+1, false) {
								return true
							}
						}
					}
				}
				if len(procs) > 0 && (want == "" || !matched) {
					return true
				}
			}
		case lexer.TokenString:
			if innerToks, ok := textCodeInnerTokens(tokens, i); ok && scriptCallsBlockRefs(fileTokens, innerToks, procs, depth+1) {
				return true
			}
			if txt, ok := closedStringContent(t); ok && strings.Count(txt, "?") > 1 {
				for _, m := range scanMarkers(txt, true, false) {
					if m.start >= 0 && m.end <= len(txt) && m.end-m.start > 2 && !m.built {
						mToks := markerTokens(txt[m.start+1 : m.end-1])
						if scriptCallsBlockRefs(fileTokens, mToks, procs, depth+1) {
							return true
						}
					}
				}
			}
			if !seenChain[i] && strings.Contains(t.Text, "?") {
				if joined, count := joinedLiteralChain(tokens, i, &seenChain); count > 1 && strings.Count(joined, "?") > 1 {
					for _, m := range scanMarkers(joined, true, false) {
						if m.start >= 0 && m.end <= len(joined) && m.end-m.start > 2 && !m.built {
							mToks := markerTokens(joined[m.start+1 : m.end-1])
							if scriptCallsBlockRefs(fileTokens, mToks, procs, depth+1) {
								return true
							}
						}
					}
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
		if o.inInline || o.lower != name || o.binding != 0 || symbolFamily(o.role) != familyVariable {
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
	if r.family == familyProcedure {
		return false
	}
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
			listed := edited[e]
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
	inline := InlineBodyAt(tokens)
	var blocks map[string]bool
	var spellings []string
	var addNested func(toks []lexer.Token, block string, depth int)
	addNested = func(toks []lexer.Token, block string, depth int) {
		if depth >= maxNestedCodeBlockDepth {
			return
		}
		for _, u := range toks {
			switch u.Type {
			case lexer.TokenIdentifier:
				if strings.EqualFold(u.Text, lower) {
					if blocks == nil {
						blocks = map[string]bool{}
					}
					blocks[block] = true
					if !slices.Contains(spellings, u.Text) {
						spellings = append(spellings, u.Text)
					}
				}
			case lexer.TokenCodeBlock:
				if b := readCodeBlock(u); b != nil {
					addNested(b.body(), block, depth+1)
				}
			case lexer.TokenString:
				if s, ok := closedStringContent(u); ok && s != "" {
					addNested(lexer.NewLexer(s).Tokenize(), block, depth+1)
					if strings.Contains(s, "?") {
						for _, m := range scanMarkers(s, true, false) {
							if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && !m.built {
								addNested(markerTokens(s[m.start+1:m.end-1]), block, depth+1)
							}
						}
					}
				}
			}
		}
	}
	for _, t := range tokens {
		pos := tokenToRange(t).Start
		if t.Type == lexer.TokenIdentifier && inline(pos) && strings.EqualFold(t.Text, lower) {
			if blocks == nil {
				blocks = map[string]bool{}
			}
			blocks[inlineBlockAtPos(tokens, pos)] = true
			if !slices.Contains(spellings, t.Text) {
				spellings = append(spellings, t.Text)
			}
		}
		if !inline(pos) {
			continue
		}
		switch t.Type {
		case lexer.TokenCodeBlock:
			if b := readCodeBlock(t); b != nil {
				addNested(b.body(), inlineBlockAtPos(tokens, pos), 1)
			}
		case lexer.TokenString:
			if s, ok := closedStringContent(t); ok && s != "" {
				block := inlineBlockAtPos(tokens, pos)
				addNested(lexer.NewLexer(s).Tokenize(), block, 1)
				if strings.Contains(s, "?") {
					for _, m := range scanMarkers(s, true, false) {
						if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && !m.built {
							addNested(markerTokens(s[m.start+1:m.end-1]), block, 1)
						}
					}
				}
			}
		case lexer.TokenComment:
			if strings.Count(t.Text, "?") > 1 {
				block := inlineBlockAtPos(tokens, pos)
				for _, m := range scanMarkers(t.Text, true, false) {
					if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 && !m.built {
						spanToks := markerTokens(t.Text[m.start+1 : m.end-1])
						addNested(spanToks, block, 1)
						if !blocks[block] && StringNamesOf(spanToks).MayName(lower) {
							if blocks == nil {
								blocks = map[string]bool{}
							}
							blocks[block] = true
							if !slices.Contains(spellings, "") {
								spellings = append(spellings, "")
							}
						}
					}
				}
			}
		}
	}
	for _, blk := range allInlineBlocks(tokens) {
		if !blocks[blk.name] && StringNamesOf(blk.body).MayName(lower) {
			if blocks == nil {
				blocks = map[string]bool{}
			}
			blocks[blk.name] = true
			if !slices.Contains(spellings, "") {
				spellings = append(spellings, "")
			}
		}
	}
	return blocks, spellings
}

type inlineBlockBody struct {
	name string
	line int
	body []lexer.Token
}

type keptInlineBlocks struct {
	tokens []lexer.Token
	blocks []inlineBlockBody
}

var inlineBlocksMemo struct {
	sync.Mutex
	kept []keptInlineBlocks
}

func allInlineBlocks(tokens []lexer.Token) []inlineBlockBody {
	if len(tokens) == 0 {
		return nil
	}
	inlineBlocksMemo.Lock()
	for k, kept := range inlineBlocksMemo.kept {
		if len(kept.tokens) == len(tokens) && &kept.tokens[0] == &tokens[0] {
			inlineBlocksMemo.kept[0], inlineBlocksMemo.kept[k] = kept, inlineBlocksMemo.kept[0]
			inlineBlocksMemo.Unlock()
			return kept.blocks
		}
	}
	inlineBlocksMemo.Unlock()

	var out []inlineBlockBody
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
		if semi < 0 || tokens[semi].Text != ";" {
			continue
		}
		end := semi + 1
		for end < len(tokens) && !(tokens[end].Type == lexer.TokenKeyword && strings.EqualFold(tokens[end].Text, ":ENDINLINECODE")) && tokens[end].Type != lexer.TokenEOF {
			end++
		}
		out = append(out, inlineBlockBody{name: strings.ToLower(name), line: t.Line, body: tokens[semi+1 : end]})
	}
	inlineBlocksMemo.Lock()
	inlineBlocksMemo.kept = append([]keptInlineBlocks{{tokens, out}}, inlineBlocksMemo.kept[:min(len(inlineBlocksMemo.kept), 7)]...)
	inlineBlocksMemo.Unlock()
	return out
}

func (r referenceSet) fetchedInlineMayName(lower string) bool {
	blocks, spellings := InlineBlocksNaming(r.tokens, lower)
	return len(blocks) > 0 && FetchesInlineAsText(r.tokens, blocks, spellings)
}

// inlineFetch is a GetInlineCode call: the block it names, in lower case,
// "" when the name is not one string, and the names its list writes, nil
// when there is none or it is not written in the call.
type inlineFetch struct {
	at      int // top-level token index of GetInlineCode, or -1 inside a code block / textCode string
	block   string
	list    []string
	entries []Position // 0-based document start position of each listed name's content
}

type keptInlineFetches struct {
	tokens  []lexer.Token
	fetches []inlineFetch
}

var inlineFetchesMemo struct {
	sync.Mutex
	kept []keptInlineFetches
}

// inlineFetches lists the GetInlineCode calls of tokens, recursing into
// TokenCodeBlock bodies and textCode literal strings (`ExecUdf`, `LimsType`,
// `LCase`) while skipping unfetched :BEGININLINECODE bodies (D23), member
// calls (`o:GetInlineCode`), and dot-glued non-calls (`o.AND.GetInlineCode`).
func inlineFetches(tokens []lexer.Token) []inlineFetch {
	if len(tokens) == 0 {
		return nil
	}
	inlineFetchesMemo.Lock()
	for k, kept := range inlineFetchesMemo.kept {
		if len(kept.tokens) == len(tokens) && &kept.tokens[0] == &tokens[0] {
			inlineFetchesMemo.kept[0], inlineFetchesMemo.kept[k] = kept, inlineFetchesMemo.kept[0]
			inlineFetchesMemo.Unlock()
			return kept.fetches
		}
	}
	inlineFetchesMemo.Unlock()

	out := inlineFetchesDepth(tokens, Position{}, 0)
	inlineFetchesMemo.Lock()
	inlineFetchesMemo.kept = append([]keptInlineFetches{{tokens, out}}, inlineFetchesMemo.kept[:min(len(inlineFetchesMemo.kept), 7)]...)
	inlineFetchesMemo.Unlock()
	return out
}

func inlineFetchesDepth(tokens []lexer.Token, origin Position, depth int) []inlineFetch {
	if depth >= maxNestedCodeBlockDepth {
		return nil
	}
	var inInline func(Position) bool
	if depth == 0 {
		inInline = InlineBodyAt(tokens)
	}
	var out []inlineFetch
	var seenChain map[int]bool
	for i, t := range tokens {
		if inInline != nil && inInline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil {
				out = append(out, inlineFetchesDepth(b.body(), origin, depth+1)...)
			}
			continue
		}
		if inner, ok := textCodeInnerTokens(tokens, i); ok {
			start := offsetPosition(origin, Position{Line: t.Line - 1, Character: t.Column - 1})
			at := Position{Line: start.Line, Character: start.Character + 1}
			out = append(out, inlineFetchesDepth(inner, at, depth+1)...)
			continue
		}
		if t.Type == lexer.TokenRegionBody && strings.Contains(t.Text, "?") {
			strStart := offsetPosition(origin, Position{Line: t.Line - 1, Character: t.Column - 1})
			for _, m := range scanMarkers(t.Text, true, false) {
				if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 && !m.built {
					markerStart := advancePosition(strStart, t.Text[:m.start+1])
					out = append(out, inlineFetchesDepth(markerTokens(t.Text[m.start+1:m.end-1]), markerStart, depth+1)...)
				}
			}
			continue
		}
		if !seenChain[i] && t.Type == lexer.TokenString && strings.Contains(t.Text, "?") {
			c := sqlChainOf(tokens, i)
			markChainLiterals(&seenChain, c)
			for _, m := range c.markers() {
				if m.start >= 0 && m.end <= len(c.text) && m.end-m.start > 2 && !(m.quoted && c.call != "" && !m.unsure) {
					markerText := c.text[m.start+1 : m.end-1]
					for _, f := range inlineFetchesDepth(markerTokens(markerText), Position{}, depth+1) {
						for k, entry := range f.entries {
							off := posToByteOffset(markerText, entry)
							if docPos, ok := chainBytePos(tokens, c, origin, m.start+1+off); ok {
								f.entries[k] = docPos
							} else {
								f.entries[k] = Position{Line: -1, Character: -1}
							}
						}
						out = append(out, f)
					}
				}
			}
			continue
		}
		if t.Type != lexer.TokenIdentifier || !strings.EqualFold(t.Text, "GetInlineCode") || followsMemberColon(tokens, i) || IsDotGluedName(tokens, i) {
			continue
		}
		open := nextSignificantToken(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		atIdx := -1
		if depth == 0 {
			atIdx = i
		}
		f := inlineFetch{at: atIdx}
		parts := callArguments(tokens, open)
		if len(parts) > 0 {
			if name, ok := oneString(parts[0]); ok {
				f.block = strings.ToLower(name)
			}
		}
		if len(parts) > 1 {
			for _, n := range parts[1] {
				if s, ok := stringContent(n); ok && n.Type == lexer.TokenString {
					p := offsetPosition(origin, Position{Line: n.Line - 1, Character: n.Column - 1})
					p.Character++
					f.list = append(f.list, s)
					f.entries = append(f.entries, p)
				}
			}
		}
		out = append(out, f)
	}
	return out
}

// InlineBlockNames lists the lower-case names of all :BEGININLINECODE blocks
// defined in tokens (deduplicated).
func InlineBlockNames(tokens []lexer.Token) []string {
	var out []string
	for _, blk := range allInlineBlocks(tokens) {
		if blk.name != "" && !slices.Contains(out, blk.name) {
			out = append(out, blk.name)
		}
	}
	return out
}

// HasInlineFetch reports whether tokens contains any GetInlineCode call.
func HasInlineFetch(tokens []lexer.Token) bool {
	return len(inlineFetches(tokens)) > 0
}

func posToByteOffset(text string, p Position) int {
	line, col := 0, 0
	for byteOff, r := range text {
		if line == p.Line && col == p.Character {
			return byteOff
		}
		if r == '\n' {
			line++
			col = 0
		} else {
			col++
		}
	}
	return len(text)
}

func chainBytePos(tokens []lexer.Token, c sqlChain, origin Position, chainOff int) (Position, bool) {
	for j := c.first; j <= c.last; j++ {
		from, ok := c.at[j]
		if !ok {
			continue
		}
		n := len(literalContent(tokens[j]))
		if size, trimmed := c.size[j]; trimmed {
			n = min(n, size)
		}
		if chainOff >= from && chainOff < from+n {
			tokStart := offsetPosition(origin, Position{Line: tokens[j].Line - 1, Character: tokens[j].Column - 1})
			prefixEnd := min(1+chainOff-from, len(tokens[j].Text))
			return advancePosition(tokStart, tokens[j].Text[:prefixEnd]), true
		}
	}
	return Position{}, false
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
	inline := InlineBodyAt(tokens)
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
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
			if !followsMemberColon(tokens, i) && !IsDotGluedName(tokens, i) {
				if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
					if closing := matchingClose(tokens, open); closing < 0 || hasClobberBefore(tokens[open+1:closing], closing-open-1) {
						clear(registered)
						break
					}
					if parts := callArguments(tokens, open); len(parts) > 0 {
						if name, ok := oneString(parts[0]); ok && registered[strings.ToLower(name)] {
							if own == nil {
								own = map[int]bool{}
							}
							own[i] = true
						}
					}
				}
				break
			}
			fallthrough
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
		if strings.Contains(text.String()[m.start:m.end], ":") {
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

// inlineBlockAtPos names, in lower case, the :BEGININLINECODE block whose
// body holds the 0-based position pos (including one-line blocks).
func inlineBlockAtPos(tokens []lexer.Token, pos Position) string {
	name := ""
	for i, t := range tokens {
		if positionBefore(pos, tokenToRange(t).Start) {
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
			otherSet := make(map[int]*parser.ProcedureInfo, len(b.binders[other]))
			for _, o := range b.binders[other] {
				otherSet[o.StartLine] = o
			}
			allAboveOther := graph.reaching(otherSet, never)
			deferredSet := make(map[int]*parser.ProcedureInfo, len(b.deferredIn[s]))
			maybeJoined := false
			for _, p := range b.deferredIn[s] {
				deferredSet[p.StartLine] = p
				if b.storedIn[p.StartLine] || allAboveOther[p.StartLine] {
					maybeJoined = true
				}
			}
			if !maybeJoined {
				for c := range graph.reaching(deferredSet, never) {
					if otherSet[c] != nil || allAboveOther[c] {
						maybeJoined = true
						break
					}
				}
			}
			if maybeJoined {
				for _, p := range b.deferredIn[s] {
					// Kept in a variable, it may be run from anywhere.
					if b.storedIn[p.StartLine] {
						return fmt.Sprintf("a `?name?` placeholder or a code block in '%s' may run under '%s', which has its own variable of this name; rename does not edit that", p.Name, b.binders[other][0].Name)
					}
					above := graph.reaching(map[int]*parser.ProcedureInfo{p.StartLine: p}, never)
					hit := allAboveOther[p.StartLine]
					if !hit {
						for c := range above {
							if otherSet[c] != nil || allAboveOther[c] {
								hit = true
								break
							}
						}
					}
					if !hit {
						continue
					}
					for _, o := range b.binders[other] {
						aboveO := graph.reaching(map[int]*parser.ProcedureInfo{o.StartLine: o}, never)
						joined := aboveO[p.StartLine] || above[o.StartLine]
						for c := range above {
							joined = joined || aboveO[c]
						}
						if joined {
							return fmt.Sprintf("a `?name?` placeholder or a code block in '%s' may run under '%s', which has its own variable of this name; rename does not edit that", p.Name, o.Name)
						}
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
	const topLevelCaller = -2
	g := &callGraph{procedures: r.procedures, callers: map[int][]int{}, calledBy: map[int]bool{}, firstCall: map[int]int{}}
	byName := make(map[string]int, len(r.procedures))
	for _, p := range r.procedures {
		byName[strings.ToLower(p.Name)] = p.StartLine
	}
	inline := InlineBodyAt(r.tokens)
	blocks := allInlineBlocks(r.tokens)
	type regionBody struct {
		name string
		text string
	}
	var regions []regionBody
	for i, t := range r.tokens {
		if t.Type == lexer.TokenRegionBody {
			name := ""
			if prev := previousSignificantTokenIndex(r.tokens, i-1); prev >= 0 {
				if r.tokens[prev].Text == ";" {
					if nameIdx := previousSignificantTokenIndex(r.tokens, prev-1); nameIdx >= 0 && r.tokens[nameIdx].Type == lexer.TokenIdentifier {
						name = strings.ToLower(r.tokens[nameIdx].Text)
					}
				}
			}
			regions = append(regions, regionBody{name: name, text: t.Text})
		}
	}
	callsAny := map[int]bool{}
	type deferredEffect struct {
		directCallees []int
		blockCallees  []int
		doesCallAny   bool
		blockCallsAny bool
	}
	var probing *deferredEffect
	var edgeGen int
	var scan func(tokens []lexer.Token, caller int, line int)
	call := func(caller, callee, line int) {
		if probing != nil {
			if caller == -1 {
				if !slices.Contains(probing.blockCallees, callee) {
					probing.blockCallees = append(probing.blockCallees, callee)
				}
			} else if !slices.Contains(probing.directCallees, callee) {
				probing.directCallees = append(probing.directCallees, callee)
			}
			return
		}
		// A procedure's own name (its :PROCEDURE line, or recursion)
		// reaches nothing new.
		if caller == callee {
			return
		}
		if caller == -1 {
			if !g.calledBy[callee] {
				g.calledBy[callee] = true
				edgeGen++
			}
			return
		}
		g.callers[callee] = append(g.callers[callee], caller)
		edgeGen++
		if caller >= 0 {
			if first, ok := g.firstCall[caller]; !ok || line < first {
				g.firstCall[caller] = line
			}
		}
	}
	callAny := func(caller, line int) {
		if probing != nil {
			if caller == -1 {
				probing.blockCallsAny = true
			} else {
				probing.doesCallAny = true
			}
			return
		}
		for _, p := range r.procedures {
			call(caller, p.StartLine, line)
		}
		if caller >= 0 || caller == topLevelCaller {
			callsAny[caller] = true
		}
	}
	scanRawSQL := func(raw string, caller, at int) {
		if strings.Count(raw, "?") > 1 {
			lowerRaw := strings.ToLower(raw)
			for _, m := range scanMarkers(lowerRaw, true, false) {
				if m.start >= 0 && m.end <= len(lowerRaw) && m.end-m.start > 2 && !m.built {
					scan(markerTokens(lowerRaw[m.start+1:m.end-1]), caller, at)
				}
			}
		}
	}
	scanDepth := 0
	skipInline := true
	scanInlineBody := func(body []lexer.Token, caller int, line int) {
		prev := skipInline
		skipInline = false
		scan(body, caller, line)
		skipInline = prev
	}
	scan = func(tokens []lexer.Token, caller int, line int) {
		if scanDepth >= maxNestedCodeBlockDepth {
			return
		}
		scanDepth++
		defer func() { scanDepth-- }()
		var seenChain map[int]bool
		for i, t := range tokens {
			if skipInline && scanDepth == 1 && inline(tokenToRange(t).Start) {
				continue
			}
			at := line
			if caller >= 0 && line == 0 {
				at = t.Line
			}
			switch t.Type {
			case lexer.TokenIdentifier:
				lower := strings.ToLower(t.Text)
				if callee, ok := byName[lower]; ok {
					if caller != topLevelCaller {
						call(caller, callee, at)
					} else if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
						call(caller, callee, at)
					}
				}
				if (lower == "getinlinecode" || lower == "getregion" || lower == "getregionex") && !memberAt(tokens, i) && !IsDotGluedName(tokens, i) {
					if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
						parts := callArguments(tokens, open)
						want := ""
						if len(parts) > 0 {
							if name, ok := oneString(parts[0]); ok {
								want = strings.ToLower(name)
							}
						}
						if lower == "getinlinecode" {
							for _, blk := range blocks {
								if want != "" && blk.name != want {
									continue
								}
								scanInlineBody(blk.body, caller, at)
								var sb strings.Builder
								for _, u := range blk.body {
									sb.WriteString(u.Text)
								}
								scanRawSQL(sb.String(), caller, at)
							}
						} else {
							for _, reg := range regions {
								if want != "" && reg.name != want {
									continue
								}
								scanRawSQL(reg.text, caller, at)
							}
						}
					}
				}
				if memberAt(tokens, i) || IsDotGluedName(tokens, i) {
					continue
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
				if lower == "limstype" || lower == "lcase" {
					open := nextSignificantToken(tokens, i+1)
					if open < 0 || tokens[open].Text != "(" {
						continue
					}
					parts := callArguments(tokens, open)
					args := []int{0}
					if lower == "lcase" {
						args = []int{1, 2}
					}
					for _, a := range args {
						if a < len(parts) && len(parts[a]) > 0 && !isSingleStaticLiteral(parts[a]) {
							lineAt := at
							callAny(caller, lineAt)
							break
						}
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
				if strings.Count(inner, "?") > 1 {
					for _, m := range scanMarkers(inner, true, false) {
						if m.start >= 0 && m.end <= len(inner) && m.end-m.start > 2 && !m.built {
							scan(markerTokens(inner[m.start+1:m.end-1]), caller, at)
						}
					}
				}
				if codeToks, ok := textCodeInnerTokens(tokens, i); ok {
					scan(codeToks, caller, at)
				}
				if !seenChain[i] && strings.Contains(t.Text, "?") {
					if joined, count := joinedLiteralChain(tokens, i, &seenChain); count > 1 && strings.Count(joined, "?") > 1 {
						joined = strings.ToLower(joined)
						for _, m := range scanMarkers(joined, true, false) {
							if m.start >= 0 && m.end <= len(joined) && m.end-m.start > 2 && !m.built {
								scan(markerTokens(joined[m.start+1:m.end-1]), caller, at)
							}
						}
					}
				}
			case lexer.TokenCodeBlock:
				scan(lexer.NewLexer(t.Text[1:max(1, len(t.Text)-1)]).Tokenize(), -1, at)
			}
		}
	}
	type deferredBag struct {
		sqls    []string
		regions []regionBody
		fetched []inlineBlockBody
	}
	collectDeferred := func(slice []lexer.Token, base int, seen *map[int]bool, out *deferredBag) {
		for j, tok := range slice {
			if inline(tokenToRange(tok).Start) {
				continue
			}
			if tok.Type == lexer.TokenString && strings.Contains(tok.Text, "?") {
				if s, ok := closedStringContent(tok); ok && strings.Count(s, "?") > 1 {
					out.sqls = append(out.sqls, s)
				}
				if !(*seen)[base+j] {
					if joined, count := joinedLiteralChain(r.tokens, base+j, seen); count > 1 && strings.Count(joined, "?") > 1 {
						out.sqls = append(out.sqls, joined)
					}
				}
			}
			if tok.Type == lexer.TokenIdentifier && !memberAt(slice, j) && !IsDotGluedName(slice, j) {
				lower := strings.ToLower(tok.Text)
				if lower == "getinlinecode" || lower == "getregion" || lower == "getregionex" {
					if open := nextSignificantToken(slice, j+1); open >= 0 && slice[open].Text == "(" {
						parts := callArguments(slice, open)
						want := ""
						if len(parts) > 0 {
							if name, ok := oneString(parts[0]); ok {
								want = strings.ToLower(name)
							}
						}
						if lower == "getinlinecode" {
							for _, blk := range blocks {
								if want == "" || blk.name == want {
									out.fetched = append(out.fetched, blk)
								}
							}
						} else {
							for _, reg := range regions {
								if want == "" || reg.name == want {
									out.regions = append(out.regions, reg)
								}
							}
						}
					}
				}
			}
		}
	}
	var topSQL []string
	var topRegions []regionBody
	var topFetched []inlineBlockBody
	var topSeenChain map[int]bool
	procDeferred := map[int]deferredBag{}
	procByStart := make(map[int]*parser.ProcedureInfo, len(r.procedures))
	for i := range r.procedures {
		procByStart[r.procedures[i].StartLine] = &r.procedures[i]
	}
	var proc *parser.ProcedureInfo
	type passedProc struct {
		start int
		line  int
	}
	var passedProcs []passedProc
	start := 0
	flush := func(end int) {
		if start >= end {
			return
		}
		if proc != nil {
			slice := r.tokens[start:end]
			scan(slice, proc.StartLine, 0)
			bag := procDeferred[proc.StartLine]
			collectDeferred(slice, start, &topSeenChain, &bag)
			if len(bag.sqls) > 0 || len(bag.regions) > 0 || len(bag.fetched) > 0 {
				procDeferred[proc.StartLine] = bag
			}
			if RunsPassedCode(slice) {
				callLine := proc.EndLine
				for _, tok := range slice {
					if tok.Type == lexer.TokenIdentifier {
						switch strings.ToLower(tok.Text) {
						case "sqlexecute", "execudf", "eval", "limstype", "lcase":
							if tok.Line < callLine {
								callLine = tok.Line
							}
						}
					}
				}
				passedProcs = append(passedProcs, passedProc{start: proc.StartLine, line: callLine})
			}
		} else {
			slice := r.tokens[start:end]
			scan(slice, topLevelCaller, 0)
			var bag deferredBag
			collectDeferred(slice, start, &topSeenChain, &bag)
			topSQL = append(topSQL, bag.sqls...)
			topRegions = append(topRegions, bag.regions...)
			topFetched = append(topFetched, bag.fetched...)
		}
	}
	for i, t := range r.tokens {
		if proc != nil && t.Line >= proc.StartLine && t.Line <= proc.EndLine {
			continue
		}
		nextProc := parser.FindProcedureAtLine(r.procedures, t.Line)
		if proc == nil && nextProc == nil {
			continue
		}
		flush(i)
		proc, start = nextProc, i
	}
	flush(len(r.tokens))
	if len(passedProcs) > 0 && (len(topSQL) > 0 || len(topRegions) > 0 || len(topFetched) > 0) {
		for _, pp := range passedProcs {
			for _, sqlText := range topSQL {
				scanRawSQL(sqlText, pp.start, pp.line)
			}
			for _, reg := range topRegions {
				scanRawSQL(reg.text, pp.start, pp.line)
			}
			for _, blk := range topFetched {
				scanInlineBody(blk.body, pp.start, pp.line)
				var sb strings.Builder
				for _, u := range blk.body {
					sb.WriteString(u.Text)
				}
				scanRawSQL(sb.String(), pp.start, pp.line)
			}
		}
	}
	for p := range callsAny {
		g.callsAny = append(g.callsAny, p)
	}
	if len(passedProcs) > 0 && len(procDeferred) > 0 {
		// Pre-probe each deferred bag once: a SQL string or inline block that
		// names no procedure and makes no dynamic call can never add a call
		// graph edge, so skip it instead of running O(P^2) reachability walks.
		type activeDeferred struct {
			start int
			info  *parser.ProcedureInfo
			eff   deferredEffect
		}
		var active []activeDeferred
		for prodStart, prod := range procDeferred {
			prodInfo := procByStart[prodStart]
			if prodInfo == nil {
				continue
			}
			var eff deferredEffect
			probing = &eff
			for _, sqlText := range prod.sqls {
				scanRawSQL(sqlText, prodStart, 1)
			}
			for _, reg := range prod.regions {
				scanRawSQL(reg.text, prodStart, 1)
			}
			for _, blk := range prod.fetched {
				scanInlineBody(blk.body, prodStart, 1)
				var sb strings.Builder
				for _, u := range blk.body {
					sb.WriteString(u.Text)
				}
				scanRawSQL(sb.String(), prodStart, 1)
			}
			probing = nil
			if len(eff.directCallees) == 0 && len(eff.blockCallees) == 0 && !eff.doesCallAny && !eff.blockCallsAny {
				continue
			}
			active = append(active, activeDeferred{start: prodStart, info: prodInfo, eff: eff})
		}
		if len(active) > 0 {
			never := func(int) bool { return false }
			cachedGen := -1
			aboveProdCache := make(map[int]map[int]bool, len(active))
			for _, pp := range passedProcs {
				ppInfo := procByStart[pp.start]
				if ppInfo == nil {
					continue
				}
				abovePP := g.reaching(map[int]*parser.ProcedureInfo{pp.start: ppInfo}, never)
				for _, act := range active {
					if act.start == pp.start {
						continue
					}
					if cachedGen != edgeGen {
						clear(aboveProdCache)
						cachedGen = edgeGen
					}
					aboveProd, ok := aboveProdCache[act.start]
					if !ok {
						aboveProd = g.reaching(map[int]*parser.ProcedureInfo{act.start: act.info}, never)
						aboveProdCache[act.start] = aboveProd
					}
					joined := aboveProd[pp.start] || abovePP[act.start]
					if !joined {
						for c := range abovePP {
							if aboveProd[c] {
								joined = true
								break
							}
						}
					}
					if !joined {
						continue
					}
					for _, callee := range act.eff.directCallees {
						call(pp.start, callee, pp.line)
					}
					for _, callee := range act.eff.blockCallees {
						call(-1, callee, pp.line)
					}
					if act.eff.doesCallAny {
						callAny(pp.start, pp.line)
					}
					if act.eff.blockCallsAny {
						callAny(-1, pp.line)
					}
				}
			}
			g.callsAny = g.callsAny[:0]
			for p := range callsAny {
				g.callsAny = append(g.callsAny, p)
			}
		}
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
	hasDeferredUnkept := false
	hasDeferredStored := false
	for _, o := range r.matches {
		if _, captured := o.blockParams[lower]; captured && symbolFamily(o.role) == familyVariable {
			return true
		}
		if o.binding == 0 && o.deferred && !o.kept && symbolFamily(o.role) == familyVariable {
			hasDeferredUnkept = true
			if o.stored {
				hasDeferredStored = true
			}
		}
	}
	holders := map[int]*parser.ProcedureInfo{}      // procedures that have newName of their own
	blockHolders := map[int]*parser.ProcedureInfo{} // procedures with a code-block parameter named newName
	for _, o := range r.all {
		if o.inInline || o.lower != lower {
			continue
		}
		at, col := o.Range.Start.Line+1, o.Range.Start.Character+1
		proc := findProcAtPos(r.spans, r.procedures, at, col)
		if o.binding != 0 {
			// A code block's parameter: the block's own while it runs,
			// and one written outside every procedure may run under any.
			if symbolFamily(o.role) == familyVariable {
				if proc == nil {
					proc = &parser.ProcedureInfo{StartLine: -1}
				}
				blockHolders[proc.StartLine] = proc
				if r.scope == nil {
					holders[proc.StartLine] = proc
				}
			}
			continue
		}
		if r.scopeSpan != nil {
			if !procSpanContains(*r.scopeSpan, at, col) {
				continue
			}
		} else if r.scope != nil {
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
	if symbolFamily(r.matches[0].role) == familyVariable {
		for _, d := range sqlBlockParamDecls(r.tokens) {
			if d.lower != lower {
				continue
			}
			proc := findProcAtPos(r.spans, r.procedures, d.pos.Line+1, d.pos.Character+1)
			if proc == nil {
				proc = &parser.ProcedureInfo{StartLine: -1}
			}
			blockHolders[proc.StartLine] = proc
			if r.scope == nil {
				holders[proc.StartLine] = proc
			}
		}
		if fetches := inlineFetches(r.tokens); len(fetches) > 0 {
			for _, blk := range allInlineBlocks(r.tokens) {
				if !BlockParameter(blk.body, lower) {
					continue
				}
				for _, f := range fetches {
					if f.block != "" && f.block != blk.name {
						continue
					}
					var proc *parser.ProcedureInfo
					if f.at >= 0 && f.at < len(r.tokens) {
						proc = findProcAtPos(r.spans, r.procedures, r.tokens[f.at].Line, r.tokens[f.at].Column)
					}
					if proc == nil {
						proc = &parser.ProcedureInfo{StartLine: -1}
					}
					blockHolders[proc.StartLine] = proc
					if r.scope == nil {
						holders[proc.StartLine] = proc
					}
				}
			}
		}
	}
	if hasDeferredUnkept && len(blockHolders) > 0 {
		if blockHolders[-1] != nil || hasDeferredStored {
			return true
		}
		if r.scope != nil {
			if blockHolders[r.scope.StartLine] != nil {
				return true
			}
			graph := r.callGraph()
			never := func(int) bool { return false }
			if graph.reaching(blockHolders, never)[r.scope.StartLine] {
				return true
			}
			above := graph.reaching(map[int]*parser.ProcedureInfo{r.scope.StartLine: r.scope}, never)
			for start, bh := range blockHolders {
				if above[start] {
					return true
				}
				aboveO := graph.reaching(map[int]*parser.ProcedureInfo{bh.StartLine: bh}, never)
				for c := range above {
					if aboveO[c] {
						return true
					}
				}
			}
		} else if b := r.sides(); b != nil {
			if b.freeAnywhere[1] {
				return true
			}
			for start := range blockHolders {
				if b.freeIn[1][start] != nil {
					return true
				}
			}
			if len(b.deferredIn[1]) > 0 {
				graph := r.callGraph()
				never := func(int) bool { return false }
				for _, p := range b.deferredIn[1] {
					if b.storedIn[p.StartLine] {
						return true
					}
					above := graph.reaching(map[int]*parser.ProcedureInfo{p.StartLine: p}, never)
					for _, bh := range blockHolders {
						aboveO := graph.reaching(map[int]*parser.ProcedureInfo{bh.StartLine: bh}, never)
						joined := aboveO[p.StartLine] || above[bh.StartLine]
						for c := range above {
							joined = joined || aboveO[c]
						}
						if joined {
							return true
						}
					}
				}
			}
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
		if o.inInline || o.lower != lower || o.binding != 0 || symbolFamily(o.role) != familyVariable {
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
	var graph *callGraph
	if len(passed) > 0 {
		graph = r.callGraph()
		abovePassed := graph.reaching(passed, never)
		if abovePassed[r.scope.StartLine] {
			return true
		}
		above := graph.reaching(map[int]*parser.ProcedureInfo{r.scope.StartLine: r.scope}, never)
		for start := range passed {
			if above[start] {
				return true
			}
		}
		for c := range above {
			if abovePassed[c] {
				return true
			}
		}
	}
	if len(free) == 0 {
		return false
	}
	if graph == nil {
		graph = r.callGraph()
	}
	return graph.reaching(free, never)[r.scope.StartLine]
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
	tokens := lexShared(text)
	if cursorInText(tokens, line, column) || cursorOnMember(text, line, column) || wordInKeywordOrOperatorToken(tokens, text, line, column) {
		return false
	}
	return classFieldAt(tokens, text, line, column, procedures, variables)
}

// classFieldAt reports whether the name at the cursor resolves to a name
// a class file declares outside every procedure: one of its fields. A
// parameter or local of the same name is a symbol of its own and is not.
func classFieldAt(tokens []lexer.Token, text string, line, column int, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) bool {
	if !IsClassFile(tokens) {
		return false
	}
	if _, _, _, ok := dottedIdentifierAt(tokens, line, column); ok {
		return false
	}
	word := strings.ToLower(lexer.GetWordAtPosition(text, line, column))
	if word == "" {
		return false
	}
	// A code-block parameter shadows any enclosing class field of the same name.
	for _, block := range codeBlocksAt(tokens, line, column) {
		if block.HasParameter(word) {
			return false
		}
	}
	// Words inside :INCLUDE/:INHERIT paths, :LABEL, :REGION, or :PROCEDURE
	// headers are never field references (feature.references A23). Note that
	// `.sName` in `:INCLUDE Core.sName;` lexes as TokenUnknown, so check the
	// enclosing statement keyword as well as identifier roles.
	if onModulePathStatement(tokens, line, column) {
		return false
	}
	if role, ok := cursorTokenRole(tokens, line, column); ok {
		switch role {
		case parser.RoleModulePath, parser.RoleLabelName, parser.RoleBlockName, parser.RoleProcedureName:
			return false
		}
	}
	decl, found := declarationPosition(tokens, text, line, column, procedures, variables)
	if !found {
		return false
	}
	for _, v := range variables {
		if v.Scope == parser.ScopeParameter || v.Scope == parser.ScopePublic || parser.FindProcedureAtLine(procedures, v.Line) != nil {
			continue
		}
		if v.Line == decl.Line+1 && strings.ToLower(v.Name) == word {
			return true
		}
	}
	return false
}

func onModulePathStatement(tokens []lexer.Token, line, column int) bool {
	// Find the token under (line, column) and walk back to its statement opener.
	cur := -1
	for i, tok := range tokens {
		if tok.Line == line && column >= tok.Column && column <= tok.Column+tok.RuneLen() &&
			tok.Type != lexer.TokenWhitespace && tok.Type != lexer.TokenComment {
			cur = i
			break
		}
	}
	if cur < 0 {
		return false
	}
	for i := cur; i >= 0; i-- {
		t := tokens[i]
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			return false
		}
		if t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") {
			kw := strings.ToUpper(t.Text)
			return kw == ":INCLUDE" || kw == ":INHERIT" || kw == ":LABEL" || kw == ":REGION" || kw == ":BEGININLINECODE"
		}
	}
	return false
}

func cursorTokenRole(tokens []lexer.Token, line, column int) (parser.IdentifierRole, bool) {
	roles := parser.IdentifierRoles(tokens)
	for i, tok := range tokens {
		if tok.Line != line {
			continue
		}
		if tok.Type == lexer.TokenIdentifier && column >= tok.Column && column <= tok.Column+tok.RuneLen() && i < len(roles) {
			return roles[i], true
		}
	}
	return parser.RoleUnclassified, false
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
	if (BuildsText(r.tokens) || RunsPassedCode(r.tokens)) && r.fetchedInlineMayName(lower) {
		return true
	}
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
