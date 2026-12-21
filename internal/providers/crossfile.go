// Cross-file resolution contract. Providers stay pure: they extract targets
// and render results, while the server implements WorkspaceResolver on top
// of its workspace index (providers must never import the server package).
// Normative behavior: catalog/features/cross_file_resolution.md.
package providers

import (
	"regexp"
	"slices"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// ResolvedTargetKind classifies what a cross-file resolution landed on.
type ResolvedTargetKind int

const (
	// ResolvedScriptEntry is a script's entry point — the target of a
	// 2-part ExecFunction("Category.Script") call or an :INCLUDE.
	ResolvedScriptEntry ResolvedTargetKind = iota
	// ResolvedProcedure is a named procedure inside a target script.
	ResolvedProcedure
)

// ResolvedTarget is one candidate location for a cross-file target.
type ResolvedTarget struct {
	URI string
	// Range is where the target stands in its file, in characters: the
	// name of a procedure, or the start of a script's entry line.
	Range Range
	Kind  ResolvedTargetKind
}

// WorkspaceResolver resolves dispatch and include targets across the
// workspace. Implementations must be nil-input-safe and return candidates
// in normative order (anchored-layout matches first, then
// path-lexicographic), capped per the catalog entry.
type WorkspaceResolver interface {
	// ResolveDispatch resolves a dotted DoProc/ExecFunction target string
	// ("Cat.Script", "Cat.Script.Proc", "Script.Proc", ...). Bare 1-part
	// targets are the caller's same-file concern and return nil here.
	ResolveDispatch(target string) []ResolvedTarget
	// ResolveInclude resolves an :INCLUDE target ("Name" or "Cat.Script",
	// already unquoted) to candidate files.
	ResolveInclude(target string) []ResolvedTarget
	// ResolveDataSource resolves a RunDS target ("Cat.Name" or bare
	// "Name") to candidate data-source files — and only data-source
	// files (spec feature.cross_file_resolution/A15-A17).
	ResolveDataSource(target string) []ResolvedTarget
}

// DispatchTarget is a DoProc/ExecFunction string target under the cursor.
type DispatchTarget struct {
	Raw      string
	Parts    []string
	IsDoProc bool
	Range    Range
}

// CallSiteKind classifies a whole-file call-site extraction.
type CallSiteKind int

const (
	// CallDispatch is a DoProc/ExecFunction first-argument string target.
	CallDispatch CallSiteKind = iota
	// CallDataSource is a RunDS first-argument string target.
	CallDataSource
	// CallInclude is an :INCLUDE path.
	CallInclude
)

// CallSite is one call site found by ExtractCallSites. Range covers the
// string CONTENT (or include path) — quotes excluded — 0-based.
type CallSite struct {
	Kind     CallSiteKind
	Raw      string
	IsDoProc bool // dispatch sites only: DoProc vs ExecFunction
	Range    Range
}

// ExtractCallSites walks the token stream and returns every dispatch
// (DoProc/ExecFunction), RunDS, and :INCLUDE call site in the file, in
// order of appearance (issue #125). The token walk is the forward form of
// isDispatchTargetMatch's walk-back: function identifier → optional
// whitespace/comments → '(' → optional whitespace/comments → the target
// (targetLiteral). It handles multi-line calls the old line regex missed.
// The calls inside a code block are in it too.
func ExtractCallSites(tokens []lexer.Token) []CallSite {
	var sites []CallSite
	for i, token := range tokens {
		switch token.Type {
		case lexer.TokenCodeBlock:
			if block := readCodeBlock(token); block != nil {
				sites = append(sites, ExtractCallSites(block.body())...)
			}
		case lexer.TokenKeyword:
			if !strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "INCLUDE") {
				continue
			}
			if target, pathLine, startCol, endCol := includePathAfter(tokens, i); target != "" {
				sites = append(sites, CallSite{
					Kind: CallInclude,
					Raw:  target,
					Range: Range{
						Start: Position{Line: pathLine - 1, Character: startCol},
						End:   Position{Line: pathLine - 1, Character: endCol},
					},
				})
			}
		case lexer.TokenIdentifier:
			name := strings.ToLower(token.Text)
			var kind CallSiteKind
			switch name {
			case "doproc", "execfunction":
				kind = CallDispatch
			case "runds":
				kind = CallDataSource
			default:
				continue
			}
			parenIdx := nextSignificantTokenIndex(tokens, i+1)
			if parenIdx < 0 || tokens[parenIdx].Type != lexer.TokenPunctuation || tokens[parenIdx].Text != "(" {
				continue
			}
			strIdx := nextSignificantTokenIndex(tokens, parenIdx+1)
			if strIdx < 0 {
				continue
			}
			content, ok := targetLiteral(tokens, strIdx)
			if !ok {
				continue
			}
			str := tokens[strIdx]
			// Columns are rune-based (the lexer walks runes), so the end
			// column must add the content's RUNE length — byte length
			// skews every downstream last-segment edit as soon as the
			// target contains a multi-byte character (v0.14.0 review F2).
			sites = append(sites, CallSite{
				Kind:     kind,
				Raw:      content,
				IsDoProc: name == "doproc",
				Range: Range{
					Start: Position{Line: str.Line - 1, Character: str.Column},
					End:   Position{Line: str.Line - 1, Character: str.Column + utf8.RuneCountInString(content)},
				},
			})
		}
	}
	return sites
}

// targetLiteral returns the name the token at idx gives a call, when the
// server can read one from it: a string literal that is the whole argument.
//
// The three kinds of string are one kind of value, and the runner calls
// what `DoProc([Name])` names as it calls `DoProc("Name")`. An empty
// string, one that is never closed and one that runs over a line name
// nothing.
//
// The literal has to stand alone, with the argument's `,` or the call's
// `)` after it. In `DoProc("Add" + sSuffix)` the literal is a piece of the
// name: followed, it lands on a procedure Add the call never reaches, and
// renamed with that procedure it changes which one the call does reach.
func targetLiteral(tokens []lexer.Token, idx int) (content string, ok bool) {
	str := tokens[idx]
	if str.Type != lexer.TokenString || str.Unterminated || len(str.Text) < 3 || strings.Contains(str.Text, "\n") {
		return "", false
	}
	closer := str.Text[0]
	switch closer {
	case '"', '\'':
	case '[':
		closer = ']'
	default:
		return "", false
	}
	if str.Text[len(str.Text)-1] != closer {
		return "", false
	}
	next := nextSignificantTokenIndex(tokens, idx+1)
	if next < 0 || tokens[next].Type != lexer.TokenPunctuation || (tokens[next].Text != "," && tokens[next].Text != ")") {
		return "", false
	}
	return str.Text[1 : len(str.Text)-1], true
}

// dispatchTargetFromSite converts an extracted call site to the cursor-side
// DispatchTarget shape.
func dispatchTargetFromSite(site CallSite) *DispatchTarget {
	return &DispatchTarget{
		Raw:      site.Raw,
		Parts:    strings.Split(site.Raw, "."),
		IsDoProc: site.IsDoProc,
		Range:    site.Range,
	}
}

// callSiteAt returns the call site of the wanted kind whose target range
// contains the (1-based) cursor position, or nil.
func callSiteAt(tokens []lexer.Token, line, column int, kind CallSiteKind) *CallSite {
	for _, site := range ExtractCallSites(tokens) {
		if site.Kind != kind || site.Range.Start.Line != line-1 {
			continue
		}
		if column-1 >= site.Range.Start.Character && column-1 <= site.Range.End.Character {
			s := site
			return &s
		}
	}
	return nil
}

// DispatchTargetAt returns the dispatch target whose string literal contains
// the cursor position (1-based line/column), or nil. Token-walk based via
// ExtractCallSites (issue #125), so multi-line calls resolve; a target built
// by concatenation is none (targetLiteral).
func DispatchTargetAt(tokens []lexer.Token, line, column int) *DispatchTarget {
	if site := callSiteAt(tokens, line, column, CallDispatch); site != nil {
		return dispatchTargetFromSite(*site)
	}
	return nil
}

// DataSourceTargetAt returns the RunDS target whose string literal contains
// the cursor position (1-based line/column), or nil.
func DataSourceTargetAt(tokens []lexer.Token, line, column int) *DispatchTarget {
	if site := callSiteAt(tokens, line, column, CallDataSource); site != nil {
		return dispatchTargetFromSite(*site)
	}
	return nil
}

// IncludeTarget is an :INCLUDE path under the cursor.
type IncludeTarget struct {
	Raw   string // joined dotted name, quotes stripped
	Range Range
}

// IncludeTargetAt returns the :INCLUDE target when the cursor sits on the
// include statement (keyword or path), or nil. Include paths lex as
// identifier and unknown-token chunks (issue #56: pieces like ".B." or a
// glued ".D;"), or as a quoted string; the pieces are joined and the
// trailing ';' stripped.
func IncludeTargetAt(tokens []lexer.Token, line, column int) *IncludeTarget {
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword ||
			!strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "INCLUDE") {
			continue
		}
		target, pathLine, startCol, endCol := includePathAfter(tokens, i)
		if token.Line != line && pathLine != line {
			continue
		}
		if target == "" {
			return nil
		}

		// Cursor must sit on the include statement: keyword through path,
		// or on the path's own line when it stands below the keyword.
		from, to := token.Column-1, endCol
		switch {
		case pathLine != token.Line && line == token.Line:
			to = token.Column - 1 + utf8.RuneCountInString(token.Text)
		case pathLine != token.Line:
			from = startCol
		}
		if column-1 < from || column-1 > to {
			return nil
		}
		// A word of a comment in the statement is prose (A19 of
		// definition), not the path.
		for _, c := range tokens[i+1:] {
			if c.Line > line {
				break
			}
			if r := tokenToRange(c); c.Type == lexer.TokenComment &&
				positionBefore(r.Start, Position{Line: line - 1, Character: column}) &&
				positionBefore(Position{Line: line - 1, Character: column - 1}, r.End) {
				return nil
			}
		}

		return &IncludeTarget{
			Raw: target,
			Range: Range{
				Start: Position{Line: pathLine - 1, Character: startCol},
				End:   Position{Line: pathLine - 1, Character: endCol},
			},
		}
	}
	return nil
}

// includePathAfter joins the include path following the :INCLUDE (or
// :INHERIT) keyword at token index i, returning the unquoted dotted target,
// the 1-based line it stands on and its 0-based column span. Empty target
// means no path was found. The path may follow the keyword after line
// breaks and comments, as SSL reads it (`:INCLUDE` then `Core.Consts;` on
// the next line runs in the SSL runner); it does not run over lines
// itself.
func includePathAfter(tokens []lexer.Token, i int) (string, int, int, int) {
	line := tokens[i].Line
	var raw strings.Builder
	startCol, endCol := -1, -1
	done := false
	for j := i + 1; j < len(tokens) && !done; j++ {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment && raw.Len() == 0 {
			if raw.Len() > 0 {
				break // whitespace after the path ends it
			}
			continue
		}
		if raw.Len() == 0 {
			line = t.Line
		} else if t.Line != line {
			break
		}
		switch t.Type {
		case lexer.TokenPunctuation:
			if t.Text == ";" {
				done = true
				continue
			}
			if t.Text != "." {
				done = true
				continue
			}
			raw.WriteString(t.Text)
		case lexer.TokenIdentifier, lexer.TokenUnknown, lexer.TokenNumber:
			raw.WriteString(t.Text)
		case lexer.TokenString:
			raw.WriteString(strings.Trim(t.Text, `"'`))
		default:
			done = true
			continue
		}
		if startCol < 0 {
			startCol = t.Column - 1
		}
		endCol = t.Column - 1 + utf8.RuneCountInString(t.Text)
	}

	target := strings.TrimSuffix(strings.TrimSpace(raw.String()), ";")
	if startCol < 0 {
		return "", line, -1, -1
	}
	return target, line, startCol, endCol
}

// ExtractIncludeTargets returns every :INCLUDE target in the token stream,
// in order of appearance (unquoted, dotted form preserved). Used by the
// workspace index and the include-aware diagnostics closure
// (spec feature.cross_file_resolution/A18-A19).
func ExtractIncludeTargets(tokens []lexer.Token) []string {
	var targets []string
	// Only an :INCLUDE outside every procedure, block, region and
	// inline-code body joins a script: the SSL runner answers "Invalid
	// method" for a procedure one in an :IF .T., a :WHILE, a procedure or
	// an inline body brings in, and compiles a script that defines it too.
	depth := 0
	inline := false // in an inline-code body, text up to its closer
	for i, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}
		if inline {
			if strings.EqualFold(token.Text, ":ENDINLINECODE") {
				inline, depth = false, max(depth-1, 0)
			}
			continue
		}
		inline = strings.EqualFold(token.Text, ":BEGININLINECODE")
		switch strings.ToUpper(token.Text) {
		case ":PROCEDURE":
			depth = 1
		case ":ENDPROC":
			depth = 0
		case ":IF", ":WHILE", ":FOR", ":BEGINCASE", ":TRY", ":REGION", ":BEGININLINECODE":
			depth++
		case ":ENDIF", ":ENDWHILE", ":NEXT", ":ENDCASE", ":ENDTRY", ":ENDREGION", ":ENDINLINECODE":
			depth = max(depth-1, 0)
		}
		if depth > 0 || !strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "INCLUDE") {
			continue
		}
		if target, _, _, _ := includePathAfter(tokens, i); target != "" {
			targets = append(targets, target)
		}
	}
	return targets
}

// FindDefinitionCrossFile is the definition entry point with cross-file
// resolution (catalog: feature.definition A8-A12). Dotted dispatch targets
// and :INCLUDE paths resolve through the workspace resolver; 1-part
// dispatch targets keep same-file semantics; everything else falls through
// to the word-based FindDefinition. A nil resolver disables the
// cross-file paths.
func FindDefinitionCrossFile(text string, tokens []lexer.Token, line, column int, uri string,
	procedures []parser.ProcedureInfo, variables []parser.VariableInfo,
	resolver WorkspaceResolver) []Location {

	if dt := DispatchTargetAt(tokens, line, column); dt != nil {
		if len(dt.Parts) == 1 {
			// Same-script semantics (feature.definition A6/A7); a one-part
			// ExecFunction name is a script's, not a procedure's.
			if !dt.IsDoProc {
				return nil
			}
			if loc := procedureLocation(tokens, dt.Parts[0], uri, procedures); loc != nil {
				return []Location{*loc}
			}
			return nil
		}
		if resolver == nil {
			return nil
		}
		return resolvedToLocations(resolver.ResolveDispatch(dt.Raw))
	}

	if dst := DataSourceTargetAt(tokens, line, column); dst != nil {
		// RunDS targets resolve even as 1-part names — a data source is
		// always a separate file (feature.definition A13).
		if resolver == nil {
			return nil
		}
		return resolvedToLocations(resolver.ResolveDataSource(dst.Raw))
	}

	if it := IncludeTargetAt(tokens, line, column); it != nil {
		if resolver == nil {
			return nil
		}
		return resolvedToLocations(resolver.ResolveInclude(it.Raw))
	}

	// Member access on a shape-inferred UDObject receiver navigates to the
	// property's definition (feature.definition A14); a shaped receiver
	// whose shape lacks the member is null, never a fallback to an
	// unrelated same-named symbol (A15). Unshaped receivers fall through.
	// A receiver holding a built-in class instance (`oMail := Email{}`) is
	// never a UDObject, even when `oMail:Subject := …` would give it an
	// augmentation shape: its members are the class's, not definitions in
	// this file (D10, issue #255).
	around, block := tokensAround(tokens, line, column)
	if recv, member, ok := MemberAccessAt(around, line, column); ok && !block.HasParameter(recv) {
		receivers := InferReceivers(tokens, procedures, variables, false)
		shape, shaped := receivers.ShapeAt(recv, line)
		if shaped && receivers.TypeAt(recv, line) == "" {
			if prop := FindShapeProperty(shape, member); prop != nil && prop.Line > 0 {
				return []Location{{
					URI: uri,
					Range: Range{
						Start: Position{Line: prop.Line - 1, Character: prop.Column - 1},
						End:   Position{Line: prop.Line - 1, Character: prop.Column - 1 + utf8.RuneCountInString(prop.Name)},
					},
				}}
			}
			return nil
		}
	}

	if loc := FindDefinition(text, line, column, uri, procedures, variables); loc != nil {
		return []Location{*loc}
	}
	return nil
}

func resolvedToLocations(targets []ResolvedTarget) []Location {
	if len(targets) == 0 {
		return nil
	}
	locations := make([]Location, 0, len(targets))
	for _, t := range targets {
		locations = append(locations, Location{URI: t.URI, Range: t.Range})
	}
	return locations
}

// LooseTarget is what a DoProc, ExecFunction or RunDS whose target is not
// one string may run, as far as the text tells: a target its strings make
// whole (`"B.Lib." + "Get"`, `("B.Lib.Get")`, `IIf(b, "B.A", "B.C")`), or
// the start every target it makes has (`"B.Lib." + sProc`, Prefix). One
// made in a string ExecUdf runs counts too. A target with no string first
// (`sTarget`) is not followed. Rename follows these to what they may run;
// nothing edits them.
type LooseTarget struct {
	Kind   CallSiteKind
	Name   string
	Prefix bool
	// IsDoProc: a DoProc's target. A one-part ExecFunction name is a
	// script's, never a procedure's.
	IsDoProc bool
	Line     int // 0-based
	// Anywhere: written in code that runs where it is run, not where it
	// stands: a code block, or a region body or string a file runs with
	// ExecUdf or LCase of code it does not spell out.
	Anywhere bool
}

// ExtractLooseTargets returns the file's loose targets (LooseTarget).
// When the file runs code it does not spell out (`ExecUdf(GetRegion(…))`,
// `ExecUdf(sCode)`), the calls written in its region bodies and strings
// may be made too: they are among them, Anywhere. So are the calls in the
// `?...?` spans of SQL text, which SQLExecute runs.
func ExtractLooseTargets(tokens []lexer.Token) []LooseTarget {
	out := looseTargets(tokens, false)
	add := func(text string, line int) {
		inner := lexer.NewLexer(text).Tokenize()
		for _, c := range ExtractCallSites(inner) {
			if c.Kind == CallDispatch || c.Kind == CallDataSource {
				out = append(out, LooseTarget{Kind: c.Kind, Name: c.Raw, IsDoProc: c.IsDoProc, Line: line, Anywhere: true})
			}
		}
		for _, l := range looseTargets(inner, true) {
			l.Line = line
			out = append(out, l)
		}
	}
	unspelled := runsUnspelledCode(tokens)
	eachCodeText(tokens, func(t lexer.Token) {
		text := t.Text
		if t.Type == lexer.TokenString {
			if s, ok := stringContent(t); ok {
				text = s
			}
		}
		if !strings.Contains(text, "(") {
			return
		}
		if unspelled {
			add(text, t.Line-1)
			return
		}
		// SQLExecute runs a `?...?` span that is a call through ExecUdf,
		// where it runs (the SSL runner: `?ExecFunction('Core.R')?`).
		if strings.Count(text, "?") < 2 {
			return
		}
		for _, m := range sqlMarkers(text, true) {
			if span := text[m.start+1 : m.end-1]; strings.Contains(span, "(") {
				add(span, t.Line-1)
			}
		}
	})
	return out
}

// runsUnspelledCode reports whether tokens run code with ExecUdf or
// LCase from anything but a string written there.
func runsUnspelledCode(tokens []lexer.Token) bool {
	for i, t := range tokens {
		if t.Type == lexer.TokenCodeBlock {
			if block := readCodeBlock(t); block != nil && runsUnspelledCode(block.body()) {
				return true
			}
			continue
		}
		if t.Type != lexer.TokenIdentifier || !strings.EqualFold(t.Text, "ExecUdf") && !strings.EqualFold(t.Text, "LCase") {
			continue
		}
		open := nextSignificantTokenIndex(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		args := callArguments(tokens, open)
		if strings.EqualFold(t.Text, "LCase") && len(args) > 1 {
			args = args[1:]
		} else if len(args) > 1 {
			args = args[:1]
		}
		for _, a := range args {
			if len(a) != 1 || a[0].Type != lexer.TokenString {
				return true
			}
		}
	}
	return false
}

// eachCodeText calls each with every region body and string of tokens,
// those in code blocks included.
func eachCodeText(tokens []lexer.Token, each func(lexer.Token)) {
	for _, t := range tokens {
		switch t.Type {
		case lexer.TokenRegionBody, lexer.TokenString:
			each(t)
		case lexer.TokenCodeBlock:
			if block := readCodeBlock(t); block != nil {
				eachCodeText(block.body(), each)
			}
		}
	}
}

// looseTargets is ExtractLooseTargets without the region bodies and
// strings; anywhere marks every target so.
func looseTargets(tokens []lexer.Token, anywhere bool) []LooseTarget {
	var out []LooseTarget
	var held func([]lexer.Token) []foldedTarget
	for i, token := range tokens {
		if token.Type == lexer.TokenCodeBlock {
			if block := readCodeBlock(token); block != nil {
				out = append(out, looseTargets(block.body(), true)...)
			}
			continue
		}
		if token.Type != lexer.TokenIdentifier {
			continue
		}
		var kind CallSiteKind
		switch strings.ToLower(token.Text) {
		case "doproc", "execfunction":
			kind = CallDispatch
		case "createudobject":
			// A class named by more than one string, or held: run as
			// the script of that name is (its Constructor among it).
			kind = CallDispatch
		case "runds":
			kind = CallDataSource
		case "execudf", "lcase", "limstype":
			kind = -1
		default:
			continue
		}
		open := nextSignificantTokenIndex(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		arg := argumentTokens(tokens, open+1)
		if len(arg) == 0 {
			continue
		}
		line := arg[0].Line - 1
		if kind < 0 {
			// The calls a code string makes are made here: ExecUdf's and
			// LimsType's, and either of LCase's two branches.
			codes := [][]lexer.Token{arg}
			if strings.EqualFold(token.Text, "LCase") {
				codes = nil
				if parts := callArguments(tokens, open); len(parts) > 1 {
					codes = parts[1:]
				}
			}
			for _, c := range codes {
				for _, l := range codeStringTargets(c, line) {
					l.Anywhere = l.Anywhere || anywhere
					out = append(out, l)
				}
			}
			continue
		}
		if s := nextSignificantTokenIndex(tokens, open+1); s >= 0 {
			// A class's literal is a class site of its own only outside
			// code blocks and code text (ExtractClassSites).
			if _, plain := targetLiteral(tokens, s); plain && (!anywhere || !strings.EqualFold(token.Text, "CreateUdObject")) {
				continue // a call site of its own (ExtractCallSites)
			}
		}
		folded := foldTarget(arg)
		if len(folded) == 0 {
			// Text worked on by a call (`Lower("A.B.P")`, `{"A.B.P"}[1]`)
			// may be any string in it, and a variable in it (`sP`,
			// `AllTrim(aP[1])`) any text the file gives it (the SSL
			// runner: App.Lib.Get reads the caller's variables then).
			folded = stringTargets(arg)
			if held == nil {
				held = heldTargets(tokens)
			}
			folded = append(folded, held(arg)...)
		}
		for _, f := range folded {
			out = append(out, LooseTarget{Kind: kind, Name: f.text, Prefix: f.prefix, IsDoProc: strings.EqualFold(token.Text, "DoProc"), Line: line, Anywhere: anywhere})
		}
	}
	return out
}

// heldTargets returns what reads the targets an argument names through
// the variables in it: each variable folds to the values the file gives
// it, to it or an element of it (`sP := "App.Lib.Get";`, `aP[1] :=
// Upper("…")`, `aP := {sP}`). One the file adds to (`sP += "Get"`, `sP :=
// sP + "Get"`) holds text each value, and each value with an addition,
// begins. A variable the file gives no value it folds (a parameter, a
// call's result) names no target: text from outside the file is not
// followed.
func heldTargets(tokens []lexer.Token) func([]lexer.Token) []foldedTarget {
	values, adds := map[string][][]lexer.Token{}, map[string][][]lexer.Token{}
	for j, t := range tokens {
		if t.Type != lexer.TokenOperator || t.Text != ":=" && t.Text != "+=" {
			continue
		}
		root := assignTarget(tokens, j)
		if root < 0 {
			continue
		}
		name := strings.ToLower(tokens[root].Text)
		var value []lexer.Token
		for _, v := range tokens[j+1:] {
			if v.Text == ";" || v.Type == lexer.TokenEOF {
				break
			}
			if v.Type != lexer.TokenWhitespace && v.Type != lexer.TokenComment {
				value = append(value, v)
			}
		}
		switch {
		case t.Text == "+=":
			adds[name] = append(adds[name], value)
		case len(value) > 2 && value[1].Text == "+" && strings.EqualFold(value[0].Text, name):
			adds[name] = append(adds[name], value[2:])
		default:
			values[name] = append(values[name], value)
		}
	}
	kept, reading := map[string][]foldedTarget{}, map[string]bool{}
	// More than maxHeld targets is no name the file gives: the call is
	// read as one whose target is unknown (UnnamedRuns), and the values
	// times the additions are not each resolved against every script.
	var of func(name string) []foldedTarget
	of = func(name string) []foldedTarget {
		if out, ok := kept[name]; ok || reading[name] {
			return out
		}
		reading[name] = true
		var out []foldedTarget
		for _, v := range values[name] {
			out = append(out, foldWith(v, of)...)
		}
		if len(adds[name]) > 0 {
			bases := out
			out = nil
			for _, b := range bases {
				out = append(out, foldedTarget{b.text, true})
				for _, a := range adds[name] {
					for _, g := range foldWith(a, of) {
						if !b.prefix {
							out = append(out, foldedTarget{b.text + g.text, true})
						}
					}
				}
			}
		}
		if len(out) > maxHeld {
			out = nil
		}
		kept[name] = out
		return out
	}
	return func(arg []lexer.Token) []foldedTarget {
		return slices.DeleteFunc(foldWith(arg, of), func(f foldedTarget) bool { return strings.TrimSpace(f.text) == "" })
	}
}

// stringTargets reads each string of tokens as a target, trimmed of
// spaces; one with a space inside names none.
func stringTargets(tokens []lexer.Token) []foldedTarget {
	var out []foldedTarget
	for _, t := range tokens {
		if s, ok := stringContent(t); ok && strings.TrimSpace(s) != "" && !strings.ContainsAny(strings.TrimSpace(s), " \t") {
			out = append(out, foldedTarget{strings.TrimSpace(s), false})
		}
	}
	return out
}

// argumentTokens returns the significant tokens of the argument starting
// at from, up to its ',' or the call's ')'.
func argumentTokens(tokens []lexer.Token, from int) []lexer.Token {
	var out []lexer.Token
	depth := 0
	for _, t := range tokens[from:] {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		switch t.Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			if depth == 0 {
				return out
			}
			depth--
		case ",":
			if depth == 0 {
				return out
			}
		case ";":
			return nil
		}
		out = append(out, t)
	}
	return nil
}

// maxTarget is the longest target folded, and maxHeld the most targets a
// variable folds to.
const maxTarget, maxHeld = 256, 64

type foldedTarget struct {
	text   string
	prefix bool
}

// foldTarget reads the targets an argument's strings make (LooseTarget).
func foldTarget(arg []lexer.Token) []foldedTarget {
	return slices.DeleteFunc(foldWith(arg, nil), func(f foldedTarget) bool { return f.text == "" })
}

// foldWith reads the targets an argument makes, its variables read by
// vars: a string, an IIf's branches, Upper, Lower or a trim of a target,
// an element of a list or of a variable, and each join of those with `+`.
// Text the joins reach something else at is the start of a target.
func foldWith(arg []lexer.Token, vars func(string) []foldedTarget) []foldedTarget {
	if len(arg) == 0 {
		return nil
	}
	if closing := matchingClose(arg, 0); arg[0].Text == "(" && closing == len(arg)-1 {
		return foldWith(arg[1:len(arg)-1], vars)
	}
	if len(arg) > 2 && arg[0].Type == lexer.TokenIdentifier && arg[1].Text == "(" && matchingClose(arg, 1) == len(arg)-1 {
		parts := splitTopLevel(arg[2:len(arg)-1], ",")
		switch strings.ToLower(arg[0].Text) {
		case "iif":
			if len(parts) == 3 {
				return append(foldWith(parts[1], vars), foldWith(parts[2], vars)...)
			}
		case "upper", "lower", "alltrim", "ltrim", "rtrim", "trim":
			if len(parts) == 1 {
				out := foldWith(parts[0], vars)
				for i := range out {
					out[i].text = strings.TrimSpace(out[i].text)
				}
				return out
			}
		}
		return nil
	}
	operands := splitTopLevel(arg, "+")
	if len(operands) == 1 {
		switch last := len(arg) - 1; {
		case len(arg) == 1 && arg[0].Type == lexer.TokenString:
			if s, ok := stringContent(arg[0]); ok {
				return []foldedTarget{{s, false}}
			}
		case len(arg) == 1 && arg[0].Type == lexer.TokenIdentifier && vars != nil:
			return vars(strings.ToLower(arg[0].Text))
		case arg[0].Text == "{" && matchingClose(arg, 0) == last:
			var out []foldedTarget
			for _, e := range splitTopLevel(arg[1:last], ",") {
				out = append(out, foldWith(e, vars)...)
			}
			return out
		case arg[last].Text == "]":
			// An element: of what the list or variable holds.
			for k := last; k > 0; k-- {
				if arg[k].Text == "[" && matchingClose(arg, k) == last && (k == 1 && arg[0].Type == lexer.TokenIdentifier || arg[0].Text == "{" && matchingClose(arg, 0) == k-1) {
					return foldWith(arg[:k], vars)
				}
			}
		}
		return nil
	}
	accs, out := []string{""}, []foldedTarget(nil)
	for _, operand := range operands {
		f := foldWith(operand, vars)
		var next []string
		for _, a := range accs {
			for _, g := range f {
				switch {
				case len(a)+len(g.text) > maxTarget:
					// Longer than any name: `t2 := t1 + t1` doubles.
					f = nil
				case g.prefix:
					out = append(out, foldedTarget{a + g.text, true})
				default:
					next = append(next, a+g.text)
				}
			}
		}
		if len(f) == 0 || len(next) > 32 {
			for _, a := range accs {
				out = append(out, foldedTarget{a, true})
			}
			return out
		}
		accs = next
	}
	for _, a := range accs {
		out = append(out, foldedTarget{a, false})
	}
	return out
}

// matchingClose returns the index of the bracket closing the one at open
// in tokens, -1 when none does.
func matchingClose(tokens []lexer.Token, open int) int {
	depth := 0
	for k := open; k < len(tokens); k++ {
		switch tokens[k].Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			depth--
			if depth == 0 {
				return k
			}
		}
	}
	return -1
}

// splitTopLevel splits tokens at each sep outside brackets.
func splitTopLevel(tokens []lexer.Token, sep string) [][]lexer.Token {
	var out [][]lexer.Token
	depth, from := 0, 0
	for k, t := range tokens {
		switch t.Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			depth--
		case sep:
			if depth == 0 {
				out = append(out, tokens[from:k])
				from = k + 1
			}
		}
	}
	return append(out, tokens[from:])
}

// stringContent returns a closed, one-line string literal's content.
func stringContent(t lexer.Token) (string, bool) {
	if t.Type != lexer.TokenString || t.Unterminated || len(t.Text) < 2 || strings.Contains(t.Text, "\n") {
		return "", false
	}
	closer := t.Text[0]
	if closer == '[' {
		closer = ']'
	}
	if t.Text[len(t.Text)-1] != closer {
		return "", false
	}
	return t.Text[1 : len(t.Text)-1], true
}

// codeStringTargets returns the dispatch and RunDS targets a code string
// standing alone as arg makes, at line (ExtractLooseTargets).
func codeStringTargets(arg []lexer.Token, line int) []LooseTarget {
	if len(arg) != 1 {
		return nil
	}
	code, ok := stringContent(arg[0])
	if !ok {
		return nil
	}
	var out []LooseTarget
	inner := lexer.NewLexer(code).Tokenize()
	for _, c := range ExtractCallSites(inner) {
		if c.Kind == CallDispatch || c.Kind == CallDataSource {
			out = append(out, LooseTarget{Kind: c.Kind, Name: c.Raw, IsDoProc: c.IsDoProc, Line: line})
		}
	}
	for _, l := range looseTargets(inner, false) {
		l.Line = line
		out = append(out, l)
	}
	for _, c := range ExtractClassSites(inner) {
		if c.Kind == ClassCreate {
			out = append(out, LooseTarget{Kind: CallDispatch, Name: c.Raw, Line: line})
		}
	}
	return out
}

// UnnamedRuns returns the lines (0-based) of the calls in tokens that run
// code of a script this server cannot name, so that what they run is not
// followed: an ExecFunction, DoProc, RunDS or CreateUdObject whose target
// folds to no name, through what the file gives its variables
// (heldTargets), and is a variable or field the file gives text some
// other way (`AAdd(t, "App.Lib.Get")`, an alias's element, `Me:sT :=
// "App.Lib.Get"`): text from outside the file (a parameter, a call's
// result, another variable's) is not followed, as in looseTargets; code
// ExecUdf, LCase or LimsType run that calls a method or does one of these
// (a code block's method is any class's, and followed), or is built of
// pieces that say so (piecesRun); and a `?...?` span of SQL text that
// calls a method. The script run may be any one, and sees the variables
// of the code that runs it (the SSL runner).
func UnnamedRuns(tokens []lexer.Token) []int {
	var lines []int
	var held func([]lexer.Token) []foldedTarget
	var given map[string]bool
	names := func(arg []lexer.Token) bool {
		if len(foldTarget(arg)) > 0 {
			return true
		}
		if held == nil {
			held = heldTargets(tokens)
		}
		if len(held(arg)) > 0 || len(arg) == 0 || arg[0].Type != lexer.TokenIdentifier {
			return true
		}
		if given == nil {
			given = givenInFile(tokens)
		}
		name := strings.ToLower(arg[0].Text)
		if len(arg) > 2 && arg[1].Text == ":" {
			name = ":" + strings.ToLower(arg[2].Text) // a field
		}
		return !given[name]
	}
	for i := range tokens {
		if line, ok := runsUnnamed(tokens, i, false, names); ok {
			lines = append(lines, line)
		}
	}
	return lines
}

// runsUnnamed reports whether tokens[i] begins such a call (UnnamedRuns),
// in code text when inText, with its line; names reports whether a target
// folds to a name or is text from outside the file.
func runsUnnamed(tokens []lexer.Token, i int, inText bool, names func([]lexer.Token) bool) (int, bool) {
	t := tokens[i]
	in := func(inner []lexer.Token, text bool) bool {
		for k := range inner {
			if _, ok := runsUnnamed(inner, k, text, names); ok {
				return true
			}
		}
		return false
	}
	switch t.Type {
	case lexer.TokenCodeBlock:
		if b := readCodeBlock(t); b != nil && in(b.body(), inText) {
			return t.Line - 1, true
		}
		return 0, false
	case lexer.TokenString:
		// A span of SQL text SQLExecute runs is code.
		s, ok := stringContent(t)
		if !ok || strings.Count(s, "?") < 2 || !strings.Contains(s, ":") {
			return 0, false
		}
		for _, m := range scanMarkers(s, true, false) {
			if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && strings.Contains(s[m.start:m.end], ":") && in(lexer.NewLexer(s[m.start+1:m.end-1]).Tokenize(), true) {
				return t.Line - 1, true
			}
		}
		return 0, false
	case lexer.TokenIdentifier:
	default:
		return 0, false
	}
	open := nextSignificantTokenIndex(tokens, i+1)
	if open < 0 || tokens[open].Text != "(" {
		return 0, false
	}
	if memberAt(tokens, i) {
		return t.Line - 1, inText
	}
	first := nextSignificantTokenIndex(tokens, open+1)
	switch fn := strings.ToLower(t.Text); fn {
	case "execfunction", "doproc", "runds", "createudobject":
		if first < 0 {
			return 0, false
		}
		if _, plain := targetLiteral(tokens, first); !plain && !names(argumentTokens(tokens, first)) {
			return t.Line - 1, true
		}
	case "execinternal":
		return t.Line - 1, inText
	case "execudf", "limstype", "lcase":
		args := []int{0}
		if fn == "lcase" {
			args = []int{1, 2}
		}
		parts := callArguments(tokens, open)
		for _, a := range args {
			if a >= len(parts) {
				continue
			}
			code, ok := "", len(parts[a]) == 1
			if ok {
				code, ok = stringContent(parts[a][0])
			}
			if ok && in(lexer.NewLexer(code).Tokenize(), true) || !ok && piecesRun(tokens, parts[a]) {
				return t.Line - 1, true
			}
		}
	}
	return 0, false
}

// givenInFile returns, in lower case, the variables, and the fields as
// ":name", tokens give text of their own other than as one folded value:
// a value that begins with a string or a list (`t := {}`, `Me:sT :=
// "App.Lib.Get"`), what AAdd adds to one, and what SetByName gives one.
// A value that begins with another variable's text or a call's (`s :=
// aProcs[i]`, `s := sCat + "." + sName`) is text from outside the file.
func givenInFile(tokens []lexer.Token) map[string]bool {
	out := map[string]bool{}
	// A value that begins with a string or a list is the file's text; one
	// that begins with another variable's or a call's is from outside.
	holdsText := func(from int) bool {
		v := nextSignificantTokenIndex(tokens, from)
		if v < 0 {
			return false
		}
		s, ok := stringContent(tokens[v])
		return ok && strings.TrimSpace(s) != "" || tokens[v].Text == "{"
	}
	for j, t := range tokens {
		if t.Type == lexer.TokenIdentifier && (strings.EqualFold(t.Text, "SetByName") || strings.EqualFold(t.Text, "AAdd")) {
			open := nextSignificantTokenIndex(tokens, j+1)
			if open < 0 || tokens[open].Text != "(" {
				continue
			}
			s := nextSignificantTokenIndex(tokens, open+1)
			switch {
			case s < 0:
			case strings.EqualFold(t.Text, "AAdd") && tokens[s].Type == lexer.TokenIdentifier && holdsText(nextSignificantTokenIndex(tokens, s+1)+1):
				out[strings.ToLower(tokens[s].Text)] = true
			case strings.EqualFold(t.Text, "SetByName"):
				if name, ok := stringContent(tokens[s]); ok {
					out[strings.ToLower(strings.TrimSpace(name))] = true
				}
			}
			continue
		}
		if t.Type != lexer.TokenOperator || t.Text != ":=" && t.Text != "+=" && t.Text != "-=" || !holdsText(j+1) {
			continue
		}
		root := assignTarget(tokens, j)
		if root < 0 {
			continue
		}
		if prev := previousSignificantTokenIndex(tokens, j-1); prev > root && tokens[prev].Type == lexer.TokenIdentifier && memberAt(tokens, prev) {
			out[":"+strings.ToLower(tokens[prev].Text)] = true
			continue
		}
		out[strings.ToLower(tokens[root].Text)] = true
	}
	return out
}

// runsByName matches text that calls a method or runs a script by name.
var runsByName = regexp.MustCompile(`(?i)\b(execfunction|doproc|runds|createudobject|execinternal)\b|:\s*[a-z_]\w*\s*\(`)

// piecesRun reports whether code built of pieces, arg, may call a method
// or run a script by name: a string of it, of a value the file gives a
// variable in it, or a :REGION body GetRegion gives, says so
// (`"ExecFunction('App.Lib." + "Get')"`). Code
// from outside the file (a parameter, a call's result) is not followed.
func piecesRun(tokens, arg []lexer.Token) bool {
	vars := map[string]bool{}
	for _, t := range arg {
		if s, ok := stringContent(t); ok && runsByName.MatchString(s) {
			return true
		}
		if t.Type == lexer.TokenIdentifier {
			vars[strings.ToLower(t.Text)] = true
		}
	}
	// GetRegion gives a :REGION body of the file.
	if vars["getregion"] && slices.ContainsFunc(tokens, func(t lexer.Token) bool {
		return t.Type == lexer.TokenRegionBody && runsByName.MatchString(t.Text)
	}) {
		return true
	}
	for j, t := range tokens {
		if t.Type != lexer.TokenOperator || t.Text != ":=" && t.Text != "+=" {
			continue
		}
		if root := assignTarget(tokens, j); root < 0 || !vars[strings.ToLower(tokens[root].Text)] {
			continue
		}
		for _, v := range tokens[j+1:] {
			if v.Text == ";" || v.Type == lexer.TokenEOF {
				break
			}
			if s, ok := stringContent(v); ok && runsByName.MatchString(s) {
				return true
			}
		}
	}
	return false
}
