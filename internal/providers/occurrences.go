package providers

import (
	"slices"
	"strings"
	"sync"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// occurrence is one place a source text spells an identifier as a name:
// in code, in a code block, as a DoProc/ExecFunction dispatch target, or in
// a `?name?` SQL placeholder. It is what reference search, rename and
// document highlight match on. A name mentioned anywhere else (a comment,
// other string content, the payload of a :REGION, the letters of `.T.`) is
// not an occurrence.
type occurrence struct {
	Range Range
	// lower is the name in lower case: SSL identifiers ignore case.
	lower string
	role  parser.IdentifierRole
	// binding identifies the code-block parameter this occurrence belongs
	// to, 0 when it is none: in `{|nV| nV * 2}` both `nV` are the block's
	// own, whatever the enclosing script calls `nV`.
	binding int
	// blockParams are the parameter names in force here, from every
	// enclosing code block. A name changed to one of them would be captured.
	blockParams map[string]int
	// deferred marks a name read where its text runs, not where it
	// stands: a `?name?` placeholder of a string or a :REGION payload,
	// run by SQLExecute or GetRegion, or a name in a code block, run by
	// Eval wherever the block is passed.
	deferred bool
	// marker marks a name that is all of a `?...?` marker of SQL text, or
	// all of it but a sign (`?nA?`, `?-nA?`; not `?aR[nA]?`); sign is the
	// text before it, spaces trimmed (`-`).
	marker bool
	sign   string
	// kept marks a deferred name whose string or block is an argument of
	// a built-in function, which runs it there: `SQLExecute("…?sId?…")`,
	// `AScan(a, {|x| x == n})`. It is passed nowhere else.
	kept bool
	// stored marks a deferred name whose string or block is neither run
	// there nor passed or returned: kept in a variable, a field or an
	// array, it may run under any procedure.
	stored bool
	// inInline marks an occurrence inside a :BEGININLINECODE body.
	inInline bool
	// quoted marks a `?name?` that stands in a single-quoted SQL value of
	// text that is not all of a built-in's argument, or of a :REGION
	// payload: text where the quotes pair as they do in what is written
	// (sqlMarkers), a use where text joined to it later pairs them
	// otherwise.
	quoted bool
	// split marks a name of a `?name?` marker that runs across two of the
	// strings joined into SQL (`"?n" + "A?"`), which no edit of one string
	// renames.
	split bool
}

type occurrenceScanner struct {
	out            []occurrence
	nextBindings   int
	deferred       bool
	depth          int
	kept           bool
	stored         bool
	inInline       bool
	declaredDotted map[string]bool
	// chain is the `+` chain of the last string scanned, with its markers.
	chain       *sqlChain
	chainTokens *lexer.Token
	chainMarks  []sqlMarker
}

func isDottedProcedureLiteral(name string) bool {
	if !strings.Contains(name, ".") {
		return false
	}
	for _, seg := range strings.Split(name, ".") {
		if !isUserDefinedIdentifier(seg) {
			return false
		}
	}
	return true
}

// VariableLines returns the 1-based lines on which name is used or
// declared as a variable in text: placeholders (`?sKey?`) of strings and
// :REGION payloads and code-block bodies count, a code block's own
// parameter of that name does not.
func VariableLines(text, name string) []int {
	var lines []int
	lower := strings.ToLower(name)
	for _, o := range scanOccurrences(lexer.NewLexer(text).Tokenize()) {
		if !o.inInline && o.lower == lower && o.binding == 0 && symbolFamily(o.role) == familyVariable {
			lines = append(lines, o.Range.Start.Line+1)
		}
	}
	return lines
}

// UnboundNames returns, in lower case, the names the file reads where no
// variable of its own has them yet: in a procedure that neither takes the
// name as a parameter nor has run a :DECLARE or :PUBLIC of it by then (one
// inside a block binds only its own branch), or outside every procedure
// where no :DECLARE or :PUBLIC there has run by then; a :PUBLIC in a
// procedure binds no read outside it (the SSL runner: 6 before, "Variable
// [zQ] is undefined!" after renaming a read before one). A name the file
// declares :PUBLIC is marked UnboundPublic: what runs the file may read
// it once it has run (the runner: 6, a caller's read of one). Placeholders and
// code-block bodies count. Such a read takes the name from whatever runs
// the code, which may be another script. One of them that a built-in does
// not run where it stands is marked UnboundPassed, bound here or not: it
// is read where it is passed to, which finds its own variable of the name
// first (the SSL runner: 54, a callee's, where the writer's is 29)
// (feature.rename). top lists, in lower case, the variables the file
// names outside every procedure, from the same reading.
func UnboundNames(tokens []lexer.Token, procedures []parser.ProcedureInfo, variables []parser.VariableInfo) (out map[string]Unbound, top map[string]bool) {
	variables = nonInlineVariables(tokens, variables)
	nested := nestedDeclareLines(tokens)
	spans := buildProcSpans(tokens, procedures)
	out, top = map[string]Unbound{}, map[string]bool{}
	type decl struct{ proc, from, to int }
	own := map[string][]decl{}
	for _, v := range variables {
		lower := strings.ToLower(v.Name)
		p := findProcAtPos(spans, procedures, v.Line, v.Column)
		at, to := -1, 1<<30 // outside every procedure
		if p != nil {
			at, to = procKey(spans, p), p.EndLine
		}
		if v.Scope == parser.ScopePublic {
			out[lower] |= UnboundPublic
		}
		switch end, inBlock := nested[v.Line]; {
		case v.Scope != parser.ScopeParameter && inBlock:
			own[lower] = append(own[lower], decl{at, v.Line, end})
		default:
			own[lower] = append(own[lower], decl{at, v.Line, to})
		}
	}
	// Text a built-in runs or looks up as it is built may read any word
	// of the file's strings and bodies.
	for w := range BuiltTextWords(tokens) {
		out[w] |= UnboundRead
	}
	// Fetched :BEGININLINECODE SQL bodies executed by SQLExecute/passed-code
	// runners read `?...?` placeholder variables at run time, and those
	// returned via GetInlineCode may be executed by the caller (UnboundPassed).
	if RunsPassedCode(tokens) {
		for _, blk := range fetchedInlineBlocks(tokens) {
			var sb strings.Builder
			for _, u := range blk.body {
				sb.WriteString(u.Text)
			}
			if raw := sb.String(); strings.Count(raw, "?") > 1 {
				for _, m := range scanMarkers(raw, true, false) {
					if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built {
						for _, name := range markerNames(raw[m.start+1 : m.end-1]) {
							out[strings.ToLower(name.Text)] |= UnboundRead
						}
					}
				}
			}
		}
	}
	for _, blk := range fetchedInlineBlocks(tokens) {
		var sb strings.Builder
		for _, u := range blk.body {
			sb.WriteString(u.Text)
		}
		if raw := sb.String(); strings.Count(raw, "?") > 1 {
			for _, m := range scanMarkers(raw, true, false) {
				if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built {
					for _, name := range markerNames(raw[m.start+1 : m.end-1]) {
						out[strings.ToLower(name.Text)] |= UnboundPassed
					}
				}
			}
		}
	}
	for _, o := range scanOccurrences(tokens) {
		if o.inInline || o.binding != 0 || symbolFamily(o.role) != familyVariable {
			continue
		}
		line, col := o.Range.Start.Line+1, o.Range.Start.Character+1
		at := -1
		if p := findProcAtPos(spans, procedures, line, col); p != nil {
			at = procKey(spans, p)
		} else {
			top[o.lower] = true
		}
		if o.role == parser.RoleDeclaredName || out[o.lower]&(UnboundRead|UnboundPassed) == UnboundRead|UnboundPassed {
			continue
		}
		if o.deferred && !o.kept {
			out[o.lower] |= UnboundPassed
		}
		bound := false
		for _, d := range own[o.lower] {
			if d.proc == at && d.from <= line && line <= d.to {
				bound = true
				break
			}
		}
		if !bound {
			out[o.lower] |= UnboundRead
		}
	}
	return out, top
}

// BlockParameter reports whether a code block of tokens, nested ones and
// code blocks inside SQL `?...?` or `:REGION` spans among them, has a
// parameter named word (`{|k| Eval(b, k)}`).
func BlockParameter(tokens []lexer.Token, word string) bool {
	lower := strings.ToLower(word)
	for _, o := range scanOccurrences(tokens) {
		if !o.inInline && o.binding != 0 && o.role == parser.RoleDeclaredName && o.lower == lower {
			return true
		}
	}
	for _, d := range sqlBlockParamDecls(tokens) {
		if d.lower == lower {
			return true
		}
	}
	if fetches := inlineFetches(tokens); len(fetches) > 0 {
		for _, blk := range allInlineBlocks(tokens) {
			fetched := false
			for _, f := range fetches {
				if f.block == "" || f.block == blk.name {
					fetched = true
					break
				}
			}
			if fetched && BlockParameter(blk.body, word) {
				return true
			}
		}
	}
	return false
}

// InlineBlocksWithBlockParam returns the lower-case names of :BEGININLINECODE
// blocks in tokens whose body (as plain SSL or inside SQL `?...?` markers)
// declares a code-block parameter named word (`{|word| ...}`).
func InlineBlocksWithBlockParam(tokens []lexer.Token, word string) map[string]bool {
	lower := strings.ToLower(word)
	var out map[string]bool
	for _, blk := range allInlineBlocks(tokens) {
		has := BlockParameter(blk.body, word)
		if !has {
			var sb strings.Builder
			for _, u := range blk.body {
				sb.WriteString(u.Text)
			}
			raw := sb.String()
			if strings.Count(raw, "?") > 1 && strings.Contains(raw, "{") && strings.Contains(raw, "|") {
				var decls []sqlBlockParamDecl
				for _, m := range scanMarkers(raw, true, false) {
					if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built {
						spanText := raw[m.start+1 : m.end-1]
						if strings.Contains(spanText, "{") && strings.Contains(spanText, "|") {
							collectMarkerBlockParamDecls(markerTokens(spanText), Position{}, 1, &decls)
						}
					}
				}
				for _, d := range decls {
					if d.lower == lower {
						has = true
						break
					}
				}
			}
		}
		if has {
			if out == nil {
				out = map[string]bool{}
			}
			out[blk.name] = true
		}
	}
	return out
}

type sqlBlockParamDecl struct {
	lower string
	pos   Position // 0-based document position of the enclosing SQL/region token
}

func markChainLiterals(seen *map[int]bool, c sqlChain) {
	if *seen == nil {
		*seen = map[int]bool{}
	}
	for idx := range c.at {
		(*seen)[idx] = true
	}
}

func sqlBlockParamDecls(tokens []lexer.Token) []sqlBlockParamDecl {
	var out []sqlBlockParamDecl
	sqlBlockParamDeclsDepth(tokens, Position{}, 0, &out)
	return out
}

func sqlBlockParamDeclsDepth(tokens []lexer.Token, origin Position, depth int, out *[]sqlBlockParamDecl) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	var inInline func(Position) bool
	unspelled := false
	if depth == 0 {
		inInline = InlineBodyAt(tokens)
		unspelled = runsUnspelledCode(tokens)
	}
	var seenChain map[int]bool
	var seenUnspelled map[int]bool
	for i, t := range tokens {
		if inInline != nil && inInline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil {
				pos := origin
				if depth == 0 {
					pos = Position{Line: t.Line - 1, Character: t.Column - 1}
				}
				sqlBlockParamDeclsDepth(b.body(), pos, depth+1, out)
			}
			continue
		}
		if inner, ok := textCodeInnerTokens(tokens, i); ok {
			pos := origin
			if depth == 0 {
				pos = Position{Line: t.Line - 1, Character: t.Column - 1}
			}
			sqlBlockParamDeclsDepth(inner, pos, depth+1, out)
			continue
		}
		if t.Type == lexer.TokenRegionBody {
			pos := origin
			if depth == 0 {
				pos = Position{Line: t.Line - 1, Character: t.Column - 1}
			}
			if unspelled && strings.Contains(t.Text, "{") && strings.Contains(t.Text, "|") {
				collectMarkerBlockParamDecls(lexer.NewLexer(t.Text).Tokenize(), pos, depth+1, out)
			}
			if strings.Contains(t.Text, "?") {
				for _, m := range scanMarkers(t.Text, true, false) {
					if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 && !m.built {
						spanText := t.Text[m.start+1 : m.end-1]
						if strings.Contains(spanText, "{") && strings.Contains(spanText, "|") {
							collectMarkerBlockParamDecls(markerTokens(spanText), pos, depth+1, out)
						}
					}
				}
			}
			continue
		}
		if unspelled && !seenUnspelled[i] && t.Type == lexer.TokenString {
			if joined, count := joinedLiteralChain(tokens, i, &seenUnspelled); count > 0 && strings.Contains(joined, "{") && strings.Contains(joined, "|") {
				pos := origin
				if depth == 0 {
					pos = Position{Line: t.Line - 1, Character: t.Column - 1}
				}
				collectMarkerBlockParamDecls(lexer.NewLexer(joined).Tokenize(), pos, depth+1, out)
			}
		}
		if !seenChain[i] && t.Type == lexer.TokenString && strings.Contains(t.Text, "?") {
			c := sqlChainOf(tokens, i)
			markChainLiterals(&seenChain, c)
			pos := origin
			if depth == 0 {
				pos = Position{Line: tokens[c.first].Line - 1, Character: tokens[c.first].Column - 1}
			}
			hasUnquoted := false
			for _, m := range c.markers() {
				if m.start >= 0 && m.end <= len(c.text) && m.end-m.start > 2 && !m.built && !(m.quoted && c.call != "" && !m.unsure) {
					hasUnquoted = true
					spanText := c.text[m.start+1 : m.end-1]
					if strings.Contains(spanText, "{") && strings.Contains(spanText, "|") {
						collectMarkerBlockParamDecls(markerTokens(spanText), pos, depth+1, out)
					}
				}
			}
			if hasUnquoted && strings.Contains(c.text, "{") && strings.Contains(c.text, "|") && strings.Contains(c.text, "(") {
				collectMarkerBlockParamDecls(lexer.NewLexer(c.text).Tokenize(), pos, depth+1, out)
			}
		}
	}
	if depth == 0 {
		if inlineCalls := inlineFetches(tokens); len(inlineCalls) > 0 {
			for _, blk := range allInlineBlocks(tokens) {
				var sb strings.Builder
				for _, u := range blk.body {
					sb.WriteString(u.Text)
				}
				raw := sb.String()
				if strings.Count(raw, "?") <= 1 || !strings.Contains(raw, "{") || !strings.Contains(raw, "|") {
					continue
				}
				for _, f := range inlineCalls {
					if f.block != "" && f.block != blk.name {
						continue
					}
					pos := Position{Line: -1}
					if f.at >= 0 && f.at < len(tokens) {
						pos = Position{Line: tokens[f.at].Line - 1, Character: tokens[f.at].Column - 1}
					}
					for _, m := range scanMarkers(raw, true, false) {
						if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built {
							spanText := raw[m.start+1 : m.end-1]
							if strings.Contains(spanText, "{") && strings.Contains(spanText, "|") {
								collectMarkerBlockParamDecls(markerTokens(spanText), pos, depth+1, out)
							}
						}
					}
				}
			}
		}
	}
}

func collectMarkerBlockParamDecls(inner []lexer.Token, pos Position, depth int, out *[]sqlBlockParamDecl) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	var seenChain map[int]bool
	for k, t := range inner {
		switch {
		case t.Type == lexer.TokenCodeBlock:
			raw := strings.TrimSuffix(t.Text, "}")
			open := strings.IndexByte(raw, '|')
			if open < 0 {
				continue
			}
			length := strings.IndexByte(raw[open+1:], '|')
			if length < 0 {
				continue
			}
			bodyStart := open + length + 2
			headerToks := lexer.NewLexer(raw[open+1 : bodyStart-1]).Tokenize()
			for hi := 0; hi < len(headerToks); hi++ {
				if headerToks[hi].Type != lexer.TokenIdentifier {
					continue
				}
				if dotted, end := dottedNameFromOpt(headerToks, hi, false); dotted != "" {
					*out = append(*out, sqlBlockParamDecl{lower: dotted, pos: pos})
					hi = end - 1
				} else {
					*out = append(*out, sqlBlockParamDecl{lower: strings.ToLower(headerToks[hi].Text), pos: pos})
				}
			}
			collectMarkerBlockParamDecls(lexer.NewLexer(raw[bodyStart:]).Tokenize(), pos, depth+1, out)
		case t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2 && textArgument(inner, k) == textCode:
			collectMarkerBlockParamDecls(lexer.NewLexer(t.Text[1:len(t.Text)-1]).Tokenize(), pos, depth+1, out)
		case !seenChain[k] && t.Type == lexer.TokenString && strings.Contains(t.Text, "?"):
			c := sqlChainOf(inner, k)
			markChainLiterals(&seenChain, c)
			hasUnquoted := false
			for _, m := range c.markers() {
				if m.start >= 0 && m.end <= len(c.text) && m.end-m.start > 2 && !m.built && !(m.quoted && c.call != "" && !m.unsure) {
					hasUnquoted = true
					spanText := c.text[m.start+1 : m.end-1]
					if strings.Contains(spanText, "{") && strings.Contains(spanText, "|") {
						collectMarkerBlockParamDecls(markerTokens(spanText), pos, depth+1, out)
					}
				}
			}
			if hasUnquoted && strings.Contains(c.text, "{") && strings.Contains(c.text, "|") && strings.Contains(c.text, "(") {
				collectMarkerBlockParamDecls(lexer.NewLexer(c.text).Tokenize(), pos, depth+1, out)
			}
		}
	}
}

// Unbound is how a file reads a name no variable of its own has.
type Unbound uint8

const (
	// UnboundRead: read there.
	UnboundRead Unbound = 1 << iota
	// UnboundPassed: in a `?name?` string or a code block that may be
	// passed on and read where it runs, bound where it is written or not.
	UnboundPassed
	// UnboundPublic: declared :PUBLIC, which what runs the file may read.
	UnboundPublic
)

// scanOccurrences lists every occurrence in source order.
func scanOccurrences(tokens []lexer.Token) []occurrence {
	return scanOccurrencesWith(tokens, parser.IdentifierRoles(tokens))
}

// scanOccurrencesWith is scanOccurrences with the tokens' roles known.
func scanOccurrencesWith(tokens []lexer.Token, roles []parser.IdentifierRole) []occurrence {
	var s occurrenceScanner
	s.declaredDotted = declaredDottedOf(tokens)
	inline := InlineBodyAt(tokens)
	for i := range tokens {
		s.inInline = inline(tokenToRange(tokens[i]).Start)
		s.token(tokens, i, roles[i], Position{}, nil)
	}
	return s.out
}

// token records the occurrences one token holds. origin is the position of
// the text the tokens were read from: the document's start, or the start of
// a nested piece of text.
func (s *occurrenceScanner) token(tokens []lexer.Token, i int, role parser.IdentifierRole, origin Position, params map[string]int) {
	tok := tokens[i]
	start := offsetPosition(origin, Position{Line: tok.Line - 1, Character: tok.Column - 1})
	switch tok.Type {
	case lexer.TokenIdentifier:
		if role == parser.RoleProcedureName {
			if written := parser.WrittenName(tokens, i); written != tok.Text {
				s.add(written, start, role, params)
				return
			}
		}
		if symbolFamily(role) == familyVariable || role == parser.RoleUnclassified {
			if s.inInline {
				s.add(tok.Text, start, role, params)
				return
			}
			if dottedNameAround(tokens, i) != "" || dotGluedIdent(tokens, i) {
				return
			}
			if isParityShiftedDotKeyword(tokens, i+1) {
				return
			}
			if hasAdjacentDotNumber(tokens, i) {
				return
			}
			if hasGluedLogicalOrBareDotAfter(tokens, i) {
				return
			}
			dotted, endIdx := dottedNameFrom(tokens, i)
			if raw, rawEnd := dottedNameFromOpt(tokens, i, false); raw != "" &&
				(params[raw] != 0 || s.declaredDotted[raw]) && (dotted == "" || rawEnd > endIdx) {
				dotted, endIdx = raw, rawEnd
			}
			if dotted != "" {
				if gluedLogicalOperator(tokens, endIdx) {
					return
				}
				if isUnclosedLogicalOpAt(tokens, endIdx) {
					return
				}
				var sb strings.Builder
				for j := i; j < endIdx; j++ {
					sb.WriteString(tokens[j].Text)
				}
				s.add(sb.String(), start, role, params)
				return
			}
			if isUnclosedLogicalOpAt(tokens, i+1) {
				return
			}
		}
		s.add(tok.Text, start, role, params)
	case lexer.TokenString:
		runes := []rune(tok.Text)
		if !s.inInline {
			if n := len(runes) - 2; n > 0 && isDispatchTargetMatch(tokens, i, tok.Offset+1, n) {
				if name := string(runes[1 : 1+n]); isUserDefinedIdentifier(name) || isDottedProcedureLiteral(name) {
					s.add(name, Position{Line: start.Line, Character: start.Character + 1}, parser.RoleCall, nil)
				}
				return
			}
		}
		if n := len(runes) - 2; n > 0 && !tok.Unterminated {
			switch textArgument(tokens, i) {
			case textName:
				// IsDefined("nK") looks the variable up by its name.
				if name := string(runes[1 : 1+n]); isUserDefinedIdentifier(name) {
					s.add(name, Position{Line: start.Line, Character: start.Character + 1}, parser.RoleVariable, params)
				}
				return
			case textCode:
				// ExecUdf("nK * 2") runs the text here, as code.
				if s.depth >= maxNestedCodeBlockDepth {
					return
				}
				s.depth++
				inner := lexer.NewLexer(string(runes[1 : 1+n])).Tokenize()
				at := Position{Line: start.Line, Character: start.Character + 1}
				for k := range inner {
					s.token(inner, k, nestedRole(inner, k), at, params)
				}
				s.depth--
				return
			}
		}
		// A string joined by `+` runs as part of the joined text, which is
		// passed, kept or returned as a whole (SQLExecute("…" + "…")).
		chain := s.chainOf(tokens, i)
		s.deferred, s.kept = true, s.kept || chain.whole
		// Only a string with a `?name?` placeholder holds a name to keep.
		s.stored = !s.kept && strings.Contains(tok.Text, "?") && storedValue(tokens, chain.first)
		s.markers(tok.Text, 1, len(literalContent(tok)), chain, i, start, params)
		s.deferred, s.kept, s.stored = false, false, false
	case lexer.TokenRegionBody:
		s.deferred = true
		s.markers(tok.Text, 0, len(tok.Text), sqlChain{first: -1, text: tok.Text, at: map[int]int{i: 0}}, i, start, params)
		s.deferred = false
	case lexer.TokenCodeBlock:
		outer, outerStored := s.kept, s.stored
		s.deferred, s.kept = true, outer || builtinArgument(tokens, i)
		s.stored = !s.kept && (outerStored || storedValue(tokens, i))
		s.codeBlock(tok.Text, start, params)
		s.deferred, s.kept, s.stored = false, outer, outerStored
	}
}

func (s *occurrenceScanner) add(name string, start Position, role parser.IdentifierRole, params map[string]int) {
	o := occurrence{
		Range:       Range{Start: start, End: Position{Line: start.Line, Character: start.Character + len([]rune(name))}},
		lower:       strings.ToLower(name),
		role:        role,
		blockParams: params,
		deferred:    s.deferred,
		kept:        s.kept,
		stored:      s.stored,
		inInline:    s.inInline,
	}
	if symbolFamily(role) == familyVariable {
		o.binding = params[o.lower]
	}
	s.out = append(s.out, o)
}

// markers records the variables read by the `?...?` markers of a string
// or a :REGION payload (sqlMarkers): SQLExecute resolves them by name when
// the statement runs, so they are uses of the variable. Both `?sId?` and
// the receiver, subscript and operands of `?oUser:ID?`, `?aIds[i]?` and
// `?sA + sB?` count; a member name does not. text is the token's text, skip
// the width of its opening delimiter, and
// chain the text it is joined into, where token i's content starts at
// chain.at[i]. A marker in a quoted value is text where the chain is the
// whole SQL that runs, and is left; elsewhere what is joined to the chain
// may pair the quotes otherwise, and it is marked quoted.
func (s *occurrenceScanner) markers(text string, skip, n int, chain sqlChain, i int, start Position, params map[string]int) {
	from := chain.at[i]
	if size, ok := chain.size[i]; ok {
		n = min(n, size)
	}
	if strings.Count(chain.text, "?") < 2 {
		return
	}
	at, pos := 0, start
	advance := func(to int) {
		pos = advancePosition(pos, text[at:to])
		at = to
	}
	for _, m := range s.chainMarkers(chain) {
		if m.end <= from || m.start >= from+n {
			continue // not in this literal
		}
		if m.quoted && chain.call != "" && !m.unsure {
			continue // text of the SQL that runs, no use
		}
		if m.built {
			continue // its name is built where it runs (BuildsText)
		}
		innerText := chain.text[m.start+1 : m.end-1]
		runeAt, byteAt := 0, 0 // a name's rune offset, kept with its byte offset
		for _, name := range s.markerNames(innerText, params) {
			for ; runeAt < name.Offset && byteAt < len(innerText); runeAt++ {
				_, w := utf8.DecodeRuneInString(innerText[byteAt:])
				byteAt += w
			}
			p := m.start + 1 + byteAt
			q := p + len(name.Text)
			if (p > 0 && chain.text[p-1] == opaqueText[0]) || (q < len(chain.text) && chain.text[q] == opaqueText[0]) {
				continue // a name built where it runs (BuildsText)
			}
			if p < from || p >= from+n {
				continue // another literal's
			}
			advance(skip + p - from)
			useParams := mergeBlockParams(params, markerInnerBlockParams(innerText, name.Offset))
			s.add(name.Text, pos, parser.RoleVariable, useParams)
			o := &s.out[len(s.out)-1]
			o.quoted = m.quoted || m.unsure
			if whole := strings.TrimSpace(innerText); strings.TrimSpace(strings.TrimLeft(whole, "+-")) == name.Text {
				o.marker, o.sign = true, whole[:len(whole)-len(name.Text)]
			}
			if o.split = q > from+n; o.split {
				o.Range.End = advancePosition(pos, text[skip+p-from:skip+n])
			}
		}
	}
}

func (s *occurrenceScanner) markerNames(text string, params map[string]int) []lexer.Token {
	return namesInDepth(markerTokens(text), 0, 0, params, s.declaredDotted)
}

// markerInnerBlockParams returns code-block parameter names enclosing
// targetOffset (a rune offset within innerText) inside a SQL `?...?` marker
// span so renaming an outer variable to a capturing block parameter is refused.
func markerInnerBlockParams(innerText string, targetOffset int) map[string]int {
	if !strings.Contains(innerText, "{") || !strings.Contains(innerText, "|") {
		return nil
	}
	var out map[string]int
	markerInnerBlockParamsDepth(markerTokens(innerText), 0, targetOffset, 0, &out)
	return out
}

func markerInnerBlockParamsDepth(inner []lexer.Token, base, targetOffset, depth int, out *map[string]int) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	for k, t := range inner {
		tokStart := base + t.Offset
		tokEnd := tokStart + utf8.RuneCountInString(t.Text)
		if targetOffset < tokStart || targetOffset >= tokEnd {
			continue
		}
		switch {
		case t.Type == lexer.TokenCodeBlock:
			raw := strings.TrimSuffix(t.Text, "}")
			open := strings.IndexByte(raw, '|')
			if open < 0 {
				continue
			}
			length := strings.IndexByte(raw[open+1:], '|')
			if length < 0 {
				continue
			}
			bodyStart := open + length + 2
			bodyBase := tokStart + utf8.RuneCountInString(raw[:bodyStart])
			if targetOffset < bodyBase {
				continue
			}
			headerToks := lexer.NewLexer(raw[open+1 : bodyStart-1]).Tokenize()
			for hi := 0; hi < len(headerToks); hi++ {
				if headerToks[hi].Type != lexer.TokenIdentifier {
					continue
				}
				if *out == nil {
					*out = map[string]int{}
				}
				if dotted, end := dottedNameFromOpt(headerToks, hi, false); dotted != "" {
					(*out)[dotted] = -1
					hi = end - 1
				} else {
					(*out)[strings.ToLower(headerToks[hi].Text)] = -1
				}
			}
			bodyToks := lexer.NewLexer(raw[bodyStart:]).Tokenize()
			markerInnerBlockParamsDepth(bodyToks, bodyBase, targetOffset, depth+1, out)
		case t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2 && textArgument(inner, k) == textCode:
			content := t.Text[1 : len(t.Text)-1]
			markerInnerBlockParamsDepth(lexer.NewLexer(content).Tokenize(), tokStart+1, targetOffset, depth+1, out)
		}
	}
}

func mergeBlockParams(base, extra map[string]int) map[string]int {
	if len(extra) == 0 {
		return base
	}
	merged := make(map[string]int, len(base)+len(extra))
	for k, v := range base {
		merged[k] = v
	}
	for k, v := range extra {
		if _, exists := merged[k]; !exists {
			merged[k] = v
		}
	}
	return merged
}

// markerNames lists the variables a marker's text reads, each with its
// rune offset in the text: its names, and the names in its strings that a
// built-in reads by name or runs as code (`?IIf(IsDefined('nA'), 1, 0)?`,
// `?ExecUdf('nA * 2')?`), for SQLExecute runs a span that is a call.
func markerNames(text string) []lexer.Token {
	return namesIn(markerTokens(text), 0)
}

// namesIn lists the variables code read from text reads, with their
// offsets in the text past base, the names in strings of strings too
// (`?ExecUdf('GetByName([nA])')?`).
func namesIn(inner []lexer.Token, base int) []lexer.Token {
	return namesInDepth(inner, base, 0, nil, nil)
}

func namesInDepth(inner []lexer.Token, base, depth int, params map[string]int, declared map[string]bool) []lexer.Token {
	if depth >= maxNestedCodeBlockDepth {
		return nil
	}
	var out []lexer.Token
	for k := 0; k < len(inner); k++ {
		t := inner[k]
		switch {
		case t.Type == lexer.TokenIdentifier && (nestedRole(inner, k) == parser.RoleVariable || nestedRole(inner, k) == parser.RoleUnclassified):
			if dottedNameAround(inner, k) != "" || dotGluedIdent(inner, k) {
				continue
			}
			if isParityShiftedDotKeyword(inner, k+1) {
				continue
			}
			if hasAdjacentDotNumber(inner, k) {
				continue
			}
			if hasGluedLogicalOrBareDotAfter(inner, k) {
				continue
			}
			dotted, endIdx := dottedNameFrom(inner, k)
			if raw, rawEnd := dottedNameFromOpt(inner, k, false); raw != "" &&
				(params[raw] != 0 || declared[raw]) && (dotted == "" || rawEnd > endIdx) {
				dotted, endIdx = raw, rawEnd
			}
			if dotted != "" && (gluedLogicalOperator(inner, endIdx) || isUnclosedLogicalOpAt(inner, endIdx)) {
				k = endIdx - 1
				continue
			}
			if dotted != "" {
				var sb strings.Builder
				for j := k; j < endIdx; j++ {
					sb.WriteString(inner[j].Text)
				}
				t.Text = sb.String()
				t.Offset += base
				out = append(out, t)
				k = endIdx - 1
				continue
			}
			if isUnclosedLogicalOpAt(inner, k+1) {
				continue
			}
			t.Offset += base
			out = append(out, t)
		case t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2:
			content := t.Text[1 : len(t.Text)-1]
			switch textArgument(inner, k) {
			case textName:
				if isUserDefinedIdentifier(content) {
					out = append(out, lexer.Token{Type: lexer.TokenIdentifier, Text: content, Offset: base + t.Offset + 1})
				}
			case textCode:
				out = append(out, namesInDepth(lexer.NewLexer(content).Tokenize(), base+t.Offset+1, depth+1, params, declared)...)
			}
		case t.Type == lexer.TokenCodeBlock:
			text := strings.TrimSuffix(t.Text, "}")
			open := strings.IndexByte(text, '|')
			if open < 0 {
				continue
			}
			length := strings.IndexByte(text[open+1:], '|')
			if length < 0 {
				continue
			}
			bodyStart := open + length + 2
			blockParams := map[string]bool{}
			headerToks := lexer.NewLexer(text[open+1 : bodyStart-1]).Tokenize()
			for hi := 0; hi < len(headerToks); hi++ {
				if headerToks[hi].Type != lexer.TokenIdentifier {
					continue
				}
				if dotted, end := dottedNameFromOpt(headerToks, hi, false); dotted != "" {
					blockParams[dotted] = true
					hi = end - 1
				} else {
					blockParams[strings.ToLower(headerToks[hi].Text)] = true
				}
			}
			bodyToks := lexer.NewLexer(text[bodyStart:]).Tokenize()
			bodyBase := base + t.Offset + utf8.RuneCountInString(text[:bodyStart])
			for _, nested := range namesInDepth(bodyToks, bodyBase, depth+1, params, declared) {
				if !blockParams[strings.ToLower(nested.Text)] {
					out = append(out, nested)
				}
			}
		}
	}
	return out
}

// spanBuildsText reports whether the code of a span, or code in its
// strings, gives one of textBuiltins text other than string literals
// (`?ExecUdf('n' + 'A')?`).
func spanBuildsText(inner []lexer.Token) bool {
	return spanBuildsTextDepth(inner, 0)
}

func spanBuildsTextDepth(inner []lexer.Token, depth int) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	if builtinBuildsText(inner) {
		return true
	}
	for k, t := range inner {
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil && spanBuildsTextDepth(b.body(), depth+1) {
				return true
			}
			continue
		}
		if t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2 && textArgument(inner, k) == textCode {
			if spanBuildsTextDepth(lexer.NewLexer(t.Text[1:len(t.Text)-1]).Tokenize(), depth+1) {
				return true
			}
		}
	}
	return false
}

// markerCache keeps the tokens of marker text: a rename scans the same
// files several times, and their markers' text is lexed once. The tokens
// are only read. It is emptied when it grows past markerCacheSize.
var (
	markerCacheMu sync.Mutex
	markerCache   = map[string][]lexer.Token{}
)

const markerCacheSize = 1 << 14

// markerTokens lexes the text of a marker, from markerCache when it can.
func markerTokens(text string) []lexer.Token {
	markerCacheMu.Lock()
	toks, ok := markerCache[text]
	markerCacheMu.Unlock()
	if ok {
		return toks
	}
	toks = lexer.NewLexer(text).Tokenize()
	markerCacheMu.Lock()
	if len(markerCache) >= markerCacheSize {
		clear(markerCache)
	}
	markerCache[text] = toks
	markerCacheMu.Unlock()
	return toks
}

// chainOf is sqlChainOf, kept while the scanner is in one chain.
func (s *occurrenceScanner) chainOf(tokens []lexer.Token, i int) sqlChain {
	if s.chain != nil && s.chainTokens == &tokens[0] {
		if _, ok := s.chain.at[i]; ok && s.chain.first <= i && i <= s.chain.last {
			return *s.chain
		}
	}
	c := sqlChainOf(tokens, i)
	s.chain, s.chainTokens, s.chainMarks = &c, &tokens[0], nil
	return c
}

// chainMarkers is sqlMarkers of the chain, kept with it.
func (s *occurrenceScanner) chainMarkers(c sqlChain) []sqlMarker {
	if s.chain != nil && c.first >= 0 && s.chain.first == c.first && s.chain.text == c.text {
		if s.chainMarks == nil {
			s.chainMarks = c.markers()
		}
		return s.chainMarks
	}
	return c.markers()
}

// codeBlock records the occurrences of a `{|params| body}` literal, which
// the lexer keeps as one token. Its parameters hide the enclosing names of
// the same spelling inside the body.
func (s *occurrenceScanner) codeBlock(text string, start Position, outer map[string]int) {
	if s.depth >= maxNestedCodeBlockDepth {
		return
	}
	s.depth++
	defer func() { s.depth-- }()
	open := strings.IndexByte(text, '|')
	if open < 0 {
		return
	}
	length := strings.IndexByte(text[open+1:], '|')
	if length < 0 {
		return
	}
	header, body := text[open+1:open+1+length], text[open+length+2:]
	body = strings.TrimSuffix(body, "}")

	params := make(map[string]int, len(outer)+2)
	for name, id := range outer {
		params[name] = id
	}
	headerTokens := lexer.NewLexer(header).Tokenize()
	for i := 0; i < len(headerTokens); i++ {
		if headerTokens[i].Type != lexer.TokenIdentifier {
			continue
		}
		name, end := dottedNameFromOpt(headerTokens, i, false)
		if name == "" {
			name = strings.ToLower(headerTokens[i].Text)
		}
		s.nextBindings++
		params[name] = s.nextBindings
		i = end - 1
	}
	headerStart := advancePosition(start, text[:open+1])
	for i := range headerTokens {
		s.token(headerTokens, i, parser.RoleDeclaredName, headerStart, params)
	}

	bodyTokens := lexer.NewLexer(body).Tokenize()
	bodyStart := advancePosition(start, text[:open+length+2])
	for i := range bodyTokens {
		s.token(bodyTokens, i, nestedRole(bodyTokens, i), bodyStart, params)
	}
}

// nestedRole classifies an identifier inside a code block or placeholder
// from its neighbours: those hold a plain expression, with no declarations.
func nestedRole(tokens []lexer.Token, i int) parser.IdentifierRole {
	if tokens[i].Type != lexer.TokenIdentifier {
		return parser.RoleUnclassified
	}
	if p := previousSignificantTokenIndex(tokens, i-1); p >= 0 && tokens[p].Type == lexer.TokenPunctuation && tokens[p].Text == ":" {
		return parser.RoleMember
	}
	if n := nextSignificantToken(tokens, i+1); n >= 0 && tokens[n].Type == lexer.TokenPunctuation {
		switch tokens[n].Text {
		case "(":
			return parser.RoleCall
		case "{":
			return parser.RoleInstantiation
		}
	}
	return parser.RoleVariable
}

// offsetPosition moves a position counted from origin into origin's own
// coordinates. Only the first line shares a line with what precedes it.
func offsetPosition(origin, p Position) Position {
	if p.Line == 0 {
		return Position{Line: origin.Line, Character: origin.Character + p.Character}
	}
	return Position{Line: origin.Line + p.Line, Character: p.Character}
}

// advancePosition returns the position just after text starting at pos.
func advancePosition(pos Position, text string) Position {
	for _, r := range text {
		if r == '\n' {
			pos.Line++
			pos.Character = 0
		} else {
			pos.Character++
		}
	}
	return pos
}

// occurrenceAt returns the occurrence that starts at a position, or nil.
func occurrenceAt(occurrences []occurrence, p Position) *occurrence {
	for i := range occurrences {
		if occurrences[i].Range.Start == p {
			return &occurrences[i]
		}
	}
	return nil
}

// builtinArgument reports whether the token at i stands alone as an
// argument of a built-in function: `SQLExecute("…", …)`, not a call of a
// procedure, of DoProc or ExecFunction, or of a method, which may pass it on.
func builtinArgument(tokens []lexer.Token, i int) bool {
	return builtinArgumentSpan(tokens, i, i)
}

// builtinArgumentSpan is builtinArgument for the expression from first to
// last, which parentheses of its own may enclose (`SQLExecute(("…"))`).
func builtinArgumentSpan(tokens []lexer.Token, first, last int) bool {
	before := previousSignificantTokenIndex(tokens, first-1)
	after := nextSignificantToken(tokens, last+1)
	for before >= 0 && after >= 0 && tokens[before].Text == "(" && tokens[after].Text == ")" {
		if p := previousSignificantTokenIndex(tokens, before-1); p >= 0 && (tokens[p].Text == "(" || tokens[p].Text == ",") {
			before, after = p, nextSignificantToken(tokens, after+1)
			continue
		}
		break
	}
	if before < 0 || after < 0 || (tokens[before].Text != "(" && tokens[before].Text != ",") || (tokens[after].Text != ")" && tokens[after].Text != ",") {
		return false
	}
	depth := 0
	for j := before; j >= 0; j-- {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if o := bracketsOf(tokens).open[j]; o >= 0 {
				j = o // over the group
				continue
			}
			depth++
		case t.Text == "[" || t.Text == "{":
			if depth == 0 {
				return false
			}
			depth--
		case t.Text == "(":
			if depth > 0 {
				depth--
				continue
			}
			name := previousSignificantTokenIndex(tokens, j-1)
			if name < 0 || tokens[name].Type != lexer.TokenIdentifier {
				return false
			}
			if colon := previousSignificantTokenIndex(tokens, name-1); colon >= 0 && tokens[colon].Text == ":" {
				return false
			}
			switch strings.ToLower(tokens[name].Text) {
			case "aadd", "afill", "ains":
				return false // it keeps the value in the array
			case "eval":
				// Its first argument runs here; the rest go to that block,
				// which may pass them on.
				return j == before
			case "doproc", "execfunction", "execudf", "createudobject", "runds":
				return false
			}
			return constants.IsSSLFunction(tokens[name].Text)
		case t.Text == ";":
			return false
		}
	}
	return false
}

// storedValue reports whether the string or code block at i is kept
// rather than passed: not an argument of a call (a built-in that keeps
// its value in an array counts as keeping it) and not returned.
func storedValue(tokens []lexer.Token, i int) bool {
	before := previousSignificantTokenIndex(tokens, i-1)
	if before < 0 {
		return true
	}
	if t := tokens[before]; t.Type == lexer.TokenKeyword && strings.EqualFold(t.Text, ":RETURN") {
		return false
	}
	if tokens[before].Text != "(" && tokens[before].Text != "," {
		return true
	}
	depth := 0
	for j := before; j >= 0; j-- {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if o := bracketsOf(tokens).open[j]; o >= 0 {
				j = o // over the group
				continue
			}
			depth++
		case t.Text == "(" || t.Text == "[" || t.Text == "{":
			if depth > 0 {
				depth--
				continue
			}
			name := previousSignificantTokenIndex(tokens, j-1)
			if t.Text != "(" || name < 0 || tokens[name].Type != lexer.TokenIdentifier {
				return true
			}
			switch strings.ToLower(tokens[name].Text) {
			case "aadd", "afill", "ains":
				return true
			}
			return false
		case t.Text == ";":
			return true
		}
	}
	return true
}

type textUse int

const (
	textNone textUse = iota
	textName         // a variable's name: IsDefined("nK")
	textCode         // code run there: ExecUdf("nK * 2")
)

// textArgument reports how the built-in call a string at i stands alone in
// reads it (the SSL runner): as the name of a variable of the caller's,
// for IsDefined, GetByName, SetByName, LKill, CreateLocal and CreatePublic
// and each name in GetInlineCode's list, or as code it runs there, for
// ExecUdf, LimsType and LCase's two branches.
func textArgument(tokens []lexer.Token, i int) textUse {
	before := previousSignificantTokenIndex(tokens, i-1)
	after := nextSignificantToken(tokens, i+1)
	if before < 0 || after < 0 || !strings.Contains("(,{", tokens[before].Text) || !strings.Contains("),}", tokens[after].Text) {
		return textNone
	}
	depth, arg, inList := 0, 0, false
	for j := before; j >= 0; j-- {
		switch t := tokens[j]; {
		case t.Type != lexer.TokenPunctuation:
		case t.Text == ")" || t.Text == "]" || t.Text == "}":
			if o := bracketsOf(tokens).open[j]; o >= 0 {
				j = o // over the group
				continue
			}
			depth++
		case t.Text == "[":
			if depth == 0 {
				return textNone
			}
			depth--
		case t.Text == "{":
			if depth == 0 {
				if inList {
					return textNone
				}
				inList, arg = true, 0
				continue
			}
			depth--
		case t.Text == "," && depth == 0:
			arg++
		case t.Text == ";":
			return textNone
		case t.Text == "(":
			if depth > 0 {
				depth--
				continue
			}
			name := previousSignificantTokenIndex(tokens, j-1)
			if name < 0 || tokens[name].Type != lexer.TokenIdentifier {
				return textNone
			}
			if colon := previousSignificantTokenIndex(tokens, name-1); colon >= 0 && tokens[colon].Text == ":" {
				return textNone
			}
			if IsDotGluedName(tokens, name) {
				return textNone
			}
			switch strings.ToLower(tokens[name].Text) {
			case "isdefined", "getbyname", "setbyname", "lkill", "createlocal", "createpublic":
				if arg == 0 && !inList {
					return textName
				}
			case "getinlinecode":
				if arg == 1 && inList {
					return textName
				}
			case "execudf", "limstype":
				if arg == 0 && !inList {
					return textCode
				}
			case "lcase":
				// LCase(cond, "a", "b") runs one of its strings as code.
				if (arg == 1 || arg == 2) && !inList {
					return textCode
				}
			}
			return textNone
		}
	}
	return textNone
}

// textBuiltins are the built-ins that run text as code or look a variable
// up by the name in it, and the arguments that text is (textArgument).
var textBuiltins = map[string][]int{
	"execudf": {0}, "limstype": {0}, "isdefined": {0}, "getbyname": {0}, "setbyname": {0},
	"lkill": {0}, "createlocal": {0}, "createpublic": {0}, "lcase": {1, 2}, "getinlinecode": {1},
}

// BuiltTextWords returns, in lower case, the words of the file's strings,
// :REGION bodies and inline-code bodies when one of textBuiltins gets text
// other than string literals (`ExecUdf(sCode)`, `GetByName(IIf(b, "nA",
// "nB"))`, `ExecUdf(GetRegion("R1"))`): that text is built where it runs
// and may be any of them. Strings textArgument reads are uses already, and
// left out. nil when no such call is in the file.
func BuiltTextWords(tokens []lexer.Token) map[string]bool {
	if !BuildsText(tokens) {
		return nil
	}
	words := map[string]bool{}
	var addTokens func(toks []lexer.Token, depth int)
	addTokens = func(toks []lexer.Token, depth int) {
		if depth >= maxNestedCodeBlockDepth {
			return
		}
		for _, u := range toks {
			switch u.Type {
			case lexer.TokenIdentifier:
				words[strings.ToLower(u.Text)] = true
			case lexer.TokenString:
				if inner, ok := closedStringContent(u); ok && inner != "" {
					addTokens(lexer.NewLexer(inner).Tokenize(), depth+1)
					if strings.Contains(inner, "?") {
						for _, m := range scanMarkers(inner, true, false) {
							if m.start >= 0 && m.end <= len(inner) && m.end-m.start > 2 && !m.built {
								addTokens(markerTokens(inner[m.start+1:m.end-1]), depth+1)
							}
						}
					}
				}
			case lexer.TokenCodeBlock:
				if b := readCodeBlock(u); b != nil {
					addTokens(b.body(), depth+1)
				}
			}
		}
	}
	add := func(text string) {
		addTokens(lexer.NewLexer(text).Tokenize(), 0)
		if strings.Contains(text, "?") {
			for _, m := range scanMarkers(text, true, false) {
				if m.start >= 0 && m.end <= len(text) && m.end-m.start > 2 && !m.built {
					addTokens(markerTokens(text[m.start+1:m.end-1]), 1)
				}
			}
		}
	}
	inline := InlineBodyAt(tokens)
	for i, t := range tokens {
		switch {
		case t.Type == lexer.TokenString && textArgument(tokens, i) == textNone:
			if s, ok := closedStringContent(t); ok {
				add(s)
			}
		case t.Type == lexer.TokenRegionBody:
			add(t.Text)
		case t.Type == lexer.TokenIdentifier && inline(tokenToRange(t).Start):
			words[strings.ToLower(t.Text)] = true
		case t.Type == lexer.TokenCodeBlock && !inline(tokenToRange(t).Start):
			if b := readCodeBlock(t); b != nil {
				addBuiltTextWords(b.body(), 1, add)
			}
		case t.Type == lexer.TokenString && !inline(tokenToRange(t).Start) && textArgument(tokens, i) == textCode:
			if inner, ok := textCodeInnerTokens(tokens, i); ok {
				addBuiltTextWords(inner, 1, add)
			}
		case t.Type == lexer.TokenCodeBlock && inline(tokenToRange(t).Start):
			if b := readCodeBlock(t); b != nil {
				addTokens(b.body(), 1)
			}
		case t.Type == lexer.TokenString && inline(tokenToRange(t).Start):
			if s, ok := closedStringContent(t); ok {
				add(s)
			}
		}
	}
	return words
}

// textCodeInnerTokens returns the lexed tokens of tokens[i] when it is a
// complete closed string literal (single- or multi-line) passed as code to
// ExecUdf, LimsType, or LCase (textArgument == textCode).
func textCodeInnerTokens(tokens []lexer.Token, i int) ([]lexer.Token, bool) {
	t := tokens[i]
	if t.Type != lexer.TokenString || t.Unterminated || len(t.Text) <= 2 || textArgument(tokens, i) != textCode {
		return nil, false
	}
	s, ok := closedStringContent(t)
	if !ok || s == "" {
		return nil, false
	}
	return lexer.NewLexer(s).Tokenize(), true
}

func addBuiltTextWords(tokens []lexer.Token, depth int, add func(string)) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	for i, t := range tokens {
		switch {
		case t.Type == lexer.TokenString && textArgument(tokens, i) == textNone:
			if s, ok := closedStringContent(t); ok {
				add(s)
			}
		case t.Type == lexer.TokenCodeBlock:
			if b := readCodeBlock(t); b != nil {
				addBuiltTextWords(b.body(), depth+1, add)
			}
		case t.Type == lexer.TokenString && textArgument(tokens, i) == textCode:
			if inner, ok := textCodeInnerTokens(tokens, i); ok {
				addBuiltTextWords(inner, depth+1, add)
			}
		}
	}
}

// BuildsText reports whether one of textBuiltins in tokens gets text other
// than string literals, which it builds where it runs (BuiltTextWords), or
// a `?name?` marker of SQL holds text that is not a literal (`"?" + s +
// "?"`), whose name SQLExecute builds where it runs.
func BuildsText(tokens []lexer.Token) bool {
	return builtinBuildsText(tokens) || markerBuildsName(tokens)
}

// markerBuildsName reports whether a `?name?` marker of SQL SQLExecute
// runs (sqlTextArgument) holds text that is not a literal, or is code
// that builds text (spanBuildsText). Other SQL built-ins read no marker.
func markerBuildsName(tokens []lexer.Token) bool {
	return markerBuildsNameDepth(tokens, 0)
}

func markerBuildsNameDepth(tokens []lexer.Token, depth int) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	inline := InlineBodyAt(tokens)
	var seenChain map[int]bool // literals of chains read so far: each chain is read once
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil && markerBuildsNameDepth(b.body(), depth+1) {
				return true
			}
			continue
		}
		if inner, ok := textCodeInnerTokens(tokens, i); ok {
			if markerBuildsNameDepth(inner, depth+1) {
				return true
			}
			continue
		}
		if t.Type == lexer.TokenRegionBody && strings.Contains(t.Text, "?") {
			for _, m := range scanMarkers(t.Text, true, false) {
				if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 && !m.built && spanBuildsText(markerTokens(t.Text[m.start+1:m.end-1])) {
					return true
				}
			}
			continue
		}
		if seenChain[i] || t.Type != lexer.TokenString || !strings.Contains(t.Text, "?") {
			continue
		}
		// A built-in may make a marker of a whole one in its text
		// (`StrTran("select ?nZ? as x", "Z", "A")`, the SSL runner: nA).
		if fn, _ := cutCall(tokens, i); fn != "" {
			return true
		}
		c := sqlChainOf(tokens, i)
		markChainLiterals(&seenChain, c)
		if c.call == "" && !isDotGluedCallArg(tokens, c.first) {
			for _, m := range c.markers() {
				if !m.built && spanBuildsText(markerTokens(c.text[m.start+1:m.end-1])) {
					return true
				}
				if m.built && m.start >= 0 && m.end <= len(c.text) && m.end-m.start > 2 &&
					c.text[m.start] == '?' && c.text[m.end-1] == '?' &&
					strings.Contains(c.text[m.start+1:m.end-1], opaqueText) {
					return true
				}
			}
		}
		if c.call != "sqlexecute" {
			continue
		}
		for _, m := range c.markers() {
			if m.built && (!m.quoted || m.unsure) || !m.built && spanBuildsText(markerTokens(c.text[m.start+1:m.end-1])) {
				return true
			}
		}
	}
	if depth == 0 {
		for _, blk := range fetchedInlineBlocks(tokens) {
			var sb strings.Builder
			for _, u := range blk.body {
				sb.WriteString(u.Text)
			}
			if raw := sb.String(); strings.Count(raw, "?") > 1 {
				for _, m := range scanMarkers(raw, true, false) {
					if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built &&
						spanBuildsText(markerTokens(raw[m.start+1:m.end-1])) {
						return true
					}
				}
			}
		}
	}
	return false
}

func isDotGluedCallArg(tokens []lexer.Token, first int) bool {
	before := previousSignificantTokenIndex(tokens, first-1)
	for before >= 0 && tokens[before].Text == "(" {
		name := previousSignificantTokenIndex(tokens, before-1)
		if name >= 0 && tokens[name].Type == lexer.TokenIdentifier {
			return IsDotGluedName(tokens, name)
		}
		before = previousSignificantTokenIndex(tokens, before-1)
	}
	return false
}

// markerMayBuild reports whether a `?name?` marker of SQL text whose use
// is not seen here may be lower where the text runs: one begun or ended
// at an end of the text, or at a piece that is not a literal, which what
// it is joined to there finishes (`x := "select ?nA"`, run as `x + "? as
// y"`; the SSL runner: nA). The name begins or ends with what is shown.
func markerMayBuild(tokens []lexer.Token, lower string) bool {
	return markerMayBuildDepth(tokens, lower, 0)
}

func markerMayBuildDepth(tokens []lexer.Token, lower string, depth int) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	inline := InlineBodyAt(tokens)
	var seenChain map[int]bool
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil && markerMayBuildDepth(b.body(), lower, depth+1) {
				return true
			}
			continue
		}
		if inner, ok := textCodeInnerTokens(tokens, i); ok {
			if markerMayBuildDepth(inner, lower, depth+1) {
				return true
			}
			continue
		}
		if seenChain[i] || t.Type != lexer.TokenString || !strings.Contains(t.Text, "?") {
			continue
		}
		c := sqlChainOf(tokens, i)
		markChainLiterals(&seenChain, c)
		if c.call != "" {
			continue
		}
		for _, m := range c.markers() {
			if !m.built {
				continue
			}
			for _, run := range strings.FieldsFunc(c.text[max(m.start, 0):min(m.end, len(c.text))], func(r rune) bool { return r >= 0x80 || !isIdentifierChar(byte(r)) }) {
				if run = strings.ToLower(run); strings.HasPrefix(lower, run) || strings.HasSuffix(lower, run) {
					return true
				}
			}
		}
	}
	return false
}

func flatNestedBodies(raw []lexer.Token, depth int) [][]lexer.Token {
	if depth >= maxNestedCodeBlockDepth {
		return nil
	}
	flat := make([]lexer.Token, len(raw))
	var nested [][]lexer.Token
	for i, t := range raw {
		switch {
		case t.Type == lexer.TokenCodeBlock:
			flat[i] = lexer.Token{Type: lexer.TokenPunctuation, Text: "{}", Line: t.Line, Column: t.Column, Offset: t.Offset}
			if b := readCodeBlock(t); b != nil {
				nested = append(nested, flatNestedBodies(b.body(), depth+1)...)
			}
		case t.Type == lexer.TokenString && !t.Unterminated && len(t.Text) > 2 && textArgument(raw, i) == textCode:
			// Keep a literal string placeholder so an outer ExecUdf("...") sees
			// a string literal, while its inner tokens are inspected separately.
			flat[i] = lexer.Token{Type: lexer.TokenString, Text: `""`, Line: t.Line, Column: t.Column, Offset: t.Offset}
			if inner, ok := textCodeInnerTokens(raw, i); ok {
				nested = append(nested, flatNestedBodies(inner, depth+1)...)
			}
		default:
			flat[i] = t
		}
	}
	return append([][]lexer.Token{flat}, nested...)
}

func flatCodeBlockBodies(tok lexer.Token, depth int) [][]lexer.Token {
	if depth >= maxNestedCodeBlockDepth {
		return nil
	}
	b := readCodeBlock(tok)
	if b == nil {
		return nil
	}
	return flatNestedBodies(b.body(), depth)
}

func builtinBuildsText(tokens []lexer.Token) bool {
	inline := InlineBodyAt(tokens)
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			for _, body := range flatCodeBlockBodies(t, 1) {
				if builtinBuildsText(body) {
					return true
				}
			}
			continue
		}
		if inner, ok := textCodeInnerTokens(tokens, i); ok {
			for _, body := range flatNestedBodies(inner, 1) {
				if builtinBuildsText(body) {
					return true
				}
			}
			continue
		}
		args, ok := textBuiltins[strings.ToLower(t.Text)]
		if !ok || t.Type != lexer.TokenIdentifier || followsMemberColon(tokens, i) || IsDotGluedName(tokens, i) {
			continue
		}
		open := nextSignificantToken(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		parts := callArguments(tokens, open)
		list := strings.EqualFold(t.Text, "GetInlineCode") // a list of names
		for _, a := range args {
			if a >= len(parts) {
				continue
			}
			for _, u := range parts[a] {
				if u.Type != lexer.TokenString && !(list && (u.Text == "{" || u.Text == "}" || u.Text == ",")) {
					return true
				}
			}
			if !list && len(parts[a]) != 1 {
				return true
			}
		}
	}
	return false
}

// codeBuiltins are the built-ins that run a code block or SQL text they
// are given, whose `?name?` placeholders read variables where it runs,
// with the argument it is: those whose parameter the reference gives as a
// block, or as SQL command text. ArrayCalc's SORT takes a comparison
// block (the SSL runner: 3 before, "Variable [nK] is undefined!" after
// renaming the variable a block passed in reads), and so does SortArray
// as its second argument, which the reference does not list (the runner
// sorts with it: 1, then "Variable [nK] is undefined!").
var codeBuiltins = map[string]int{
	"eval": 0, "aeval": 1, "aevala": 1, "ascan": 1, "ascanexact": 1, "arraycalc": 2, "sortarray": 1,
	"sqlexecute": 0, "getdataset": 0, "getdatasetex": 0, "getdatasetwithschemafromselect": 0,
	"getdatasetxmlfromselect": 0, "getnetdataset": 0, "getssldataset": 0, "lsearch": 0,
	"lselect": 0, "lselect1": 0, "lselectc": 0, "runsql": 0, "xmlexportsql": 0,
}

// RunsPassedCode reports whether one of codeBuiltins in tokens, a code
// block's body among them, runs a block or SQL text not written in its
// call: one held in a variable, passed in or returned, which may come
// from another script and read a variable of the code it runs under.
func RunsPassedCode(tokens []lexer.Token) bool {
	return runsPassedCodeDepth(tokens, 0)
}

func runsPassedCodeDepth(tokens []lexer.Token, depth int) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	inline := InlineBodyAt(tokens)
	var seenChain map[int]bool
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil && runsPassedCodeDepth(b.body(), depth+1) {
				return true
			}
			continue
		}
		if inner, ok := textCodeInnerTokens(tokens, i); ok {
			if runsPassedCodeDepth(inner, depth+1) {
				return true
			}
			continue
		}
		if t.Type == lexer.TokenRegionBody && strings.Contains(t.Text, "?") {
			for _, m := range scanMarkers(t.Text, true, false) {
				if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 && runsPassedCodeDepth(markerTokens(t.Text[m.start+1:m.end-1]), depth+1) {
					return true
				}
			}
			continue
		}
		if !seenChain[i] && t.Type == lexer.TokenString && strings.Contains(t.Text, "?") {
			c := sqlChainOf(tokens, i)
			markChainLiterals(&seenChain, c)
			for _, m := range c.markers() {
				if m.start >= 0 && m.end <= len(c.text) && m.end-m.start > 2 && !(m.quoted && c.call != "" && !m.unsure) {
					if runsPassedCodeDepth(markerTokens(c.text[m.start+1:m.end-1]), depth+1) {
						return true
					}
				}
			}
			continue
		}
		if t.Type == lexer.TokenIdentifier && !followsMemberColon(tokens, i) && !IsDotGluedName(tokens, i) {
			if args := codeStrings[strings.ToLower(t.Text)]; args != nil {
				if open := nextSignificantToken(tokens, i+1); open >= 0 && tokens[open].Text == "(" {
					parts := callArguments(tokens, open)
					for _, a := range args {
						if a < len(parts) && len(parts[a]) > 0 && !isSingleStaticLiteral(parts[a]) {
							return true
						}
					}
				}
				continue
			}
		}
		at, ok := codeBuiltins[strings.ToLower(t.Text)]
		if !ok || t.Type != lexer.TokenIdentifier || followsMemberColon(tokens, i) || IsDotGluedName(tokens, i) {
			continue
		}
		open := nextSignificantToken(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		parts := callArguments(tokens, open)
		// Only a name (a variable, a call, a member) may hold code from
		// elsewhere: literals written in the call, `NIL`, `("a")`, `{1}`,
		// `"a" + ""` or none at all, are no code from elsewhere (the SSL
		// runner gives the same before a hand rename and after).
		if at < len(parts) && holdsName(parts[at]) {
			return true
		}
	}
	return false
}

func isSingleStaticLiteral(tokens []lexer.Token) bool {
	if len(tokens) != 1 {
		return false
	}
	switch tokens[0].Type {
	case lexer.TokenString, lexer.TokenNumber:
		return true
	case lexer.TokenKeyword:
		return strings.EqualFold(tokens[0].Text, "NIL") || strings.EqualFold(tokens[0].Text, ".T.") || strings.EqualFold(tokens[0].Text, ".F.")
	}
	return false
}

// holdsName reports whether tokens hold an identifier.
func holdsName(tokens []lexer.Token) bool {
	for _, t := range tokens {
		if t.Type == lexer.TokenIdentifier {
			return true
		}
	}
	return false
}

// StringsMayName reports whether text built from the strings of tokens may
// be lower, a name in lower case: a word of one, or a name that the last
// word of one joined to what follows begins (`"nK" + LTrim(Str(n))` builds
// nK1) or the first word of one joined to what precedes ends (`s + "K"`).
func StringsMayName(tokens []lexer.Token, lower string) bool {
	return StringNamesOf(tokens).MayName(lower)
}

// StringNames is what StringsMayName asks of a file's strings, read once:
// the words in them, and the ends of the ones joined to other text.
type StringNames struct {
	words    map[string]bool
	endsOf   []string // a string's first word, joined to what precedes
	startsOf []string // a string's last word, joined to what follows
	cuts     []string // a string a built-in takes part of (`Left("nAx", 2)`)
}

// StringNamesOf reads the strings of tokens for StringsMayName.
func StringNamesOf(tokens []lexer.Token) StringNames {
	var n StringNames
	n.read(tokens, false, 0)
	for _, blk := range fetchedInlineBlocks(tokens) {
		n.addCodeWords(blk.body, 1)
		n.read(blk.body, true, 1)
		var sb strings.Builder
		for _, u := range blk.body {
			sb.WriteString(u.Text)
		}
		if raw := strings.ToLower(sb.String()); strings.Count(raw, "?") > 1 {
			for _, m := range scanMarkers(raw, true, false) {
				if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built {
					span := markerTokens(raw[m.start+1 : m.end-1])
					n.addCodeWords(span, 1)
					n.read(span, true, 1)
				}
			}
		}
	}
	if len(n.endsOf) > 1 {
		slices.Sort(n.endsOf)
		n.endsOf = slices.Compact(n.endsOf)
	}
	if len(n.startsOf) > 1 {
		slices.Sort(n.startsOf)
		n.startsOf = slices.Compact(n.startsOf)
	}
	if len(n.cuts) > 1 {
		slices.Sort(n.cuts)
		n.cuts = slices.Compact(n.cuts)
	}
	return n
}

// InlineBlocksBuildingText returns the lower-case names of :BEGININLINECODE
// blocks in tokens whose body builds or looks up variable names by text
// (e.g. GetByName(sKey) or SQL `?GetByName(sKey)?`).
func InlineBlocksBuildingText(tokens []lexer.Token) map[string]bool {
	var out map[string]bool
	for _, blk := range allInlineBlocks(tokens) {
		builds := BuildsText(blk.body)
		if !builds {
			var sb strings.Builder
			for _, u := range blk.body {
				sb.WriteString(u.Text)
			}
			if raw := sb.String(); strings.Count(raw, "?") > 1 {
				for _, m := range scanMarkers(raw, true, false) {
					if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 && !m.built &&
						spanBuildsText(markerTokens(raw[m.start+1:m.end-1])) {
						builds = true
						break
					}
				}
			}
		}
		if builds {
			if out == nil {
				out = map[string]bool{}
			}
			out[blk.name] = true
		}
	}
	return out
}

func fetchedInlineBlocks(tokens []lexer.Token) []inlineBlockBody {
	fetches := inlineFetches(tokens)
	if len(fetches) == 0 {
		return nil
	}
	var out []inlineBlockBody
	for _, blk := range allInlineBlocks(tokens) {
		for _, f := range fetches {
			if f.block == "" || f.block == blk.name {
				out = append(out, blk)
				break
			}
		}
	}
	return out
}

// read adds the strings of tokens, and those of the code of a `?...?`
// span in them (`"?ExecUdf('n' + 'A')?"`); deep, those of every string
// in them, as in a span's code.
func (n *StringNames) read(tokens []lexer.Token, deep bool, depth int) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	inline := InlineBodyAt(tokens)
	var seenChain map[int]bool
	for i, t := range tokens {
		if inline(tokenToRange(t).Start) {
			continue
		}
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil {
				n.read(b.body(), deep, depth+1)
			}
			continue
		}
		if t.Type != lexer.TokenString {
			if t.Type == lexer.TokenRegionBody {
				s := strings.ToLower(t.Text)
				if s != "" {
					inner := lexer.NewLexer(s).Tokenize()
					n.addCodeWords(inner, depth)
					if strings.Contains(s, "?") {
						for _, m := range scanMarkers(s, true, false) {
							if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && !m.built {
								span := markerTokens(s[m.start+1 : m.end-1])
								n.addCodeWords(span, depth+1)
								n.read(span, true, depth+1)
							}
						}
					}
					n.read(inner, true, depth+1)
				}
			}
			continue
		}
		s, ok := closedStringContent(t)
		if !ok || s == "" {
			continue
		}
		s = strings.ToLower(s)
		head := len(s) - len(strings.TrimLeftFunc(s, func(r rune) bool { return r < 0x80 && isIdentifierChar(byte(r)) }))
		tail := len(strings.TrimRightFunc(s, func(r rune) bool { return r < 0x80 && isIdentifierChar(byte(r)) }))
		before, after := previousSignificantTokenIndex(tokens, i-1), nextSignificantTokenIndex(tokens, i+1)
		if before >= 0 && tokens[before].Text == "+" && head > 0 {
			n.endsOf = append(n.endsOf, s[:head])
		} else if before >= 0 && (tokens[before].Text == "-" || tokens[before].Text == "+=" || tokens[before].Text == "-=") && head > 0 {
			n.endsOf = append(n.endsOf, s[:head])
		}
		if after >= 0 && tokens[after].Text == "+" && tail < len(s) {
			n.startsOf = append(n.startsOf, s[tail:])
		} else if after >= 0 && tokens[after].Text == "-" {
			trimmed := strings.TrimRight(s, " ")
			trimTail := len(strings.TrimRightFunc(trimmed, func(r rune) bool { return r < 0x80 && isIdentifierChar(byte(r)) }))
			if trimTail < len(trimmed) {
				n.startsOf = append(n.startsOf, trimmed[trimTail:])
			}
		}
		n.cut(tokens, i, s)
		inner := lexer.NewLexer(s).Tokenize()
		n.addCodeWords(inner, depth)
		if strings.Contains(s, "?") {
			for _, m := range scanMarkers(s, true, false) {
				if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && !m.built {
					span := markerTokens(s[m.start+1 : m.end-1])
					n.addCodeWords(span, depth+1)
					n.read(span, true, depth+1)
				}
			}
		}
		n.read(inner, true, depth+1)
		if !seenChain[i] && strings.Contains(s, "?") {
			if joined, count := joinedLiteralChain(tokens, i, &seenChain); count > 1 && strings.Count(joined, "?") > 1 {
				joined = strings.ToLower(joined)
				for _, m := range scanMarkers(joined, true, false) {
					if m.start >= 0 && m.end <= len(joined) && m.end-m.start > 2 && !m.built {
						span := markerTokens(joined[m.start+1 : m.end-1])
						n.addCodeWords(span, depth+1)
						n.read(span, true, depth+1)
					}
				}
			}
		}
	}
}

func (n *StringNames) addCodeWords(tokens []lexer.Token, depth int) {
	if depth >= maxNestedCodeBlockDepth {
		return
	}
	for _, u := range tokens {
		switch u.Type {
		case lexer.TokenIdentifier:
			if n.words == nil {
				n.words = map[string]bool{}
			}
			n.words[strings.ToLower(u.Text)] = true
		case lexer.TokenCodeBlock:
			if b := readCodeBlock(u); b != nil {
				n.addCodeWords(b.body(), depth+1)
			}
		}
	}
}

// cut reads a string, s in lower case, that a built-in gives part of or
// changes as its first argument: any part of it may be a name (the SSL
// runner: `GetByName(Left("nAx", 2))` reads nA), and StrTran or Replace
// with literal text puts its words in (`StrTran("nZ", "Z", "A")`, nA).
func (n *StringNames) cut(tokens []lexer.Token, i int, s string) {
	fn, parts := cutCall(tokens, i)
	switch fn {
	case "left", "right", "substr":
		n.cuts = append(n.cuts, s)
	case "strtran", "replace":
		literal := func(k int) (string, bool) {
			if k >= len(parts) {
				return "", k == 2 // StrTran(s, a) takes a out
			}
			if len(parts[k]) != 1 || parts[k][0].Type != lexer.TokenString {
				return "", false
			}
			v, ok := stringContent(parts[k][0])
			return strings.ToLower(v), ok
		}
		from, okFrom := literal(1)
		to, okTo := literal(2)
		if !okFrom || !okTo || from == "" {
			n.cuts = append(n.cuts, s)
			return
		}
		for _, u := range lexer.NewLexer(strings.ReplaceAll(s, from, to)).Tokenize() {
			if u.Type == lexer.TokenIdentifier {
				if n.words == nil {
					n.words = map[string]bool{}
				}
				n.words[u.Text] = true
			}
		}
	}
}

// cutCall gives, in lower case, the built-in that cuts or changes the
// string at i, its first argument alone (`Left("nAx", 2)`), with its
// arguments; "" when none does.
func cutCall(tokens []lexer.Token, i int) (string, [][]lexer.Token) {
	open := previousSignificantTokenIndex(tokens, i-1)
	if open < 1 || tokens[open].Text != "(" {
		return "", nil
	}
	call := previousSignificantTokenIndex(tokens, open-1)
	if call < 0 || tokens[call].Type != lexer.TokenIdentifier || memberAt(tokens, call) || IsDotGluedName(tokens, call) {
		return "", nil
	}
	parts := callArguments(tokens, open)
	if len(parts) == 0 || len(parts[0]) != 1 {
		return "", nil
	}
	switch fn := strings.ToLower(tokens[call].Text); fn {
	case "left", "right", "substr", "strtran", "replace":
		return fn, parts
	}
	return "", nil
}

// MayName reports whether text built from the strings may be lower.
func (n StringNames) MayName(lower string) bool {
	return n.words[lower] ||
		slices.ContainsFunc(n.cuts, func(c string) bool { return strings.Contains(c, lower) }) ||
		slices.ContainsFunc(n.endsOf, func(e string) bool { return strings.HasSuffix(lower, e) }) ||
		slices.ContainsFunc(n.startsOf, func(s string) bool { return strings.HasPrefix(lower, s) })
}

// callArguments returns the significant tokens of each argument of the
// call whose '(' is at open.
func callArguments(tokens []lexer.Token, open int) [][]lexer.Token {
	var inner []lexer.Token
	depth := 0
	for _, t := range tokens[open+1:] {
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		switch t.Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			if depth == 0 {
				return splitTopLevel(inner, ",")
			}
			depth--
		case ";":
			return nil
		}
		inner = append(inner, t)
	}
	return nil
}
