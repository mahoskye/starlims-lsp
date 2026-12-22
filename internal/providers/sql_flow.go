package providers

import (
	"slices"
	"sort"
	"strconv"
	"strings"
	"sync"

	"starlims-lsp/internal/lexer"
)

// quoteFlow follows, through a file, where text that may hold a quote
// goes, for the markers of SQL text whose quotes come from more than its
// own literals (SqlParamsSsl pairs quotes in the text that runs: a quote
// joined in from anywhere may put a marker in a quoted value, where it is
// text). Two sets of variables, by key (key):
//
//   - q: the variable's text may hold a quote no other quote of it pairs,
//     from a literal (`s := "select '"`), Chr(39), an array element, a
//     call whose text is not known here (a procedure, a method,
//     ExecFunction, GetRegion), a built-in given a quote (StrTran's
//     `"'"`) or another such variable;
//   - h: the variable's text may be joined after such a quote, or into a
//     variable that is, so that a marker in it stands in a quoted value.
//
// What an element or a member of a variable is given counts for the
// variable (`aS[1] += "'"`, `o:q := "'"`); so do a :DEFAULT, a
// :PARAMETERS default, AAdd, an assignment in a code block, what a call
// of a procedure of the file passes it and what a call gives a block's
// parameter. A variable whose text the file does not build (a parameter
// no call here passes text, a :PUBLIC another script sets) holds a value,
// taken to hold no quote. Read to a fixed point, around loops and in any
// order of statements: a statement is read again when a variable it reads
// or gives changes.
type quoteFlow struct {
	q, h map[string]bool
	// e: a quote was written into an element or member of the variable,
	// which every variable that holds the same array or object sees
	// (`b := a; b[1] := "'"`).
	e      map[string]bool
	scopes []flowScope
	// includes: the file brings in other scripts, whose variables it may
	// read; known: the names the file declares or assigns, and those of
	// the parameters of the code blocks being read.
	includes bool
	known    map[string]bool
	// foreign: the file calls a procedure it does not hold (one an
	// :INCLUDE brings in), which may give any variable any text: a
	// procedure sees its callers' variables (the SSL runner).
	foreign bool
	procs   map[string]int // a procedure of the file, in lower case → its scope
	// The statement being read, -1 when none; the statements that read or
	// give each variable; the variables changed since they were read.
	cur   int
	deps  map[string][]int
	dirty []string
	done  bool
	// at: the index the names of a code block's tokens stand at in the
	// file, -1 outside one.
	at int
	// levels: what level gave for a span once the flow is read, so that a
	// chain's nested arguments are read once, not once for each that holds
	// them.
	levels map[tokenSlice]levelRead
	// aliases: aliasVars's answer for each span read, so that nested
	// calls and lists are read once, not once for each that holds them.
	aliases map[tokenSlice][]int
}

// bracketTable holds, for each token of a slice, the index of the
// bracket that closes it, of the one it closes and of the one it stands
// in, each within its statement, -1 for none: read once a slice, so that
// reading nested brackets costs no more than reading them flat.
type bracketTable struct{ close, open, around []int }

// tables keeps the bracket tables of the last slices read, with the
// slices, so that their memory is not reused for others while kept.
var tables struct {
	sync.Mutex
	kept []keptTable
}

type keptTable struct {
	tokens []lexer.Token
	table  *bracketTable
}

// tokenSlice names a slice of tokens: its first token and its length.
type tokenSlice struct {
	first *lexer.Token
	n     int
}

// bracketsOf returns the slice's bracketTable.
func bracketsOf(tokens []lexer.Token) *bracketTable {
	if len(tokens) == 0 {
		return &bracketTable{}
	}
	tables.Lock()
	for k, kept := range tables.kept {
		if len(kept.tokens) == len(tokens) && &kept.tokens[0] == &tokens[0] {
			tables.kept[0], tables.kept[k] = kept, tables.kept[0]
			tables.Unlock()
			return kept.table
		}
	}
	tables.Unlock()
	n := len(tokens)
	b := &bracketTable{make([]int, n), make([]int, n), make([]int, n)}
	var open []int
	for j, t := range tokens {
		b.close[j], b.open[j], b.around[j] = -1, -1, -1
		if n := len(open); n > 0 {
			b.around[j] = open[n-1]
		}
		if t.Type != lexer.TokenPunctuation && t.Type != lexer.TokenOperator {
			continue
		}
		switch t.Text {
		case "(", "[", "{":
			open = append(open, j)
		case ")", "]", "}":
			if n := len(open); n > 0 {
				b.close[open[n-1]], b.open[j] = j, open[n-1]
				open = open[:n-1]
			}
		case ";":
			open, b.around[j] = open[:0], -1
		}
	}
	tables.Lock()
	tables.kept = append([]keptTable{{tokens, b}}, tables.kept[:min(len(tables.kept), 7)]...)
	tables.Unlock()
	return b
}

type levelRead struct {
	quotes  int
	unknown bool
}

// closeAt returns the index of the bracket that closes the one at open
// within its statement, -1 when none does.
func (f *quoteFlow) closeAt(tokens []lexer.Token, open int) int {
	return bracketsOf(tokens).close[open]
}

// eachTop calls at for each token of tokens[from:to] outside brackets,
// an opening bracket included, and steps over what it holds. A bracket
// that does not close before to, or a closing one with no opening, ends
// it: what follows is inside one.
func (f *quoteFlow) eachTop(tokens []lexer.Token, from, to int, at func(j int)) {
	c := bracketsOf(tokens).close
	for j := from; j < to; j++ {
		if t := tokens[j]; len(t.Text) == 1 && t.Type != lexer.TokenString && strings.Contains("([{)]}", t.Text) {
			if strings.Contains(")]}", t.Text) {
				return
			}
			at(j)
			if c[j] < 0 || c[j] >= to {
				return
			}
			j = c[j]
			continue
		}
		at(j)
	}
}

// argEnds is argumentEnds, stepping over nested brackets.
func (f *quoteFlow) argEnds(tokens []lexer.Token, open, closing int) []int {
	var ends []int
	f.eachTop(tokens, open+1, closing, func(j int) {
		if t := tokens[j]; t.Text == "," && (t.Type == lexer.TokenPunctuation || t.Type == lexer.TokenOperator) {
			ends = append(ends, j)
		}
	})
	return append(ends, closing)
}

// flowScope is a procedure: its tokens, the names it declares or takes,
// and its parameters in order.
type flowScope struct {
	from, to int
	own      map[string]bool
	params   []string
}

// key is the key of the variable name at token i: the name in lower case,
// with its procedure's index when the procedure declares or takes it.
func (f *quoteFlow) key(i int, name string) string {
	name = strings.ToLower(name)
	if f.at >= 0 {
		i = f.at
	}
	k := sort.Search(len(f.scopes), func(k int) bool { return f.scopes[k].from > i }) - 1
	if k >= 0 && i < f.scopes[k].to && f.scopes[k].own[name] {
		return name + "@" + strconv.Itoa(k)
	}
	return name
}

func (f *quoteFlow) isQ(k string) bool { f.dep(k); return f.q[k] }
func (f *quoteFlow) isH(k string) bool { f.dep(k); return f.h[k] }
func (f *quoteFlow) isE(k string) bool { f.dep(k); return f.e[k] }

func (f *quoteFlow) markE(k string) {
	if !f.done && !f.e[k] {
		f.e[k] = true
		f.dirty = append(f.dirty, k)
	}
	f.markQ(k)
}

func (f *quoteFlow) dep(k string) {
	if f.cur >= 0 {
		if d := f.deps[k]; len(d) == 0 || d[len(d)-1] != f.cur {
			f.deps[k] = append(d, f.cur)
		}
	}
}

func (f *quoteFlow) markQ(k string) {
	if !f.done && !f.q[k] {
		f.q[k] = true
		f.dirty = append(f.dirty, k)
	}
}

func (f *quoteFlow) markH(k string) {
	if !f.done && !f.h[k] {
		f.h[k] = true
		f.dirty = append(f.dirty, k)
	}
}

// quoteFlowOf returns the flow of tokens, kept for the last tokens read:
// a rename reads every chain of a file.
func quoteFlowOf(tokens []lexer.Token) *quoteFlow {
	if len(tokens) == 0 {
		return &quoteFlow{cur: -1, done: true, at: -1}
	}
	flows.Lock()
	defer flows.Unlock()
	for k, kept := range flows.kept {
		if len(kept.tokens) == len(tokens) && &kept.tokens[0] == &tokens[0] {
			flows.kept[0], flows.kept[k] = kept, flows.kept[0]
			return kept.flow
		}
	}
	f := &quoteFlow{q: map[string]bool{}, h: map[string]bool{}, e: map[string]bool{}, deps: map[string][]int{}, procs: map[string]int{}, known: map[string]bool{}, at: -1}
	f.readScopes(tokens)
	var stmts [][2]int
	start := 0
	for i, t := range tokens {
		if t.Text == ";" && t.Type == lexer.TokenPunctuation || t.Type == lexer.TokenEOF {
			stmts = append(stmts, [2]int{start, i})
			start = i + 1
		}
	}
	for i, s := range stmts {
		f.cur = i
		f.statement(tokens, s[0], s[1])
	}
	// The statements to read again, in rounds; a long one (`a := {v0, …,
	// v3000}`) waits until the others settle, so it is read once, not once
	// for each variable it reads.
	queued := make([]bool, len(stmts))
	var work, long []int
	for {
		for _, k := range f.dirty {
			for _, s := range f.deps[k] {
				if !queued[s] {
					queued[s] = true
					if stmts[s][1]-stmts[s][0] > longStatement {
						long = append(long, s)
					} else {
						work = append(work, s)
					}
				}
			}
		}
		f.dirty = f.dirty[:0]
		if len(work) == 0 {
			work, long = long, work[:0]
			if len(work) == 0 {
				break
			}
		}
		round := work
		work = nil
		for _, s := range round {
			queued[s] = false
			f.cur = s
			f.statement(tokens, stmts[s][0], stmts[s][1])
		}
	}
	f.cur, f.done, f.deps = -1, true, nil
	flows.kept = append([]keptFlow{{tokens, f}}, flows.kept[:min(len(flows.kept), 3)]...)
	return f
}

// readScopes finds the file's procedures, the names each declares or
// takes, and their parameters.
func (f *quoteFlow) readScopes(tokens []lexer.Token) {
	k := -1
	defer func() { f.foreign = callsForeign(tokens, f.procs, f.includes) }()
	for i, t := range tokens {
		if t.Type == lexer.TokenOperator && (t.Text == ":=" || t.Text == "+=" || t.Text == "-=") {
			if root := assignTarget(tokens, i); root >= 0 {
				f.known[strings.ToLower(tokens[root].Text)] = true
			}
		}
		if t.Type != lexer.TokenKeyword {
			continue
		}
		switch strings.ToUpper(t.Text) {
		case ":INCLUDE":
			f.includes = true
		case ":PUBLIC", ":DEFAULT":
			for j := i + 1; j < len(tokens) && tokens[j].Text != ";" && tokens[j].Type != lexer.TokenEOF; j++ {
				if tokens[j].Type == lexer.TokenIdentifier {
					f.known[strings.ToLower(tokens[j].Text)] = true
				}
			}
		case ":PROCEDURE":
			if k >= 0 && f.scopes[k].to == len(tokens) {
				f.scopes[k].to = i
			}
			f.scopes = append(f.scopes, flowScope{from: i, to: len(tokens), own: map[string]bool{}})
			k = len(f.scopes) - 1
			if name := nextSignificantTokenIndex(tokens, i+1); name >= 0 && tokens[name].Type == lexer.TokenIdentifier {
				f.procs[strings.ToLower(tokens[name].Text)] = k
			}
		case ":ENDPROC":
			if k >= 0 && f.scopes[k].to == len(tokens) {
				f.scopes[k].to = i
			}
		case ":PARAMETERS", ":DECLARE":
			if k < 0 || i >= f.scopes[k].to {
				for j := i + 1; j < len(tokens) && tokens[j].Text != ";" && tokens[j].Type != lexer.TokenEOF; j++ {
					if tokens[j].Type == lexer.TokenIdentifier {
						f.known[strings.ToLower(tokens[j].Text)] = true
					}
				}
				continue
			}
			params := strings.EqualFold(t.Text, ":PARAMETERS") && f.scopes[k].params == nil
			expect := true
			for j := i + 1; j < len(tokens) && tokens[j].Text != ";" && tokens[j].Type != lexer.TokenEOF; j++ {
				switch u := tokens[j]; {
				case u.Text == ",":
					expect = true
				case expect && u.Type == lexer.TokenIdentifier:
					name := strings.ToLower(u.Text)
					f.scopes[k].own[name], f.known[name] = true, true
					if params {
						f.scopes[k].params = append(f.scopes[k].params, name)
					}
					expect = false
				case u.Type != lexer.TokenWhitespace && u.Type != lexer.TokenComment:
					expect = false
				}
			}
		}
	}
}

// flows keeps the last flows read, the latest first, with the tokens each
// was read from, so their memory is not reused for other tokens while it
// is kept: a code block's string has its own.
var flows struct {
	sync.Mutex
	kept []keptFlow
}

type keptFlow struct {
	tokens []lexer.Token
	flow   *quoteFlow
}

// statement reads the statement in tokens[from:to]: each assignment in
// it, wherever it stands (`b := {|x| s := "'"}`, `:PARAMETERS sQ :=
// "'"`), a :DEFAULT, and the parameters of its blocks.
func (f *quoteFlow) statement(tokens []lexer.Token, from, to int) {
	first := nextSignificantTokenIndex(tokens, from)
	if first < 0 || first >= to {
		return
	}
	if strings.EqualFold(tokens[first].Text, ":DEFAULT") && tokens[first].Type == lexer.TokenKeyword {
		name := nextSignificantTokenIndex(tokens, first+1)
		if comma := nextSignificantTokenIndex(tokens, name+1); name > 0 && comma > 0 && comma < to && tokens[name].Type == lexer.TokenIdentifier && tokens[comma].Text == "," {
			f.level(tokens, comma+1, to, f.key(name, tokens[name].Text), false)
		}
		return
	}
	lead := false
	for j := first; j < to; j++ {
		if tokens[j].Type != lexer.TokenOperator || tokens[j].Text != ":=" && tokens[j].Text != "+=" && tokens[j].Text != "-=" {
			continue
		}
		root := assignTarget(tokens, j)
		if root < 0 {
			continue
		}
		holder, plusEq := f.key(root, tokens[root].Text), tokens[j].Text != ":="
		end := to
		if root != first {
			end = valueEnd(tokens, j+1, to)
		} else {
			lead = true
		}
		var q int
		var u bool
		// An array literal assigned whole: each element is held by the target.
		if open := nextSignificantTokenIndex(tokens, j+1); open >= 0 && open < end && tokens[open].Text == "{" && root == first {
			if closing := f.closeAt(tokens, open); closing > 0 && nextSignificantTokenIndex(tokens, closing+1) >= to {
				q, u = f.level(tokens, open+1, closing, holder, true)
			} else {
				q, u = f.level(tokens, j+1, end, holder, plusEq)
			}
		} else {
			q, u = f.level(tokens, j+1, end, holder, plusEq)
		}
		// Written into an element or a member: every alias sees it.
		if (u || q%2 == 1) && previousSignificantTokenIndex(tokens, j-1) != root {
			f.markE(holder)
		}
		// What holds the same array or object: `b := a`, `b := {a}`,
		// `a := b[1]`, `o:a := a`.
		f.alias(holder, tokens, j+1, end)
	}
	if !lead {
		// After a statement keyword (`:RETURN DoProc(…)`, `:IF …`); a
		// list of names (:DECLARE) is no text.
		if tokens[first].Type == lexer.TokenKeyword && strings.HasPrefix(tokens[first].Text, ":") {
			if !expressionKeywords[strings.ToUpper(tokens[first].Text)] {
				f.forBounds(tokens, first, to)
				first = to
			} else {
				first = nextSignificantTokenIndex(tokens, first+1)
			}
		}
		if first >= 0 && first < to {
			f.level(tokens, first, to, "", false)
		}
	}
	for j := first; j < to; j++ {
		if tokens[j].Type == lexer.TokenCodeBlock {
			f.block(tokens, j)
		}
	}
}

// forBounds reads the expressions after :TO and :STEP of a :FOR
// statement at tokens[first:to] (`:FOR i := 1 :TO DoProc("Use", {s})`).
func (f *quoteFlow) forBounds(tokens []lexer.Token, first, to int) {
	if !strings.EqualFold(tokens[first].Text, ":FOR") {
		return
	}
	for j := first + 1; j < to; j++ {
		if t := tokens[j]; t.Type == lexer.TokenKeyword && (strings.EqualFold(t.Text, ":TO") || strings.EqualFold(t.Text, ":STEP")) {
			end := j + 1
			for end < to && !(tokens[end].Type == lexer.TokenKeyword && strings.HasPrefix(tokens[end].Text, ":")) {
				end++
			}
			f.level(tokens, j+1, end, "", false)
		}
	}
}

// alias marks holder and the variables a value of tokens[from:to] holds
// the same array or object as (aliasVars): a quote written into an
// element of one is in all of them.
func (f *quoteFlow) alias(holder string, tokens []lexer.Token, from, to int) {
	for _, v := range f.aliasVars(tokens, from, to) {
		names := []string{tokens[v].Text}
		if tokens[v].Type == lexer.TokenString {
			// Code text, or the name GetByName reads: the names in it.
			names = names[:0]
			for _, t := range lexer.NewLexer(literalContent(tokens[v])).Tokenize() {
				if t.Type == lexer.TokenIdentifier {
					names = append(names, t.Text)
				}
			}
		}
		for _, name := range names {
			other := f.key(v, name)
			if f.isE(holder) {
				f.markE(other)
			}
			if f.isE(other) {
				f.markE(holder)
			}
		}
	}
}

// block reads the code block at tokens[j]: the assignments of its body,
// and its parameters as taking what the call it is given passes
// (`AEval(aQ, {|c| s := c})`). Its names stand at j in the file.
func (f *quoteFlow) block(tokens []lexer.Token, j int) {
	text := tokens[j].Text
	open := strings.IndexByte(text, '|')
	if open < 0 {
		return
	}
	length := strings.IndexByte(text[open+1:], '|')
	if length < 0 {
		return
	}
	outer := f.at
	if outer < 0 {
		f.at = j
	}
	defer func() { f.at = outer }()
	// The block's parameters are names of its own (`{|x| x}`) while its
	// body is read.
	params := lexer.NewLexer(text[open+1 : open+1+length]).Tokenize()
	for _, p := range params {
		if name := strings.ToLower(p.Text); p.Type == lexer.TokenIdentifier && !f.known[name] {
			f.known[name] = true
			defer delete(f.known, name)
		}
	}
	body := lexer.NewLexer(strings.TrimSuffix(text[open+length+2:], "}")).Tokenize()
	f.statement(body, 0, len(body)-1)
	// A block kept, or given to code not seen here, runs with what that
	// code gives it (`b := {|x| q := x}; Eval(b, "'")`): code that runs
	// it so is foreign (callsForeign), and every variable unknown.
	call := bracketsOf(tokens).around[j]
	name := -1
	if call >= 0 && tokens[call].Text == "(" {
		name = previousSignificantTokenIndex(tokens, call-1)
	}
	closing := -1
	if name >= 0 && tokens[name].Type == lexer.TokenIdentifier && !memberAt(tokens, name) && sslFunctionNames()[strings.ToLower(tokens[name].Text)] {
		closing = f.closeAt(tokens, call)
	}
	if closing < 0 {
		return
	}
	for _, p := range params {
		if p.Type != lexer.TokenIdentifier {
			continue
		}
		param, from := f.key(j, p.Text), call+1
		f.at = outer
		for _, end := range f.argEnds(tokens, call, closing) {
			if end < j || from > j {
				f.level(tokens, from, end, param, false)
				f.alias(param, tokens, from, end)
			}
			from = end + 1
		}
		if outer < 0 {
			f.at = j
		}
	}
}

// aliasVars returns the variables a value of tokens[from:to] holds the
// same array or object as: the value is one variable, or an array literal
// of such, with subscripts or members (`a`, `b[1]`, `o:a`, `{a, 1}[1]`),
// or a call that may give one back. A string is code a call runs, or a
// name it reads, whose names count (`ExecUdf("a")`, `GetByName("a")`).
func (f *quoteFlow) aliasVars(tokens []lexer.Token, from, to int) []int {
	if from >= len(tokens) {
		return nil
	}
	key := tokenSlice{&tokens[from], to - from}
	if out, ok := f.aliases[key]; ok {
		return out
	}
	out := f.readAliases(tokens, from, to)
	if f.aliases == nil {
		f.aliases = map[tokenSlice][]int{}
	}
	f.aliases[key] = out
	return out
}

// readAliases is aliasVars, read.
func (f *quoteFlow) readAliases(tokens []lexer.Token, from, to int) []int {
	first := nextSignificantTokenIndex(tokens, from)
	if first < 0 || first >= to {
		return nil
	}
	if tokens[first].Text == "{" {
		closing := f.closeAt(tokens, first)
		if closing < 0 || !f.accessOnly(tokens, closing+1, to) {
			return nil
		}
		var out []int
		from := first + 1
		for _, end := range f.argEnds(tokens, first, closing) {
			out = append(out, f.aliasVars(tokens, from, end)...)
			from = end + 1
		}
		return out
	}
	// A group gives what it holds (`(a)`, `(c[1])`).
	if tokens[first].Text == "(" {
		if closing := f.closeAt(tokens, first); closing > 0 && f.accessOnly(tokens, closing+1, to) {
			return f.aliasVars(tokens, first+1, closing)
		}
		return nil
	}
	if tokens[first].Type != lexer.TokenIdentifier || memberAt(tokens, first) {
		return nil
	}
	// A call may give back an array it is given (`IIf(b, a, {})`,
	// `DoProc("Id", {a})`, `Eval({|x| x}, a)`), and GetByName the one it
	// names.
	if open := nextSignificantTokenIndex(tokens, first+1); open > 0 && open < to && tokens[open].Text == "(" {
		closing := f.closeAt(tokens, open)
		if after := nextSignificantTokenIndex(tokens, closing+1); closing < 0 || after >= 0 && after < to {
			return nil
		}
		fn := strings.ToLower(tokens[first].Text)
		code := codeStrings[fn]
		if fn == "getbyname" {
			code = []int{0}
		}
		var out []int
		from := open + 1
		for n, end := range f.argEnds(tokens, open, closing) {
			switch {
			case code != nil:
				for k := from; slices.Contains(code, n) && k < end; k++ {
					if tokens[k].Type == lexer.TokenString {
						out = append(out, k)
					}
				}
			case fn != "iif" || n > 0:
				out = append(out, f.aliasVars(tokens, from, end)...)
			}
			from = end + 1
		}
		return out
	}
	if !f.accessOnly(tokens, first+1, to) {
		return nil
	}
	return []int{first}
}

// accessOnly reports whether tokens[from:to] are only subscripts and
// members (`[1]`, `:a`).
func (f *quoteFlow) accessOnly(tokens []lexer.Token, from, to int) bool {
	for j := from; j < to; j++ {
		switch t := tokens[j]; {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment:
		case t.Text == "[":
			if j = f.closeAt(tokens, j); j < 0 {
				return false
			}
		case t.Text == ":" && t.Type == lexer.TokenPunctuation:
			if next := nextSignificantTokenIndex(tokens, j+1); next < 0 || tokens[next].Type != lexer.TokenIdentifier {
				return false
			} else {
				j = next
			}
		default:
			return false
		}
	}
	return true
}

// assignTarget returns the index of the variable an assignment operator at
// op gives text to: `s`, `aS[1]`, `o:s`; -1 when it is none.
func assignTarget(tokens []lexer.Token, op int) int {
	j := previousSignificantTokenIndex(tokens, op-1)
	for j >= 0 {
		switch t := tokens[j]; {
		case t.Text == "]" && t.Type == lexer.TokenPunctuation:
			depth := 0
		back:
			for ; j >= 0; j-- {
				switch tokens[j].Text {
				case "]":
					depth++
				case "[":
					if depth--; depth == 0 {
						break back
					}
				case ";":
					return -1
				}
			}
			if j < 0 {
				return -1
			}
			j = previousSignificantTokenIndex(tokens, j-1)
		case t.Type == lexer.TokenIdentifier:
			colon := previousSignificantTokenIndex(tokens, j-1)
			if colon < 0 || tokens[colon].Text != ":" || tokens[colon].Type != lexer.TokenPunctuation {
				return j
			}
			j = previousSignificantTokenIndex(tokens, colon-1)
		default:
			return -1
		}
	}
	return -1
}

// valueEnd returns where the value an assignment inside a statement gives
// ends: at the `,`, bracket, `|` or `;` that ends its level, or a keyword.
func valueEnd(tokens []lexer.Token, from, to int) int {
	depth := 0
	for j := from; j < to; j++ {
		t := tokens[j]
		if t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") && depth == 0 {
			return j
		}
		if t.Type != lexer.TokenPunctuation && t.Type != lexer.TokenOperator {
			continue
		}
		switch t.Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			if depth == 0 {
				return j
			}
			depth--
		case ",", "|":
			if depth == 0 {
				return j
			}
		}
	}
	return to
}

// level reads tokens[from:to], one bracket level: its items, split at
// `,`, each a chain of operands joined by `+` or `-`. With a holder, the
// items are the text the holder is assigned (each an element, when there
// are several), added to its own with plusEq. It returns the quotes of
// its text and whether some of its text is not known.
func (f *quoteFlow) level(tokens []lexer.Token, from, to int, holder string, plusEq bool) (quotes int, unknown bool) {
	if f.done && holder == "" && from < len(tokens) {
		key := tokenSlice{&tokens[from], to - from}
		if r, ok := f.levels[key]; ok {
			return r.quotes, r.unknown
		}
		if f.levels == nil {
			f.levels = map[tokenSlice]levelRead{}
		}
		defer func() { f.levels[key] = levelRead{quotes, unknown} }()
	}
	var vars []string // every variable read anywhere in the items
	itemStart := from
	flushItem := func(end int) {
		q, u := f.chain(tokens, itemStart, end, holder, plusEq, &vars)
		quotes += q
		unknown = unknown || u
		itemStart = end + 1
	}
	f.eachTop(tokens, from, to, func(j int) {
		if t := tokens[j]; t.Text == "," && t.Type == lexer.TokenPunctuation {
			flushItem(j)
		}
	})
	flushItem(to)
	if holder != "" && f.isH(holder) {
		for _, v := range vars {
			f.markH(v)
		}
	}
	return quotes, unknown
}

// chain reads one chain, tokens[from:to], marking its variables and its
// holder, and appends the variables it reads to vars.
func (f *quoteFlow) chain(tokens []lexer.Token, from, to int, holder string, plusEq bool, vars *[]string) (quotes int, unknown bool) {
	unknown = plusEq && f.isQ(holder) // what the holder held before
	opStart := from
	operand := func(end int) {
		q, u, v := f.operand(tokens, opStart, end, vars)
		if v != "" && (unknown || quotes%2 == 1) {
			f.markH(v) // after a quote no quote before it pairs
		}
		quotes += q
		unknown = unknown || u
		opStart = end + 1
	}
	f.eachTop(tokens, from, to, func(j int) {
		if t := tokens[j]; (t.Text == "+" || t.Text == "-") && t.Type == lexer.TokenOperator {
			operand(j)
		}
	})
	operand(to)
	if holder != "" && (unknown || quotes%2 == 1) {
		f.markQ(holder)
	}
	return quotes, unknown
}

// operand reads one operand, tokens[from:to]: the quotes of its text,
// whether its text is not known, and the variable it is, if it is one
// (`s`, `aR[1]`, `o:s`).
func (f *quoteFlow) operand(tokens []lexer.Token, from, to int, vars *[]string) (quotes int, unknown bool, variable string) {
	// Its significant tokens outside brackets, an opening one included:
	// what a bracket holds is read once, by that bracket's own reading.
	var sig []int
	f.eachTop(tokens, from, to, func(j int) {
		if t := tokens[j]; t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			sig = append(sig, j)
		}
	})
	if len(sig) == 0 {
		return 0, false, ""
	}
	head := tokens[sig[0]]
	switch {
	case len(sig) == 1 && head.Type == lexer.TokenString:
		return strings.Count(literalContent(head), "'"), false, ""
	case head.Type == lexer.TokenString && tokens[sig[1]].Text == "[":
		// Part of a literal (`"'x"[1]`) may be its quote.
		if closing := f.closeAt(tokens, sig[1]); closing > 0 {
			f.level(tokens, sig[1]+1, closing, "", false)
		}
		return 0, strings.Contains(literalContent(head), "'"), ""
	case head.Type == lexer.TokenIdentifier && len(sig) > 1 && tokens[sig[1]].Text == "(" && !memberAt(tokens, sig[0]):
		return f.call(tokens, sig[0], sig[1], to, vars)
	case head.Type == lexer.TokenIdentifier && !memberAt(tokens, sig[0]):
		name := f.key(sig[0], head.Text)
		*vars = append(*vars, name)
		for _, j := range sig[1:] {
			if tokens[j].Text == "[" {
				closing := f.closeAt(tokens, j)
				if closing < 0 {
					break
				}
				f.level(tokens, j+1, closing, "", false)
			}
		}
		// A variable the file never declares or gives text may be a
		// caller's or an included script's, which may hold any; so may any
		// variable, when the file runs a procedure it does not hold.
		unknown := f.foreign || !f.known[strings.ToLower(head.Text)]
		// A member's text is the variable's, or a method's.
		return 0, unknown || f.isQ(name) || memberCalls(tokens, sig), name
	case head.Text == "(" || head.Text == "{":
		if closing := f.closeAt(tokens, sig[0]); closing > 0 {
			q, u := f.level(tokens, sig[0]+1, closing, "", false)
			return q, u || head.Text == "{" && q%2 == 1, ""
		}
	}
	// Any other operand: read what it holds for its variables, each
	// bracket once (reading those inside each enclosing one again took
	// 2^n readings for `1 * (1 * (…))`).
	for _, j := range sig {
		if tokens[j].Text == "(" || tokens[j].Text == "[" || tokens[j].Text == "{" {
			if closing := f.closeAt(tokens, j); closing > 0 {
				f.level(tokens, j+1, closing, "", false)
			}
		}
	}
	return 0, false, ""
}

// call reads a call operand: the name at tokens[name], its `(` at open.
func (f *quoteFlow) call(tokens []lexer.Token, name, open, to int, vars *[]string) (quotes int, unknown bool, variable string) {
	closing := f.closeAt(tokens, open)
	if closing < 0 || closing >= to {
		return 0, true, ""
	}
	fn := strings.ToLower(tokens[name].Text)
	// One branch is an IIf's text (`IIf(b, "'y' as c, ", "")`); each
	// argument is read once, or nested IIfs read theirs 2^n times.
	if fn == "iif" && !memberAt(tokens, name) {
		ends := f.argEnds(tokens, open, closing)
		from, qs, us := open+1, [3]int{}, [3]bool{}
		for n, end := range ends {
			q, u := f.level(tokens, from, end, "", false)
			if n < 3 {
				qs[n], us[n] = q, u
			}
			from = end + 1
		}
		if len(ends) != 3 || us[1] || us[2] || qs[1]%2 != qs[2]%2 {
			return 0, true, ""
		}
		return qs[1] % 2, false, ""
	}
	// What a call of a procedure of the file passes, its parameters hold
	// (`RunQ(s)`, `DoProc("RunQ", {s})`). Each argument is read once, as
	// what it gives: read again for the call, nested calls read theirs
	// 2^n times.
	if k, ok := f.procs[fn]; ok && !memberAt(tokens, name) && !sslFunctionNames()[fn] {
		f.pass(tokens, k, open, closing)
		return 0, true, ""
	}
	if (fn == "doproc" || fn == "execfunction") && !memberAt(tokens, name) {
		f.dispatch(tokens, open, closing)
		return 0, true, ""
	}
	q, u := f.level(tokens, open+1, closing, "", false)
	// A variable given text by name (`SetByName("q", Chr(39))`,
	// CreateLocal, CreatePublic), and code
	// run from a string (`ExecUdf("q := Chr(39)")`, LCase's branches,
	// LimsType's), are statements too.
	if lit := nextSignificantTokenIndex(tokens, open+1); byName[fn] && lit > 0 && tokens[lit].Type == lexer.TokenString {
		content := literalContent(tokens[lit])
		if comma := nextSignificantTokenIndex(tokens, lit+1); comma > 0 && tokens[comma].Text == "," && isUserDefinedIdentifier(content) {
			f.level(tokens, comma+1, closing, f.key(lit, content), false)
		}
	}
	if at, ok := codeStrings[fn]; ok {
		from := open + 1
		for n, end := range f.argEnds(tokens, open, closing) {
			lit := nextSignificantTokenIndex(tokens, from)
			from = end + 1
			if !slices.Contains(at, n) || lit < 0 || tokens[lit].Type != lexer.TokenString || nextSignificantTokenIndex(tokens, lit+1) != end {
				continue
			}
			outer := f.at
			if outer < 0 {
				f.at = lit
			}
			code := lexer.NewLexer(literalContent(tokens[lit])).Tokenize()
			f.statement(code, 0, len(code)-1)
			f.at = outer
		}
	}
	switch {
	case quoteKeepers[fn] && !memberAt(tokens, name) && len(f.argEnds(tokens, open, closing)) == 1:
		return q, u, "" // its text has the quotes it is given (`Upper("'y'")`)
	case fn == "chr":
		arg := nextSignificantTokenIndex(tokens, open+1)
		if arg >= 0 && tokens[arg].Type == lexer.TokenNumber && nextSignificantTokenIndex(tokens, arg+1) == closing {
			if quoteCode(tokens[arg]) {
				return 1, false, ""
			}
			return 0, false, ""
		}
		return 0, true, ""
	case !sslFunctionNames()[fn] || mayRunCode(tokens, name) || textOfAnother[fn]:
		return 0, true, "" // text this file does not show
	}
	// An array a built-in adds a quote to holds it (`AAdd(aQ, "'")`), and
	// an array it adds is held by it too (`AAdd(c, a)`).
	if arr := nextSignificantTokenIndex(tokens, open+1); arrayFillers[fn] && arr > 0 && tokens[arr].Type == lexer.TokenIdentifier {
		if u || q%2 == 1 {
			f.markE(f.key(arr, tokens[arr].Text))
		}
		if ends := f.argEnds(tokens, open, closing); len(ends) > 1 {
			f.alias(f.key(arr, tokens[arr].Text), tokens, ends[0]+1, ends[1])
		}
	}
	// A decoder may make a quote of text that holds none (`UrlDecode("%27")`).
	if decoders[fn] {
		return 0, true, ""
	}
	// A built-in given a quote may give it back anywhere (StrTran, SubStr),
	// in the text of its other arguments too.
	// A quote in a group, an array or a call among them reaches q or u.
	quoted := false
	f.eachTop(tokens, open+1, closing, func(j int) {
		quoted = quoted || tokens[j].Type == lexer.TokenString && strings.Contains(literalContent(tokens[j]), "'")
	})
	if u || q > 0 || quoted {
		for j := open + 1; j < closing; j++ {
			if tokens[j].Type == lexer.TokenIdentifier && !memberAt(tokens, j) {
				if next := nextSignificantTokenIndex(tokens, j+1); next < 0 || tokens[next].Text != "(" {
					f.markH(f.key(j, tokens[j].Text))
				}
			}
		}
		return 0, true, ""
	}
	return 0, false, ""
}

// dispatch reads a DoProc or ExecFunction call, its `(` at open: each
// argument once. A procedure of the file it names takes its list (an
// ExecFunction names a script's procedure last, `App.Main.Use`: this
// file's, perhaps). One named by text built or held may be any script's:
// the file is foreign (callsForeign), and every variable unknown.
func (f *quoteFlow) dispatch(tokens []lexer.Token, open, closing int) {
	ends := f.argEnds(tokens, open, closing)
	if len(ends) == 0 {
		return
	}
	f.level(tokens, open+1, ends[0], "", false)
	k := -1
	if lit := nextSignificantTokenIndex(tokens, open+1); lit >= 0 && tokens[lit].Type == lexer.TokenString && nextSignificantTokenIndex(tokens, lit+1) == ends[0] {
		target := strings.ToLower(literalContent(tokens[lit]))
		if strings.EqualFold(tokens[previousSignificantTokenIndex(tokens, open-1)].Text, "execfunction") {
			target = target[strings.LastIndexByte(target, '.')+1:]
		}
		if kk, ok := f.procs[target]; ok {
			k = kk
		}
	}
	for n := 1; n < len(ends); n++ {
		from := ends[n-1] + 1
		list, end := nextSignificantTokenIndex(tokens, from), -1
		if n == 1 && list >= 0 && tokens[list].Text == "{" {
			if e := f.closeAt(tokens, list); e > 0 && nextSignificantTokenIndex(tokens, e+1) == ends[n] {
				end = e
			}
		}
		switch {
		case n == 1 && end > 0 && k >= 0:
			f.pass(tokens, k, list, end)
		default:
			f.level(tokens, from, ends[n], "", false)
			if n == 1 && k >= 0 {
				// A list held elsewhere may hold anything.
				for _, p := range f.scopes[k].params {
					f.markQ(p + "@" + strconv.Itoa(k))
				}
			}
		}
	}
}

// pass reads the arguments of a call of the procedure of scope k, in the
// brackets at open and closing, as given to its parameters in order.
func (f *quoteFlow) pass(tokens []lexer.Token, k, open, closing int) {
	params, from := f.scopes[k].params, open+1
	for n, end := range f.argEnds(tokens, open, closing) {
		if n >= len(params) {
			f.level(tokens, from, end, "", false)
			from = end + 1
			continue
		}
		f.level(tokens, from, end, params[n]+"@"+strconv.Itoa(k), false)
		f.alias(params[n]+"@"+strconv.Itoa(k), tokens, from, end)
		from = end + 1
	}
}

// byName are the built-ins that give a variable they name text.
var byName = map[string]bool{"setbyname": true, "createlocal": true, "createpublic": true}

// codeStrings are the built-ins that run a string they are given as
// code, with the arguments that are code.
var codeStrings = map[string][]int{"execudf": {0}, "lcase": {1, 2}, "limstype": {0}}

// quoteKeepers are the built-ins whose text is the one text they are
// given, its case or its ends changed.
var quoteKeepers = map[string]bool{"upper": true, "lower": true, "alltrim": true, "ltrim": true, "trim": true}

// decoders are the built-ins whose text decodes the text they are given.
var decoders = map[string]bool{"urldecode": true, "htmldecode": true, "fromjson": true, "fromxml": true, "mimedecode": true}

// callsForeign reports whether tokens run code the file does not hold,
// which sees the file's variables and may give them any text (the SSL
// runner: `ExecFunction("App.Lib.SetQ")`, `DoProc("App.Lib.SetQ")`, a
// constructor or a method of a class of another script, and Base:'s or
// an inherited Me:'s, set the caller's q): ExecFunction or DoProc of
// another script's procedure, or of a target that is not one string;
// RunDS; CreateUdObject; ExecInternal; any method; a code string that
// calls, or that is not one string; a block that is not written in its
// call; and, where the file brings in other scripts, a procedure called
// by name or by DoProc that the file does not hold. Code blocks are read
// too.
func callsForeign(tokens []lexer.Token, procs map[string]int, includes bool) bool {
	return callsForeignDepth(tokens, tokens, procs, includes, 0)
}

func callsForeignDepth(fileTokens, tokens []lexer.Token, procs map[string]int, includes bool, depth int) bool {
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
			if b := readCodeBlock(t); b != nil && callsForeign(b.body(), procs, includes) {
				return true
			}
			if b := readCodeBlock(t); b != nil && inlineCodeCallsForeign(fileTokens, b.body(), procs, includes, depth+1) {
				return true
			}
			continue
		}
		if t.Type == lexer.TokenRegionBody && strings.Count(t.Text, "?") > 1 && strings.ContainsAny(t.Text, "(:") {
			for _, m := range scanMarkers(t.Text, true, false) {
				if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 && callsForeignDepth(fileTokens, markerTokens(t.Text[m.start+1:m.end-1]), procs, includes, depth+1) {
					return true
				}
			}
			continue
		}
		// A `?...?` span of SQL text is code SQLExecute runs
		// (`"select ?o:Set()? as y"`).
		if s, ok := stringContent(t); ok && strings.Count(s, "?") > 1 && strings.ContainsAny(s, "(:") {
			for _, m := range scanMarkers(s, true, false) {
				if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && callsForeignDepth(fileTokens, lexer.NewLexer(s[m.start+1:m.end-1]).Tokenize(), procs, includes, depth+1) {
					return true
				}
			}
		}
		if s, ok := closedStringContent(t); ok && strings.ContainsAny(s, "\n\r") && strings.Count(s, "?") > 1 && strings.ContainsAny(s, "(:") {
			for _, m := range scanMarkers(s, true, false) {
				if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 && callsForeignDepth(fileTokens, lexer.NewLexer(s[m.start+1:m.end-1]).Tokenize(), procs, includes, depth+1) {
					return true
				}
			}
		}
		if !seenChain[i] && t.Type == lexer.TokenString && strings.Contains(t.Text, "?") {
			if joined, count := joinedLiteralChain(tokens, i, &seenChain); count > 1 && strings.Count(joined, "?") > 1 && strings.ContainsAny(joined, "(:") {
				for _, m := range scanMarkers(joined, true, false) {
					if m.start >= 0 && m.end <= len(joined) && m.end-m.start > 2 &&
						callsForeignDepth(fileTokens, markerTokens(joined[m.start+1:m.end-1]), procs, includes, depth+1) {
						return true
					}
				}
			}
		}
		if t.Type != lexer.TokenIdentifier {
			continue
		}
		open := nextSignificantTokenIndex(tokens, i+1)
		if open < 0 || tokens[open].Text != "(" {
			continue
		}
		if IsDotGluedName(tokens, i) {
			continue
		}
		if memberAt(tokens, i) {
			return true
		}
		fn := strings.ToLower(t.Text)
		if _, own := procs[fn]; own {
			continue
		}
		at, block := codeBuiltins[fn]
		block = block && (at > 0 || fn == "eval") // a block's, not SQL's
		var parts [][]lexer.Token
		if codeStrings[fn] != nil || block || fn == "getinlinecode" {
			parts = callArguments(tokens, open)
		}
		lit := nextSignificantTokenIndex(tokens, open+1)
		target, literal := "", lit > 0 && tokens[lit].Type == lexer.TokenString
		if after := nextSignificantTokenIndex(tokens, lit+1); literal && after > 0 && (tokens[after].Text == "," || tokens[after].Text == ")") {
			target = strings.ToLower(literalContent(tokens[lit]))
		} else {
			literal = false
		}
		switch {
		case fn == "getinlinecode":
			want := ""
			if len(parts) > 0 {
				if name, ok := oneString(parts[0]); ok {
					want = strings.ToLower(name)
				}
			}
			for _, blk := range allInlineBlocks(fileTokens) {
				if want != "" && blk.name != want {
					continue
				}
				if callsForeignDepth(fileTokens, blk.body, procs, includes, depth+1) {
					return true
				}
				var sb strings.Builder
				for _, u := range blk.body {
					sb.WriteString(u.Text)
				}
				raw := sb.String()
				if strings.Count(raw, "?") > 1 && strings.ContainsAny(raw, "(:") {
					for _, m := range scanMarkers(raw, true, false) {
						if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 &&
							callsForeignDepth(fileTokens, markerTokens(raw[m.start+1:m.end-1]), procs, includes, depth+1) {
							return true
						}
					}
				}
			}
		case fn == "runds", fn == "createudobject", fn == "execinternal":
			return true
		case fn == "execfunction", fn == "doproc":
			if fn == "execfunction" {
				target = target[strings.LastIndexByte(target, '.')+1:]
			}
			if _, own := procs[target]; !literal || strings.Contains(target, ".") || !own && (fn == "execfunction" || includes) {
				return true
			}
		case codeStrings[fn] != nil:
			for _, n := range codeStrings[fn] {
				if n < len(parts) && (len(parts[n]) != 1 || parts[n][0].Type != lexer.TokenString || strings.ContainsAny(parts[n][0].Text, "(:")) {
					return true
				}
			}
		case block:
			if at < len(parts) && holdsName(parts[at]) {
				return true
			}
		case includes && !sslFunctionNames()[fn]:
			return true
		}
	}
	return false
}

// inlineCodeCallsForeign checks whether a code-block body fetches a file-level
// :BEGININLINECODE block whose code or SQL markers call foreign code.
func inlineCodeCallsForeign(fileTokens, tokens []lexer.Token, procs map[string]int, includes bool, depth int) bool {
	if depth >= maxNestedCodeBlockDepth {
		return false
	}
	blocks := allInlineBlocks(fileTokens)
	if len(blocks) == 0 {
		return false
	}
	var seenChain map[int]bool
	for i, t := range tokens {
		if t.Type == lexer.TokenCodeBlock {
			if b := readCodeBlock(t); b != nil && inlineCodeCallsForeign(fileTokens, b.body(), procs, includes, depth+1) {
				return true
			}
			continue
		}
		if t.Type == lexer.TokenRegionBody && strings.Contains(t.Text, "?") {
			if strings.Count(t.Text, "?") > 1 && strings.ContainsAny(t.Text, "(:") {
				for _, m := range scanMarkers(t.Text, true, false) {
					if m.start >= 0 && m.end <= len(t.Text) && m.end-m.start > 2 &&
						inlineCodeCallsForeign(fileTokens, markerTokens(t.Text[m.start+1:m.end-1]), procs, includes, depth+1) {
						return true
					}
				}
			}
			continue
		}
		if t.Type == lexer.TokenString {
			if s, ok := closedStringContent(t); ok && strings.Count(s, "?") > 1 && strings.ContainsAny(s, "(:") {
				for _, m := range scanMarkers(s, true, false) {
					if m.start >= 0 && m.end <= len(s) && m.end-m.start > 2 &&
						inlineCodeCallsForeign(fileTokens, markerTokens(s[m.start+1:m.end-1]), procs, includes, depth+1) {
						return true
					}
				}
			}
			if inner, ok := textCodeInnerTokens(tokens, i); ok && inlineCodeCallsForeign(fileTokens, inner, procs, includes, depth+1) {
				return true
			}
			if !seenChain[i] && strings.Contains(t.Text, "?") {
				if joined, count := joinedLiteralChain(tokens, i, &seenChain); count > 1 && strings.Count(joined, "?") > 1 && strings.ContainsAny(joined, "(:") {
					for _, m := range scanMarkers(joined, true, false) {
						if m.start >= 0 && m.end <= len(joined) && m.end-m.start > 2 &&
							inlineCodeCallsForeign(fileTokens, markerTokens(joined[m.start+1:m.end-1]), procs, includes, depth+1) {
							return true
						}
					}
				}
			}
			continue
		}
		if t.Type != lexer.TokenIdentifier || !strings.EqualFold(t.Text, "GetInlineCode") || memberAt(tokens, i) || IsDotGluedName(tokens, i) {
			continue
		}
		open := nextSignificantTokenIndex(tokens, i+1)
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
		for _, blk := range blocks {
			if want != "" && blk.name != want {
				continue
			}
			if callsForeignDepth(fileTokens, blk.body, procs, includes, depth+1) {
				return true
			}
			var sb strings.Builder
			for _, u := range blk.body {
				sb.WriteString(u.Text)
			}
			raw := sb.String()
			if strings.Count(raw, "?") > 1 && strings.ContainsAny(raw, "(:") {
				for _, m := range scanMarkers(raw, true, false) {
					if m.start >= 0 && m.end <= len(raw) && m.end-m.start > 2 &&
						callsForeignDepth(fileTokens, markerTokens(raw[m.start+1:m.end-1]), procs, includes, depth+1) {
						return true
					}
				}
			}
		}
	}
	return false
}

// joinedLiteralChain concatenates adjacent string literals joined by `+` or
// `-` starting at tokens[i] (without calling quoteFlowOf, which may hold
// quoteFlowMu when callsForeign runs).
func joinedLiteralChain(tokens []lexer.Token, i int, seen *map[int]bool) (string, int) {
	s, ok := closedStringContent(tokens[i])
	if !ok {
		return "", 0
	}
	if *seen == nil {
		*seen = map[int]bool{}
	}
	(*seen)[i] = true
	var sb strings.Builder
	sb.WriteString(s)
	count := 1
	cur := i
	for {
		next := nextSignificantTokenIndex(tokens, cur+1)
		for next >= 0 && tokens[next].Text == ")" {
			next = nextSignificantTokenIndex(tokens, next+1)
		}
		if next < 0 || !joinOperator(tokens[next]) {
			break
		}
		op := tokens[next].Text
		rhs := nextSignificantTokenIndex(tokens, next+1)
		for rhs >= 0 && tokens[rhs].Text == "(" {
			rhs = nextSignificantTokenIndex(tokens, rhs+1)
		}
		if rhs < 0 || tokens[rhs].Type != lexer.TokenString {
			break
		}
		part, ok := closedStringContent(tokens[rhs])
		if !ok {
			break
		}
		if op == "-" {
			trimmed := strings.TrimRight(sb.String(), " ")
			sb.Reset()
			sb.WriteString(trimmed)
		}
		sb.WriteString(part)
		(*seen)[rhs] = true
		count++
		cur = rhs
	}
	return sb.String(), count
}

// longStatement is the length, in tokens, past which the flow reads a
// statement again only once the shorter ones settle.
const longStatement = 256

// expressionKeywords are the statement keywords an expression follows.
var expressionKeywords = map[string]bool{":RETURN": true, ":IF": true, ":WHILE": true, ":CASE": true}

// arrayFillers are the built-ins that put a value given them into the
// array that is their first argument.
var arrayFillers = map[string]bool{"aadd": true, "ains": true, "afill": true}

// textOfAnother are the built-ins whose text is a body or region the
// file may not hold, or rows of the database.
var textOfAnother = map[string]bool{"getregion": true, "getregionex": true, "getinlinecode": true,
	// and those whose text is the database's
	"lsearch": true, "lselect": true, "lselect1": true, "lselectc": true, "sqlexecute": true,
	"getdatasetxmlfromselect": true, "getdatasetwithschemafromselect": true, "getnetdataset": true,
	"getdataset": true, "getdatasetex": true, "getssldataset": true}

// memberAt reports whether tokens[i] is a member's name (`o:Name`).
func memberAt(tokens []lexer.Token, i int) bool {
	prev := previousSignificantTokenIndex(tokens, i-1)
	return prev >= 0 && tokens[prev].Text == ":" && tokens[prev].Type == lexer.TokenPunctuation
}

// memberCalls reports whether an operand that reads a member calls one
// (`o:Text()`), whose text is not known here.
func memberCalls(tokens []lexer.Token, sig []int) bool {
	for k := 1; k+1 < len(sig); k++ {
		if tokens[sig[k]].Text == ":" && tokens[sig[k+1]].Type == lexer.TokenIdentifier && k+2 < len(sig) && tokens[sig[k+2]].Text == "(" {
			return true
		}
	}
	return false
}
