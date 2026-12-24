// Class sites: where a file creates an object of a user-defined class,
// calls a method on one, reads or writes a field of one, or inherits one.
// The first three and the last are the call graph's class edges (issue
// #369, catalog/features/call_graph.md); all of them are what definition,
// hover, references and completion follow into a class
// (catalog/features/definition.md, "Classes").
package providers

import (
	"slices"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// ClassSiteKind classifies a class site.
type ClassSiteKind int

const (
	// ClassCreate is a CreateUdObject first-argument string naming a class.
	ClassCreate ClassSiteKind = iota
	// ClassInherit is the parent named by an :INHERIT statement.
	ClassInherit
	// ClassMethod is a method call: Me:Name(), Base:Name(), or oVar:Name()
	// on a variable whose class the procedure settles.
	ClassMethod
	// ClassField is a member that is not called: Me:name, Base:name, or
	// oVar:name on a variable whose class the procedure settles. Whether a
	// class declares a field of that name is for the reader to find out.
	// ExtractClassMemberSites gives these; ExtractClassSites does not.
	ClassField
)

// ClassSite is one site found by ExtractClassSites. Positions are 0-based.
type ClassSite struct {
	Kind ClassSiteKind
	// Raw is the site as written: the class target (create, inherit),
	// or receiver:method (method).
	Raw string
	// Range covers Raw: the string content, quotes excluded, for a create.
	Range Range
	// Receiver and Method are set on method and field sites: the receiver
	// as written (Me, Base, or a variable) and the member's name.
	Receiver string
	Method   string
	// Class is the class target of a variable receiver, as written in
	// its CreateUdObject. Empty for Me and Base.
	Class string
}

// NameRange is the part of the site that names what it reaches: the
// member's name of a method or field site, and the whole class target of a
// create or an inherit.
func (s ClassSite) NameRange() Range {
	if s.Kind != ClassMethod && s.Kind != ClassField {
		return s.Range
	}
	// The name may stand on a later line than its receiver.
	r := s.Range
	r.Start = Position{Line: r.End.Line, Character: r.End.Character - utf8.RuneCountInString(s.Method)}
	return r
}

// ExtractClassSites walks the token stream and returns the file's class
// sites in order of appearance: every site but the field ones.
//
// A create is the walk ExtractCallSites does for a dispatch: the function
// identifier, '(', then a string literal alone (targetLiteral). CreateUdObject() and
// CreateUdObject(aPropertyDefs) make an SSLExpando, not a class instance,
// and are not sites.
//
// A method call is receiver, ':', name, then '(', with white space or a
// comment allowed between them (memberSiteAt). A receiver that is itself a member (a:b:Go()) or an element
// (a[1]:Go()) is not a known object and gives no site. A variable receiver
// gives a site only when its class is settled in the procedure holding the
// call (or in the code outside every procedure): every assignment to it
// there is a whole-statement CreateUdObject("Class", …) of one class, and
// it is not a parameter.
func ExtractClassSites(tokens []lexer.Token) []ClassSite {
	var sites []ClassSite
	for _, site := range ExtractClassMemberSites(tokens) {
		if site.Kind != ClassField {
			sites = append(sites, site)
		}
	}
	return sites
}

// ExtractClassMemberSites returns the sites ExtractClassSites returns and,
// among them in order of appearance, the field sites: receiver, ':', name
// as for a method call, with no '(' after the name. The receiver is held
// to the same limits.
func ExtractClassMemberSites(tokens []lexer.Token) []ClassSite {
	sites, _ := ExtractMemberSites(tokens)
	return sites
}

// ExtractMemberSites returns ExtractClassMemberSites's sites and, apart,
// the method calls on a variable whose class is not settled (a parameter,
// or one assigned more than one way): the method may be any class's that
// has one of the name.
func ExtractMemberSites(tokens []lexer.Token) (sites, unsettled []ClassSite) {
	scopes, classes := variableClasses(tokens)
	return memberSites(tokens, func(i int, name string) string { return classes[scopes[i]][name] })
}

// memberSites is ExtractMemberSites with the class of the variable name,
// in lower case, at a token given by classAt.
func memberSites(tokens []lexer.Token, classAt func(i int, name string) string) (sites, unsettled []ClassSite) {
	inline := InlineBodyAt(tokens)
	for i, token := range tokens {
		if inline(tokenToRange(token).Start) {
			continue
		}
		switch token.Type {
		case lexer.TokenCodeBlock:
			// A method a code block calls is called where the block runs,
			// on an object of any class (Me there is whichever runs it): an
			// unsettled site, which the problems rules do not judge.
			if block := readCodeBlock(token); block != nil {
				in, loose := memberSites(block.body(), func(int, string) string { return "" })
				for _, site := range append(in, loose...) {
					if site.Kind == ClassMethod {
						site.Class, site.Receiver = "", ""
						unsettled = append(unsettled, site)
					}
				}
			}
		case lexer.TokenPunctuation:
			// A method called on what is not a whole name (`aObjs[1]:Get()`,
			// `oP:oSelf:Get()`, `Make():Get()`) is called on an object of
			// any class: an unsettled site.
			if site, ok := methodOnAValue(tokens, i); ok {
				unsettled = append(unsettled, site)
			}
		case lexer.TokenKeyword:
			if !strings.EqualFold(strings.TrimPrefix(token.Text, ":"), "INHERIT") {
				continue
			}
			if target, pathLine, startCol, endCol := includePathAfter(tokens, i); target != "" {
				sites = append(sites, ClassSite{
					Kind: ClassInherit,
					Raw:  target,
					Range: Range{
						Start: Position{Line: pathLine - 1, Character: startCol},
						End:   Position{Line: pathLine - 1, Character: endCol},
					},
				})
			}
		case lexer.TokenIdentifier:
			// ExecInternal(o, "Step") calls the method Step on o: on Me as
			// Me:Step() does, on anything else on an object of any class.
			if strings.EqualFold(token.Text, "ExecInternal") {
				if site, ok := execInternalSite(tokens, i); ok {
					unsettled = append(unsettled, site)
				}
				continue
			}
			if str, ok := createdClassAt(tokens, i); ok {
				content := str.Text[1 : len(str.Text)-1]
				sites = append(sites, ClassSite{
					Kind: ClassCreate,
					Raw:  content,
					Range: Range{
						Start: Position{Line: str.Line - 1, Character: str.Column},
						End:   Position{Line: str.Line - 1, Character: str.Column + utf8.RuneCountInString(content)},
					},
				})
				continue
			}
			if site, ok := memberSiteAt(tokens, i); ok {
				switch {
				case strings.EqualFold(site.Receiver, "Me"), strings.EqualFold(site.Receiver, "Base"):
				default:
					class := classAt(i, strings.ToLower(site.Receiver))
					if class == "" {
						if site.Kind == ClassMethod {
							unsettled = append(unsettled, site)
						}
						continue
					}
					site.Class = class
				}
				sites = append(sites, site)
			}
		}
	}
	return sites, unsettled
}

// ClassSiteAt returns the site of sites that the 1-based line and column
// stand on: on the member's name of a method or field site, inside the
// class target of a create or an inherit. The end of the name counts, as
// it does for a word anywhere else.
func ClassSiteAt(sites []ClassSite, line, column int) (ClassSite, bool) {
	for _, site := range sites {
		r := site.NameRange()
		if r.Start.Line == line-1 && column-1 >= r.Start.Character && column-1 <= r.End.Character {
			return site, true
		}
	}
	return ClassSite{}, false
}

// SettledClass returns the class target a variable was created as, when
// the token at idx is a variable whose class is settled where it stands
// (ExtractClassSites), and "" otherwise.
func SettledClass(tokens []lexer.Token, idx int) string {
	if !IsStandaloneCompletionReceiver(tokens, idx) {
		return ""
	}
	scopes, classes := variableClasses(tokens)
	return classes[scopes[idx]][strings.ToLower(tokens[idx].Text)]
}

// SettledClassInScope returns the class target variable name was created as at
// the 1-based (line, column) position (including inside code blocks), or "".
func SettledClassInScope(tokens []lexer.Token, name string, line, column int) string {
	idx := tokenCovering(tokens, line, column)
	if idx < 0 {
		return ""
	}
	scopes, classes := variableClasses(tokens)
	return classes[scopes[idx]][strings.ToLower(name)]
}

// ClassStatement reads a class file's :CLASS statement: the name it
// declares and where the name stands. isClass is false for a file whose
// first statement is not :CLASS. A statement with no name yet (a half-typed
// file) answers the empty range at its keyword.
func ClassStatement(tokens []lexer.Token) (name string, at Range, isClass bool) {
	i := firstStatement(tokens)
	if i < 0 || tokens[i].Type != lexer.TokenKeyword || !strings.EqualFold(tokens[i].Text, ":CLASS") {
		return "", Range{}, false
	}
	token := tokens[i]
	start := Position{Line: token.Line - 1, Character: token.Column - 1}
	if next := nextSignificantTokenIndex(tokens, i+1); next >= 0 && tokens[next].Type == lexer.TokenIdentifier {
		id := tokens[next]
		start = Position{Line: id.Line - 1, Character: id.Column - 1}
		return id.Text, Range{Start: start, End: Position{Line: start.Line, Character: start.Character + id.RuneLen()}}, true
	}
	return "", Range{Start: start, End: start}, true
}

// createdClassAt reports whether the identifier at i begins
// CreateUdObject("Class"…, the class named by one string literal alone,
// returning the string token.
func createdClassAt(tokens []lexer.Token, i int) (lexer.Token, bool) {
	if !strings.EqualFold(tokens[i].Text, "CreateUdObject") || followsMemberColon(tokens, i) {
		return lexer.Token{}, false
	}
	if IsDotGluedName(tokens, i) {
		return lexer.Token{}, false
	}
	parenIdx := nextSignificantTokenIndex(tokens, i+1)
	if parenIdx < 0 || tokens[parenIdx].Type != lexer.TokenPunctuation || tokens[parenIdx].Text != "(" {
		return lexer.Token{}, false
	}
	strIdx := nextSignificantTokenIndex(tokens, parenIdx+1)
	if strIdx < 0 {
		return lexer.Token{}, false
	}
	if _, ok := targetLiteral(tokens, strIdx); !ok {
		return lexer.Token{}, false
	}
	return tokens[strIdx], true
}

// memberSiteAt reports whether the identifier at i is the receiver of a
// member written receiver:Name: a method call when a '(' follows the name,
// a field otherwise. White space, a line break or a comment may stand on
// either side of the colon: the SSL runner built from the compiler's
// source reads `Me: Days(1)` and `Me\n:Days(1)` as `Me:Days(1)`
// (feature.call_graph A24). A member named like a keyword on the next
// line (`oRandom` then `:Next(1)`) is a keyword token to the lexer and is
// not read here.
func memberSiteAt(tokens []lexer.Token, i int) (ClassSite, bool) {
	colonIdx := nextSignificantTokenIndex(tokens, i+1)
	if colonIdx < 0 {
		return ClassSite{}, false
	}
	nameIdx := nextSignificantTokenIndex(tokens, colonIdx+1)
	if nameIdx < 0 {
		return ClassSite{}, false
	}
	colon, name := tokens[colonIdx], tokens[nameIdx]
	if colon.Type != lexer.TokenPunctuation || colon.Text != ":" || name.Type != lexer.TokenIdentifier {
		return ClassSite{}, false
	}
	kind := ClassField
	if parenIdx := nextSignificantTokenIndex(tokens, nameIdx+1); parenIdx >= 0 &&
		tokens[parenIdx].Type == lexer.TokenPunctuation && tokens[parenIdx].Text == "(" {
		kind = ClassMethod
	}
	// The receiver must be a standalone variable name: not a member after `:`,
	// nor a dot/number-glued tail (`o.b.oRule`, `o.2oRule`).
	if !IsStandaloneReceiver(tokens, i) {
		return ClassSite{}, false
	}
	receiver := tokens[i]
	return ClassSite{
		Kind:     kind,
		Raw:      receiver.Text + ":" + name.Text,
		Receiver: receiver.Text,
		Method:   name.Text,
		Range: Range{
			Start: Position{Line: receiver.Line - 1, Character: receiver.Column - 1},
			End:   Position{Line: name.Line - 1, Character: name.Column - 1 + utf8.RuneCountInString(name.Text)},
		},
	}, true
}

// variableClasses returns the scope of every token (0 for code outside
// every procedure, then one number per procedure) and, per scope, the
// class of each variable whose class is settled there, by lowercased name.
func variableClasses(tokens []lexer.Token) ([]int, map[int]map[string]string) {
	scopes := make([]int, len(tokens))
	classes := map[int]map[string]string{}
	unsettled := map[int]map[string]bool{}
	// What each scope declares for itself, and what it assigns: a name a
	// procedure assigns without declaring it is the caller's variable,
	// which the SSL runner shows a called procedure changing. A :PUBLIC
	// one any script it calls may change.
	declared := map[int]map[string]bool{}
	assigned := map[int]map[string]bool{}
	public := map[string]bool{}
	names := func(i int, each func(string)) {
		// Only collect declared parameter/variable names; skip inline default
		// expressions (`:PARAMETERS sA := Func(oRule);`) and stop at a new
		// statement keyword if `;` is missing.
		expectName := true
		paren, bracket, brace := 0, 0, 0
		for j := i + 1; j < len(tokens); j++ {
			t := tokens[j]
			if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
				continue
			}
			if t.Type == lexer.TokenEOF {
				break
			}
			if paren == 0 && bracket == 0 && brace == 0 {
				if t.Type == lexer.TokenPunctuation && t.Text == ";" {
					break
				}
				if t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") {
					break
				}
				if t.Type == lexer.TokenPunctuation && t.Text == "," {
					expectName = true
					continue
				}
				if expectName && t.Type == lexer.TokenIdentifier {
					each(strings.ToLower(t.Text))
					expectName = false
					continue
				}
			}
			if t.Type == lexer.TokenPunctuation {
				switch t.Text {
				case "(":
					paren++
				case ")":
					paren = max(paren-1, 0)
				case "[":
					bracket++
				case "]":
					bracket = max(bracket-1, 0)
				case "{":
					brace++
				case "}":
					brace = max(brace-1, 0)
				}
			}
		}
	}
	mark := func(sets map[int]map[string]bool, scope int, name string) {
		if sets[scope] == nil {
			sets[scope] = map[string]bool{}
		}
		sets[scope][name] = true
	}
	inInline := InlineBodyAt(tokens)
	scope, procedures := 0, 0
	for i, token := range tokens {
		if inInline(tokenToRange(token).Start) {
			scopes[i] = scope
			continue
		}
		if token.Type == lexer.TokenKeyword {
			switch strings.ToUpper(strings.TrimPrefix(token.Text, ":")) {
			case "PROCEDURE":
				procedures++
				scope = procedures
			case "ENDPROC":
				scopes[i] = scope
				scope = 0
				continue
			case "PARAMETERS":
				// A parameter holds what the caller passed, whatever the
				// procedure assigns to it later.
				names(i, func(name string) {
					mark(declared, scope, name)
					unsettle(unsettled, classes, scope, name)
				})
			case "DECLARE":
				names(i, func(name string) { mark(declared, scope, name) })
			case "PUBLIC":
				names(i, func(name string) { public[name] = true })
			}
		}
		scopes[i] = scope
		// A code block may run anywhere, SetByName gives a variable any
		// value, and an assignment within an expression is not read: a
		// variable one of them assigns holds an object of any class.
		if token.Type == lexer.TokenCodeBlock || token.Type == lexer.TokenIdentifier {
			assignedElsewhere(tokens, i, 0, func(name string) {
				mark(assigned, scope, name)
				unsettle(unsettled, classes, scope, name)
			})
		}
		if token.Type != lexer.TokenIdentifier {
			continue
		}
		opIdx := nextSignificantTokenIndex(tokens, i+1)
		if opIdx < 0 || tokens[opIdx].Type != lexer.TokenOperator || tokens[opIdx].Text != ":=" {
			continue
		}
		// Only statement-start variable assignments settle a variable's class
		// (`oObject:Property := …` and `o.b.Request := …` do not).
		if !atStatementStart(tokens, i) {
			continue
		}
		name := strings.ToLower(token.Text)
		mark(assigned, scope, name)
		class := wholeStatementCreate(tokens, opIdx)
		known, seen := classes[scope][name]
		switch {
		case class == "" || unsettled[scope][name] || (seen && !strings.EqualFold(known, class)):
			unsettle(unsettled, classes, scope, name)
		case !seen:
			if classes[scope] == nil {
				classes[scope] = map[string]string{}
			}
			classes[scope][name] = class
		}
	}
	// The scopes that assign each name without declaring it, listed once:
	// looking through every scope for every settled name was quadratic in
	// the procedures of a file.
	borrowers := map[string][]int{}
	for other, names := range assigned {
		for name := range names {
			if !declared[other][name] {
				borrowers[name] = append(borrowers[name], other)
			}
		}
	}
	for scope, settled := range classes {
		for name := range settled {
			if public[name] {
				delete(settled, name)
				continue
			}
			for _, other := range borrowers[name] {
				if other != scope {
					delete(settled, name)
					break
				}
			}
		}
	}
	return scopes, classes
}

// assignedElsewhere calls each with the lowercased name of every variable
// that the token at i assigns other than by a statement of its own: a code
// block, at any depth, that assigns one it does not take as a parameter,
// SetByName("o", …), and `(o := …)` within an expression.
func assignedElsewhere(tokens []lexer.Token, i, depth int, each func(string)) {
	token := tokens[i]
	if token.Type == lexer.TokenCodeBlock {
		if depth >= maxNestedCodeBlockDepth {
			return
		}
		block := readCodeBlock(token)
		if block == nil {
			return
		}
		body := block.body()
		for j := range body {
			if body[j].Type != lexer.TokenCodeBlock && body[j].Type != lexer.TokenIdentifier {
				continue
			}
			assignedElsewhere(body, j, depth+1, func(name string) {
				if !slices.ContainsFunc(block.Parameters, func(p parser.VariableInfo) bool { return strings.EqualFold(p.Name, name) }) {
					each(name)
				}
			})
		}
		return
	}
	next := nextSignificantTokenIndex(tokens, i+1)
	if next < 0 || !IsStandaloneReceiver(tokens, i) {
		return
	}
	switch {
	case tokens[next].Text == ":=" && (depth > 0 || !atStatementStart(tokens, i)):
		each(strings.ToLower(token.Text))
	case tokens[next].Text == "(" && strings.EqualFold(token.Text, "SetByName"):
		if arg := nextSignificantTokenIndex(tokens, next+1); arg >= 0 {
			if name, ok := stringContent(tokens[arg]); ok {
				each(strings.ToLower(strings.TrimSpace(name)))
			}
		}
	}
}

// unsettle records that the variable's class is not settled in the scope.
func unsettle(unsettled map[int]map[string]bool, classes map[int]map[string]string, scope int, name string) {
	if unsettled[scope] == nil {
		unsettled[scope] = map[string]bool{}
	}
	unsettled[scope][name] = true
	delete(classes[scope], name)
}

// wholeStatementCreate returns the class target when the right side of the
// assignment whose := is at opIdx is CreateUdObject("Class", …) and nothing
// else, and "" otherwise.
func wholeStatementCreate(tokens []lexer.Token, opIdx int) string {
	rhsIdx := nextSignificantTokenIndex(tokens, opIdx+1)
	if rhsIdx < 0 || tokens[rhsIdx].Type != lexer.TokenIdentifier {
		return ""
	}
	str, ok := createdClassAt(tokens, rhsIdx)
	if !ok {
		return ""
	}
	depth := 0
	for j := nextSignificantTokenIndex(tokens, rhsIdx+1); j >= 0 && j < len(tokens); j++ {
		if tokens[j].Type != lexer.TokenPunctuation {
			continue
		}
		switch tokens[j].Text {
		case "(":
			depth++
		case ")":
			depth--
			if depth == 0 {
				end := nextSignificantTokenIndex(tokens, j+1)
				if end >= 0 && tokens[end].Type == lexer.TokenPunctuation && tokens[end].Text == ";" {
					return str.Text[1 : len(str.Text)-1]
				}
				return ""
			}
		}
	}
	return ""
}

// execInternalSite reads `ExecInternal(receiver, "Method"` at i as a method
// site with no settled class: the receiver is Me when written so, and
// unnamed otherwise.
func execInternalSite(tokens []lexer.Token, i int) (ClassSite, bool) {
	open := nextSignificantTokenIndex(tokens, i+1)
	if open < 0 || tokens[open].Text != "(" {
		return ClassSite{}, false
	}
	recv := nextSignificantTokenIndex(tokens, open+1)
	// The receiver is any expression (`aObjs[1]`, `(oP)`): the method
	// string follows the first ',' outside brackets.
	comma, depth := -1, 0
	for k := open + 1; k < len(tokens) && comma < 0; k++ {
		switch tokens[k].Text {
		case "(", "[", "{":
			depth++
		case ")", "]", "}":
			if depth == 0 {
				return ClassSite{}, false
			}
			depth--
		case ",":
			if depth == 0 {
				comma = k
			}
		case ";":
			return ClassSite{}, false
		}
	}
	if recv < 0 || comma < 0 {
		return ClassSite{}, false
	}
	str := nextSignificantTokenIndex(tokens, comma+1)
	if str < 0 || tokens[str].Type != lexer.TokenString || len(tokens[str].Text) < 3 {
		return ClassSite{}, false
	}
	method := tokens[str].Text[1 : len(tokens[str].Text)-1]
	receiver := ""
	if strings.EqualFold(tokens[recv].Text, "Me") && nextSignificantTokenIndex(tokens, recv+1) == comma {
		receiver = "Me"
	}
	start := Position{Line: tokens[str].Line - 1, Character: tokens[str].Column}
	return ClassSite{
		Kind:     ClassMethod,
		Raw:      method,
		Range:    Range{Start: start, End: Position{Line: start.Line, Character: start.Character + utf8.RuneCountInString(method)}},
		Receiver: receiver,
		Method:   method,
	}, true
}

// methodOnAValue returns the method site at the ':' at i when what it is
// called on is not a whole name memberSiteAt reads: a subscript, a call's
// result, a bracketed value, or a member of a member.
func methodOnAValue(tokens []lexer.Token, i int) (ClassSite, bool) {
	if tokens[i].Text != ":" {
		return ClassSite{}, false
	}
	prev := previousSignificantTokenIndex(tokens, i-1)
	name := nextSignificantTokenIndex(tokens, i+1)
	if prev < 0 || name < 0 || tokens[name].Type != lexer.TokenIdentifier {
		return ClassSite{}, false
	}
	if paren := nextSignificantTokenIndex(tokens, name+1); paren < 0 || tokens[paren].Text != "(" {
		return ClassSite{}, false
	}
	switch p := tokens[prev]; {
	case p.Text == ")" || p.Text == "]":
	case p.Type == lexer.TokenIdentifier:
		// A whole name is memberSiteAt's; a member of a member is not.
		if before := previousSignificantTokenIndex(tokens, prev-1); before < 0 || tokens[before].Text != ":" {
			return ClassSite{}, false
		}
	default:
		return ClassSite{}, false
	}
	n := tokens[name]
	return ClassSite{
		Kind:   ClassMethod,
		Raw:    n.Text,
		Method: n.Text,
		Range: Range{
			Start: Position{Line: n.Line - 1, Character: n.Column - 1},
			End:   Position{Line: n.Line - 1, Character: n.Column - 1 + utf8.RuneCountInString(n.Text)},
		},
	}, true
}
