package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// UDObjectShape captures the inferred property names of a CreateUDObject
// initialization, indexed by variable name (case-insensitive).
//
// Issue #7: SSL's CreateUDObject({...}) creates an anonymous object with no
// compile-time symbol. We approximate "type" by inferring property names from
// the initializer dict, then propagate that approximation through clone().
type UDObjectShape struct {
	Properties []UDObjectProperty
}

// UDObjectProperty is one property in an inferred UDObject shape.
type UDObjectProperty struct {
	Name string
	// Type is a coarse value-kind label ("string", "boolean", "number",
	// "array", "object", "unknown") inferred from the initializer expression.
	// Empty when the value couldn't be classified.
	Type string
	// Line/Column locate where the shape learned the property — the name
	// inside the initializer literal's quoted key, or the first
	// `:prop :=` augmentation (1-based, column in runes; 0 when unknown).
	// Member hover and go-to-definition navigate here (feature.definition
	// A14, A21; feature.hover A15).
	Line   int
	Column int
}

// buildShapes walks the token stream and returns a map from a variable's
// key to its inferred UDObject shape. It reads:
//
//  1. <var> := CreateUDObject({{"key1", val1}, {"key2", val2}, ...})
//  2. <var> := <other>:clone() — inherits shape from <other>.
//  3. Property augmentation — `oVar:propName := …` adds `propName` to oVar's
//     shape (or creates a minimal shape for previously-unknown variables).
//  4. Cross-procedure propagation — `DoProc("Bar", {oFoo, …})` binds oFoo's
//     shape to the procedure's first parameter name, so completions inside
//     the callee see the same property set the caller built up.
//
// On reassignment, the last write wins. The passes run to a fixpoint so a
// procedure that itself builds out an object and passes it onward gets
// fully propagated.
func buildShapes(tokens []lexer.Token, procedures []parser.ProcedureInfo, key receiverKey) map[string]UDObjectShape {
	shapes := make(map[string]UDObjectShape)

	for i := 0; i < len(tokens); i++ {
		if tokens[i].Type != lexer.TokenIdentifier {
			continue
		}
		// Only variable assignments bind a shape: the LHS must open its
		// statement. Without this, `oOuter:Prop := CreateUdObject(...)` or
		// `oOuter:Prop := oSrc:clone()` would bind the unrelated variable
		// `Prop` (and poison file-wide endpoint `Request`).
		if !atStatementStart(tokens, i) {
			continue
		}
		lhs := tokens[i]
		opIdx := nextSignificantTokenIndex(tokens, i+1)
		if opIdx < 0 {
			continue
		}
		if tokens[opIdx].Type != lexer.TokenOperator || tokens[opIdx].Text != ":=" {
			continue
		}
		rhsIdx := nextSignificantTokenIndex(tokens, opIdx+1)
		if rhsIdx < 0 {
			continue
		}

		// Pattern 1: CreateUDObject({...})
		if tokens[rhsIdx].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[rhsIdx].Text, "CreateUDObject") {
			if shape := parseCreateUDObjectShape(tokens, rhsIdx); shape != nil {
				shapes[key(lhs.Text, lhs.Line, lhs.Column)] = *shape
			}
			continue
		}

		// Pattern 2: <other>:clone(...)
		if tokens[rhsIdx].Type == lexer.TokenIdentifier {
			other := tokens[rhsIdx]
			colonIdx := nextSignificantTokenIndex(tokens, rhsIdx+1)
			if colonIdx < 0 || tokens[colonIdx].Text != ":" {
				continue
			}
			methodIdx := nextSignificantTokenIndex(tokens, colonIdx+1)
			if methodIdx < 0 {
				continue
			}
			if tokens[methodIdx].Type == lexer.TokenIdentifier && strings.EqualFold(tokens[methodIdx].Text, "clone") {
				if src, ok := shapes[key(other.Text, other.Line, other.Column)]; ok {
					// Shallow shape copy. Future mutations on the clone are
					// not tracked yet — see issue #7 task list.
					shapes[key(lhs.Text, lhs.Line, lhs.Column)] = src
				}
			}
		}
	}

	// Iterate property augmentation and cross-procedure propagation passes
	// until no new property/binding is added. Bound by a small iteration cap
	// to avoid pathological loops on malformed input.
	for iter := 0; iter < 8; iter++ {
		changed := augmentShapesFromPropertyAssignments(tokens, shapes, key)
		if propagateShapesAcrossProcedures(tokens, shapes, procedures, key) {
			changed = true
		}
		if !changed {
			break
		}
	}

	return shapes
}

// augmentShapesFromPropertyAssignments scans for `oVar:prop := …` and adds
// `prop` to oVar's shape. Returns true if any shape gained a property (or a
// new shape was created), so the caller can iterate to a fixpoint.
func augmentShapesFromPropertyAssignments(tokens []lexer.Token, shapes map[string]UDObjectShape, key receiverKey) bool {
	changed := false
	for i := 0; i < len(tokens); i++ {
		if tokens[i].Type != lexer.TokenIdentifier {
			continue
		}
		// Only treat as an assignment LHS at the start of a statement: the
		// previous significant token should be a semicolon, the start of the
		// file, or a block keyword. This avoids re-counting the same LHS when
		// it appears as part of a larger expression.
		if !atStatementStart(tokens, i) {
			continue
		}
		colonIdx := nextSignificantTokenIndex(tokens, i+1)
		if colonIdx < 0 || tokens[colonIdx].Type != lexer.TokenPunctuation || tokens[colonIdx].Text != ":" {
			continue
		}
		propIdx := nextSignificantTokenIndex(tokens, colonIdx+1)
		if propIdx < 0 || tokens[propIdx].Type != lexer.TokenIdentifier {
			continue
		}
		opIdx := nextSignificantTokenIndex(tokens, propIdx+1)
		if opIdx < 0 || tokens[opIdx].Type != lexer.TokenOperator || tokens[opIdx].Text != ":=" {
			continue
		}

		lhs := key(tokens[i].Text, tokens[i].Line, tokens[i].Column)
		propName := tokens[propIdx].Text

		shape := shapes[lhs]
		if hasProperty(shape, propName) {
			continue
		}

		rhsIdx := nextSignificantTokenIndex(tokens, opIdx+1)
		propType := "unknown"
		if rhsIdx >= 0 {
			propType = classifyShapeValue(tokens[rhsIdx])
		}
		shape.Properties = append(shape.Properties, UDObjectProperty{
			Name:   propName,
			Type:   propType,
			Line:   tokens[propIdx].Line,
			Column: tokens[propIdx].Column,
		})
		shapes[lhs] = shape
		changed = true
	}
	return changed
}

// propagateShapesAcrossProcedures looks for DoProc/ExecFunction calls and
// binds caller-side shapes to the callee's parameter names. Argument list
// shape: `DoProc("Name", {arg1, arg2, ...})`. The function-name token may be
// either an identifier or a punctuation chain — only the canonical SSL form
// is handled.
func propagateShapesAcrossProcedures(tokens []lexer.Token, shapes map[string]UDObjectShape, procedures []parser.ProcedureInfo, key receiverKey) bool {
	if len(procedures) == 0 {
		return false
	}

	procIndex := map[string]parser.ProcedureInfo{}
	for _, p := range procedures {
		procIndex[strings.ToLower(p.Name)] = p
	}

	changed := false
	for i := 0; i < len(tokens); i++ {
		if !IsStandaloneReceiver(tokens, i) {
			continue
		}
		callName := strings.ToLower(tokens[i].Text)
		if callName != "doproc" && callName != "execfunction" {
			continue
		}
		parenIdx := nextSignificantTokenIndex(tokens, i+1)
		if parenIdx < 0 || tokens[parenIdx].Text != "(" {
			continue
		}
		nameIdx := nextSignificantTokenIndex(tokens, parenIdx+1)
		if nameIdx < 0 || tokens[nameIdx].Type != lexer.TokenString {
			continue
		}
		targetName := strings.ToLower(unquoteSSLString(tokens[nameIdx].Text))
		target, ok := procIndex[targetName]
		if !ok || len(target.Parameters) == 0 {
			continue
		}

		// Look for the args array `, { ... }`.
		commaIdx := nextSignificantTokenIndex(tokens, nameIdx+1)
		if commaIdx < 0 || tokens[commaIdx].Text != "," {
			continue
		}
		braceIdx := nextSignificantTokenIndex(tokens, commaIdx+1)
		if braceIdx < 0 || tokens[braceIdx].Text != "{" {
			continue
		}

		argIdents := collectArgIdentifiers(tokens, braceIdx)
		for pos, argName := range argIdents {
			if pos >= len(target.Parameters) {
				break
			}
			if argName == "" {
				continue
			}
			argShape, has := shapes[key(argName, tokens[i].Line, tokens[i].Column)]
			if !has || len(argShape.Properties) == 0 {
				continue
			}
			targetLine, targetCol := target.StartLine, 0
			if kw, ok := procedureKeywordToken(target); ok {
				targetLine, targetCol = kw.Line, kw.Column
			}
			paramKey := key(target.Parameters[pos], targetLine, targetCol)
			existing := shapes[paramKey]
			merged, mergedChanged := mergeShapes(existing, argShape)
			if mergedChanged {
				shapes[paramKey] = merged
				changed = true
			}
		}
	}
	return changed
}

// collectArgIdentifiers reads positional argument identifiers from `{a, b, c}`
// starting at the opening brace. Each argument slot records the identifier name
// only when the entire argument expression is a single standalone identifier;
// skipped slots (`{a,, c}`, `{, b}`) and compound expressions (`{oSrc:Sub}`,
// `{oSrc[1]}`, `{oSrc == NIL}`, `{Fn(a, b)}`) record "" so positional indexing
// stays exact.
func collectArgIdentifiers(tokens []lexer.Token, openIdx int) []string {
	var args []string
	braceDepth, parenDepth, bracketDepth := 0, 0, 0
	slotTokens := 0
	slotIdent := ""
	flush := func() {
		if slotTokens == 1 {
			args = append(args, slotIdent)
		} else {
			args = append(args, "")
		}
		slotTokens = 0
		slotIdent = ""
	}
	for j := openIdx; j < len(tokens); j++ {
		tok := tokens[j]
		if tok.Type == lexer.TokenWhitespace || tok.Type == lexer.TokenComment {
			continue
		}
		if braceDepth == 0 {
			if tok.Text == "{" {
				braceDepth = 1
				continue
			}
			return args
		}
		switch tok.Text {
		case "{":
			braceDepth++
			slotTokens++
			slotIdent = ""
			continue
		case "}":
			braceDepth--
			if braceDepth == 0 {
				if slotTokens > 0 || len(args) > 0 {
					flush()
				}
				return args
			}
			slotTokens++
			slotIdent = ""
			continue
		case "(":
			parenDepth++
			slotTokens++
			slotIdent = ""
			continue
		case ")":
			if parenDepth > 0 {
				parenDepth--
			}
			slotTokens++
			slotIdent = ""
			continue
		case "[":
			bracketDepth++
			slotTokens++
			slotIdent = ""
			continue
		case "]":
			if bracketDepth > 0 {
				bracketDepth--
			}
			slotTokens++
			slotIdent = ""
			continue
		}
		if braceDepth == 1 && parenDepth == 0 && bracketDepth == 0 && tok.Text == "," {
			flush()
			continue
		}
		slotTokens++
		if slotTokens == 1 && tok.Type == lexer.TokenIdentifier {
			slotIdent = tok.Text
		} else {
			slotIdent = ""
		}
	}
	return args
}

// mergeShapes merges src into dst, preserving order and avoiding duplicates.
// Returns the merged shape and whether dst actually changed.
func mergeShapes(dst, src UDObjectShape) (UDObjectShape, bool) {
	existing := map[string]bool{}
	for _, p := range dst.Properties {
		existing[strings.ToLower(p.Name)] = true
	}
	changed := false
	for _, p := range src.Properties {
		if existing[strings.ToLower(p.Name)] {
			continue
		}
		dst.Properties = append(dst.Properties, p)
		existing[strings.ToLower(p.Name)] = true
		changed = true
	}
	return dst, changed
}

// hasProperty reports whether the shape already contains a property of the
// given name (case-insensitive).
func hasProperty(shape UDObjectShape, name string) bool {
	lower := strings.ToLower(name)
	for _, p := range shape.Properties {
		if strings.ToLower(p.Name) == lower {
			return true
		}
	}
	return false
}

// atStatementStart reports whether tokens[i] is at the start of a statement
// — i.e. not dot/number-glued and the previous significant token is a
// semicolon, a colon statement keyword (`:IF`, `:ELSE`, etc. — not `.T.`/`.F.`/
// `NIL`), or the start of file. This filters out identifiers that happen to be
// part of a larger expression (`oOuter:Prop :=`, `o.t.Prop :=`, call args).
func atStatementStart(tokens []lexer.Token, i int) bool {
	if dotGluedIdent(tokens, i) || dottedNameAround(tokens, i) != "" {
		return false
	}
	for j := i - 1; j >= 0; j-- {
		t := tokens[j]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			continue
		}
		if t.Text == ";" {
			return true
		}
		if t.Type == lexer.TokenKeyword && strings.HasPrefix(t.Text, ":") {
			return true
		}
		return false
	}
	return true
}

// parseCreateUDObjectShape parses the argument list of CreateUDObject(...)
// starting at idx (the CreateUDObject identifier). Expects the canonical
// SSL form documented in the language spec:
//
//	CreateUDObject({ {"key1", val1}, {"key2", val2}, ... })
//
// Returns nil when the call doesn't match this shape (e.g., dispatched by
// class name string, or built up dynamically).
func parseCreateUDObjectShape(tokens []lexer.Token, idx int) *UDObjectShape {
	parenIdx := nextSignificantTokenIndex(tokens, idx+1)
	if parenIdx < 0 || tokens[parenIdx].Text != "(" {
		return nil
	}
	outerBraceIdx := nextSignificantTokenIndex(tokens, parenIdx+1)
	if outerBraceIdx < 0 || tokens[outerBraceIdx].Text != "{" {
		return nil
	}

	var props []UDObjectProperty

	// Walk pairs at depth 1 (inside the outer brace). When we see a `{` at
	// that depth, it opens a {key, value} pair — read the first string
	// literal as the key, classify the value, then skip to the pair's `}`.
	j := outerBraceIdx + 1
	depth := 1
	for j < len(tokens) && depth > 0 {
		tok := tokens[j]
		if tok.Type == lexer.TokenWhitespace || tok.Type == lexer.TokenComment {
			j++
			continue
		}
		if tok.Text == "{" && depth == 1 {
			prop := parseShapePair(tokens, j)
			if prop != nil {
				props = append(props, *prop)
			}
			// Skip past the matching `}` of this pair.
			j = skipBracedGroup(tokens, j)
			continue
		}
		if tok.Text == "}" {
			depth--
			j++
			continue
		}
		j++
	}

	if len(props) == 0 {
		return nil
	}
	return &UDObjectShape{Properties: props}
}

// parseShapePair reads the {key, value} pair starting at openIdx (the `{`).
// Returns nil if the first significant token isn't a string literal.
func parseShapePair(tokens []lexer.Token, openIdx int) *UDObjectProperty {
	keyIdx := nextSignificantTokenIndex(tokens, openIdx+1)
	if keyIdx < 0 || tokens[keyIdx].Type != lexer.TokenString {
		return nil
	}
	key := unquoteSSLString(tokens[keyIdx].Text)
	if key == "" {
		return nil
	}
	// The name starts after the opening quote (`"`, `'` or `[`, one
	// character each), not at the token's column.
	prop := &UDObjectProperty{Name: key, Line: tokens[keyIdx].Line, Column: tokens[keyIdx].Column + 1}

	commaIdx := nextSignificantTokenIndex(tokens, keyIdx+1)
	if commaIdx >= 0 && tokens[commaIdx].Text == "," {
		valIdx := nextSignificantTokenIndex(tokens, commaIdx+1)
		if valIdx >= 0 {
			prop.Type = classifyShapeValue(tokens[valIdx])
		}
	}
	return prop
}

// skipBracedGroup returns the index just after the `}` matching the `{` at
// openIdx. If braces are unbalanced, returns len(tokens).
func skipBracedGroup(tokens []lexer.Token, openIdx int) int {
	depth := 0
	for j := openIdx; j < len(tokens); j++ {
		switch tokens[j].Text {
		case "{":
			depth++
		case "}":
			depth--
			if depth == 0 {
				return j + 1
			}
		}
	}
	return len(tokens)
}

// classifyShapeValue maps a single value-token to a coarse type label.
// Composite values (lists, nested objects, function calls) are not deeply
// inspected here — that would require a real expression analyzer.
func classifyShapeValue(tok lexer.Token) string {
	switch tok.Type {
	case lexer.TokenString:
		return "string"
	case lexer.TokenNumber:
		return "number"
	case lexer.TokenKeyword:
		// .T. / .F. / NIL are emitted as keywords by the lexer (see
		// readDotOperatorOrBoolean and readIdentifier in lexer.go).
		upper := strings.ToUpper(tok.Text)
		switch upper {
		case ".T.", ".F.":
			return "boolean"
		case "NIL":
			return "unknown"
		}
	}
	if tok.Text == "{" {
		return "array"
	}
	return "unknown"
}

// IsDotGluedName reports whether tokens[idx] is a dot/number-glued tail
// (`o.AND.DoProc`, `o.b.Email`, `o.t.Left`, `o.2Request`) or part of a dotted
// name (`o.b`), rather than a standalone identifier.
func IsDotGluedName(tokens []lexer.Token, idx int) bool {
	if idx < 0 || idx >= len(tokens) || tokens[idx].Type != lexer.TokenIdentifier {
		return false
	}
	return dotGluedIdent(tokens, idx) || dottedNameAround(tokens, idx) != ""
}

// IsStandaloneReceiver reports whether tokens[idx] is a standalone receiver
// identifier — not a member after `:`, not a dot/number-glued tail
// (`o.b.oMail`, `o.2Request`), and not part of a dotted name (`o.b`).
func IsStandaloneReceiver(tokens []lexer.Token, idx int) bool {
	if idx < 0 || idx >= len(tokens) || tokens[idx].Type != lexer.TokenIdentifier {
		return false
	}
	return !followsMemberColon(tokens, idx) && !IsDotGluedName(tokens, idx)
}

// IsStandaloneCompletionReceiver is IsStandaloneReceiver for completion
// triggers (`:` / `{`), only treating a `:` on the same line as a chained
// member access so an unfinished `Me:` on an earlier line never suppresses
// `Base:` on the next line.
func IsStandaloneCompletionReceiver(tokens []lexer.Token, idx int) bool {
	if idx < 0 || idx >= len(tokens) || tokens[idx].Type != lexer.TokenIdentifier {
		return false
	}
	if prev := previousSignificantTokenIndex(tokens, idx-1); prev >= 0 &&
		tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":" &&
		tokens[prev].Line == tokens[idx].Line {
		return false
	}
	return !dotGluedIdent(tokens, idx) && dottedNameAround(tokens, idx) == ""
}

// MemberAccessAt reports the `<receiver>:<member>` access whose member
// identifier contains the (1-based) cursor position. Only fires when the
// cursor is on the member: the member token is an identifier, the previous
// significant token is the `:` punctuation, and the one before that is a
// standalone receiver identifier. Keyword forms (`:DECLARE`) lex as keywords
// and never match.
func MemberAccessAt(tokens []lexer.Token, line, column int) (string, string, bool) {
	for i, token := range tokens {
		if token.Type != lexer.TokenIdentifier || token.Line != line {
			continue
		}
		if column < token.Column || column > token.Column+token.RuneLen() {
			continue
		}
		colonIdx := previousSignificantTokenIndex(tokens, i-1)
		if colonIdx < 0 || tokens[colonIdx].Type != lexer.TokenPunctuation || tokens[colonIdx].Text != ":" {
			return "", "", false
		}
		recvIdx := previousSignificantTokenIndex(tokens, colonIdx-1)
		if !IsStandaloneReceiver(tokens, recvIdx) {
			return "", "", false
		}
		return tokens[recvIdx].Text, token.Text, true
	}
	return "", "", false
}

// FindShapeProperty returns the shape's property matching name
// (case-insensitive), or nil.
func FindShapeProperty(shape UDObjectShape, name string) *UDObjectProperty {
	for i := range shape.Properties {
		if strings.EqualFold(shape.Properties[i].Name, name) {
			return &shape.Properties[i]
		}
	}
	return nil
}

// RenderUDObjectMemberHover renders hover for a member of a shape-inferred
// receiver (feature.hover A15), or "" when the shape lacks the member.
func RenderUDObjectMemberHover(shape UDObjectShape, receiver, member string) string {
	prop := FindShapeProperty(shape, member)
	if prop == nil {
		return ""
	}
	propType := prop.Type
	if propType == "" {
		propType = "unknown"
	}
	var b strings.Builder
	fmt.Fprintf(&b, "**%s**\n\n*UDObject property (%s)* of `%s`", prop.Name, propType, receiver)
	if prop.Line > 0 {
		fmt.Fprintf(&b, "\n\nDefined at line %d", prop.Line)
	}
	return b.String()
}

// ShapeCompletions returns the property completions of an inferred shape.
func ShapeCompletions(shape UDObjectShape) []CompletionItem {
	items := make([]CompletionItem, 0, len(shape.Properties))
	for _, prop := range shape.Properties {
		detail := "UDObject property"
		if prop.Type != "" {
			detail = fmt.Sprintf("UDObject property (%s)", prop.Type)
		}
		items = append(items, CompletionItem{
			Label:            prop.Name,
			Kind:             CompletionKindProperty,
			Detail:           detail,
			InsertText:       prop.Name,
			InsertTextFormat: InsertTextFormatPlainText,
		})
	}
	return items
}
