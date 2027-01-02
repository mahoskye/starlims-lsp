package server

import (
	"fmt"
	"slices"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// handleCompletion handles completion requests.
func (s *SSLServer) handleCompletion(context *glsp.Context, params *protocol.CompletionParams) (any, error) {
	uri := canonicalURI(params.TextDocument.URI)
	if _, ok := s.documents.GetDocument(uri); !ok {
		return nil, nil
	}

	// In a document that keeps its byte-order mark, a request at the place
	// before the mark is read as one at the place after it (positionIn).
	// The client's caret is still before the mark, and an item with no
	// range is written at the caret, which pushes the mark into the file.
	// Every item of such a request names the place after the mark.
	beforeMark := params.Position.Line == 0 && params.Position.Character == 0 && s.documents.HasMark(uri)
	if beforeMark {
		params.Position.Character = 1
	}
	// The members of an object are read from its class, which may be open
	// and not yet saved.
	s.syncLiveProcedures()
	items := s.completionItems(uri, params)
	if beforeMark {
		insertAt(items, params.Position)
	}
	return items, nil
}

// insertAt gives every item that has no text edit one that inserts its
// text at position.
func insertAt(items []protocol.CompletionItem, position protocol.Position) {
	for i := range items {
		if items[i].TextEdit != nil {
			continue
		}
		text := items[i].Label
		if items[i].InsertText != nil {
			text = *items[i].InsertText
		}
		items[i].TextEdit = protocol.TextEdit{Range: protocol.Range{Start: position, End: position}, NewText: text}
	}
}

// completionItems answers a completion request at params.Position.
func (s *SSLServer) completionItems(uri string, params *protocol.CompletionParams) []protocol.CompletionItem {
	version := s.documentVersion[uri]

	cache := s.documents.ParseDocument(uri, version)

	// LSP positions are 0-based UTF-16; our functions expect 1-based
	// line and rune column.
	line, column := s.position(uri, params.Position)

	// The SQL of a SQL data source is not SSL: nothing of the SSL lists
	// belongs in it, and what the SSL lexer makes of it (a quote, a `/*`)
	// says nothing about the place. Its `@name` placeholders are the
	// parameters the header declares.
	if isDataSourceURI(uri) {
		if content, ok := s.documents.GetDocument(uri); ok {
			if names, replace, inSQL := providers.DataSourceSQLCompletion(content, line, column); inSQL {
				return replacingCompletionItems(names, s.mapperFor(uri, content).rng(replace))
			}
		}
	}

	// Inside a :BEGININLINECODE body, stored text is not SSL code: offer no SSL completions.
	if providers.InlineBodyAt(cache.Tokens)(providers.Position{Line: line - 1, Character: column - 1}) {
		return []protocol.CompletionItem{}
	}

	// Check if we're inside a string or comment - if so, return no completions
	// (with one exception below). The very start of the file is in front of
	// its first token and so inside none: a file that starts with a comment
	// or a string answers there as the start of any other line does.
	atStartOfFile := line == 1 && column == 1
	if !atStartOfFile && lexer.IsInsideStringOrComment(cache.Tokens, line, column) {
		// Exception: inside a DoProc("…") / ExecFunction("…") string argument,
		// offer dispatch-target completions (vs-code-ssl-formatter#74; the
		// segment-aware cross-file levels are feature.completion A7-A10):
		// level 0 = same-file procedures + categories, "Cat." = its
		// scripts, "Cat.Script."/"Script." = that script's procedures.
		if callee := dispatchCallee(cache.Tokens, line, column); callee != "" {
			prefix := dispatchStringPrefix(cache.Tokens, line, column)
			// A one-part ExecFunction name is a script's, never a
			// procedure's (the SSL runner): the file's procedures are
			// offered for DoProc alone.
			own := providers.NonInlineProcedures(cache.Tokens, cache.Procedures)
			if callee == "execfunction" {
				own = nil
			}
			ctx := (liveResolver{s}).dispatchCompletionContext(prefix, own)
			return toProtocolCompletionItems(providers.GetDispatchTargetSegmentCompletions(ctx))
		}
		return []protocol.CompletionItem{}
	}

	// Computed ahead of the context-aware shortcuts: the endpoint gate
	// controls the ambient Request:/Response: member surface (issue #123).
	endpointFile := false
	if content, ok := s.documents.GetDocument(uri); ok {
		endpointFile = isEndpointFile(uri, content, s.settingsFor(uri).EndpointPatterns)
	}

	// Context-aware shortcuts: if the cursor is right after `<ClassName>{`
	// or after a member-access `:`, return the focused completion list
	// instead of the full inventory. This produces better suggestions in
	// editors that display unfiltered LSP results.
	if focused := s.contextAwareCompletions(uri, cache, line, column, endpointFile); focused != nil {
		return toProtocolCompletionItems(focused)
	}

	// A member name typed after a receiver nothing is known of: the
	// answer is the one the colon itself gets there, no list. The general
	// list is names that stand on their own, and its `Me:Method()` items
	// accepted here wrote `Me:Me:Method()` (feature.completion A21).
	if typingMemberName(cache.Tokens, line, column) {
		return []protocol.CompletionItem{}
	}

	// A name being written after :PROCEDURE, :CLASS, :LABEL, :REGION or
	// :BEGININLINECODE is new: the list's items are calls and names that
	// stand elsewhere, and the procedure itself among them, accepted, made
	// the header a call (`:PROCEDURE DoProc("Show")`).
	if namingAStatement(cache.Tokens, line, column) {
		return []protocol.CompletionItem{}
	}

	// Directly after the colon of such a receiver the same holds, asked
	// for as well as typed: what follows the colon is a member name, and
	// the general list has none (feature.completion A24).
	if afterReceiverColon(cache.Tokens, line, column) {
		return []protocol.CompletionItem{}
	}

	// Auto-triggered ':' with no context-aware match: show only keyword
	// completions (':' is the SSL keyword prefix). The full inventory is
	// reserved for explicit Ctrl+Space invocation — auto-popping it on
	// every member-access ':' produced a noisy popup that fought typing
	// flow. See issue #8.
	if params.Context != nil && params.Context.TriggerKind == protocol.CompletionTriggerKindTriggerCharacter {
		// Issues #11 / #12: only surface keywords when ':' begins a new
		// token (preceded by whitespace or SOL), and replace the typed ':'
		// via a TextEdit so selecting a keyword yields ':IF', not '::IF'.
		content, ok := s.documents.GetDocument(uri)
		if !ok {
			return []protocol.CompletionItem{}
		}
		if !colonStartsToken(content, params.Position) {
			return []protocol.CompletionItem{}
		}
		return keywordCompletionsForColonTrigger(params.Position)
	}

	classMethodContext := isClassMethodContext(cache.Tokens, cache.Procedures, line)
	dsFile := isDataSourceURI(uri)
	visibleVars := providers.VisibleVariablesAtPosition(cache.Tokens, cache.Procedures, cache.Variables, line, column)
	completions := providers.GetAllCompletions(providers.NonInlineProcedures(cache.Tokens, cache.Procedures), visibleVars, classMethodContext, dsFile, endpointFile)
	snippets := providers.GetSnippetCompletions(dsFile)

	items := make([]protocol.CompletionItem, 0, len(completions)+len(snippets))
	items = append(items, toProtocolCompletionItems(completions)...)
	items = append(items, toProtocolCompletionItems(snippets)...)

	return items
}

// contextAwareCompletions returns a focused completion list when the cursor
// is in a context that maps cleanly to one of the new providers helpers:
//
//   - `<BuiltInClass>{`           — constructor signatures for that class
//   - `Me:` / `Base:` (in a class) — the members the document's class
//     reaches: its own, included and inherited ones (issue #380)
//   - `<BuiltInClass>:`           — methods/properties of that class
//   - `Request:` / `Response:`    — the ambient's members (endpoint files)
//   - `<typedVar>:`               — members of the class or returns object
//     a producer chain assigned to the variable (issue #123)
//
// Returns nil when no context applies; the caller falls back to the full
// completion list.
func (s *SSLServer) contextAwareCompletions(uri string, cache *DocumentCache, line, column int, endpointFile bool) []providers.CompletionItem {
	// Find the most recently emitted token that ends at or before the
	// cursor. We then peek at the token immediately before it for context.
	idx := indexOfTokenBefore(cache.Tokens, line, column)
	if idx < 0 {
		return nil
	}

	// A member name being typed keeps the context of its colon: after
	// `Me:Coun` the list is the one `Me:` gave, and the editor narrows it
	// by the letters typed (feature.completion A21).
	if colon := memberNameColon(cache.Tokens, idx, line, column, false); colon >= 0 {
		idx = colon
	}
	prev := cache.Tokens[idx]

	switch prev.Text {
	case "{":
		// Constructor context: previous non-trivial token must be a standalone built-in class name.
		if prior := indexOfPriorSignificantToken(cache.Tokens, idx); prior >= 0 {
			tok := cache.Tokens[prior]
			if providers.IsStandaloneCompletionReceiver(cache.Tokens, prior) && constants.IsSSLClass(tok.Text) {
				return providers.GetClassConstructorCompletions(tok.Text)
			}
		}
	case ":":
		// Member-access context.
		if prior := indexOfPriorSignificantToken(cache.Tokens, idx); prior >= 0 {
			tok := cache.Tokens[prior]
			if !providers.IsStandaloneCompletionReceiver(cache.Tokens, prior) {
				return nil
			}
			switch {
			case strings.EqualFold(tok.Text, "Me"), strings.EqualFold(tok.Text, "Base"):
				// The class is the one this document declares, whatever
				// its name — never a built-in class of the same name
				// (issue #380). No member known falls through to the
				// unknown-receiver response.
				if className := enclosingClassName(cache.Tokens); className != "" {
					base := strings.EqualFold(tok.Text, "Base")
					sources := s.classMemberSources(uri, cache, className, base)
					if items := providers.GetUserClassMemberCompletions(sources, base); items != nil {
						return items
					}
				}
			case constants.IsSSLClass(tok.Text):
				return providers.GetClassMemberCompletions(tok.Text)
			default:
				// Typed receivers — class instances and returns objects
				// tracked through producer chains (issue #123 D2), checked
				// before workspace classes, endpoint ambients, and UDObject
				// shapes, with any ad-hoc shape-augmented properties merged in.
				receivers := providers.InferReceivers(cache.Tokens, cache.Procedures, cache.Variables, endpointFile)
				shape, shaped := receivers.ShapeAtPosition(tok.Text, tok.Line, tok.Column)
				if below := propertyBelow(shape, cache.Tokens, idx); below >= 0 {
					shape.Properties = slices.Delete(slices.Clone(shape.Properties), below, below+1)
					// With nothing else known of it, the receiver is one
					// nothing is known of.
					shaped = len(shape.Properties) > 0
				}
				if typeName := receivers.TypeAtPosition(tok.Text, tok.Line, tok.Column); typeName != "" {
					if items := providers.GetTypedMemberCompletions(typeName); items != nil {
						return append(items, mergeShapeCompletions(items, shape)...)
					}
				}
				// A variable whose class is settled holds an object of a
				// class the workspace declares: its members are the ones
				// `Me:` lists inside that class, then the properties this
				// script gave the object (feature.completion, "Class
				// members"). Checked ahead of endpoint ambients so an
				// undeclared `Request := CreateUdObject("Rules.DueRule")`
				// agrees with hover.
				settled := false
				if class := providers.SettledClass(cache.Tokens, prior); class != "" {
					settled = true
					if items := providers.GetUserClassMemberCompletions(s.objectMemberSources(class), false); items != nil {
						return append(items, mergeShapeCompletions(items, shape)...)
					}
				}
				// Endpoint ambients (issue #123 D1) when not shadowed by a
				// visible variable, code-block parameter, direct reassignment,
				// or settled workspace class.
				visible := providers.VisibleVariablesAtPosition(cache.Tokens, cache.Procedures, cache.Variables, line, column)
				block := providers.CodeBlockAt(cache.Tokens, line, column)
				if !settled && !block.HasParameter(tok.Text) && !hasVisibleVariable(visible, tok.Text) && !receivers.AssignedAtPosition(tok.Text, tok.Line, tok.Column) {
					if typeName := providers.AmbientReceiverType(tok.Text, endpointFile); typeName != "" {
						if items := providers.GetTypedMemberCompletions(typeName); items != nil {
							return append(items, mergeShapeCompletions(items, shape)...)
						}
					}
				}
				// Issue #7: variable bound to an inferred UDObject shape.
				if shaped {
					return providers.ShapeCompletions(shape)
				}
			}
		}
	}

	return nil
}

// memberNameColon returns the index of the member-access colon when the
// token at idx is a member name that ends at the cursor (`oMail:Su|`): an
// identifier with a colon before it and a receiver before that.
// Otherwise -1.
//
// White space may stand between the colon and the name (`Me: Su`): the
// SSL runner reads it as none (feature.call_graph A24), and such a colon
// cannot be the start of a keyword. The receiver is found as it is for
// the colon itself, across spaces and a line break (`oMail` / `:Su` on a
// continuation line), unless attached is set and the name stands against
// the colon: then the receiver has to stand directly against the colon
// too. That is the test for a colon that cannot be the start of a
// keyword, which a colon after a space or at the start of a line can be
// (`:RETU`).
func memberNameColon(tokens []lexer.Token, idx, line, column int, attached bool) int {
	if idx < 2 {
		return -1
	}
	name := tokens[idx]
	if name.Type != lexer.TokenIdentifier || name.Line != line || name.Column+name.RuneLen() != column {
		return -1
	}
	colonIdx := idx - 1
	for colonIdx > 0 && (tokens[colonIdx].Type == lexer.TokenWhitespace || tokens[colonIdx].Type == lexer.TokenComment) {
		colonIdx--
	}
	if colon := tokens[colonIdx]; colon.Type != lexer.TokenPunctuation || colon.Text != ":" {
		return -1
	}
	at := colonIdx - 1
	if !attached || colonIdx != idx-1 {
		at = indexOfPriorSignificantToken(tokens, colonIdx)
	}
	if at < 0 {
		return -1
	}
	if endsReceiverAt(tokens, at) {
		return colonIdx
	}
	return -1
}

// typingMemberName reports whether the cursor is at or inside a member
// name being typed directly after a receiver and its colon.
func typingMemberName(tokens []lexer.Token, line, column int) bool {
	// Directly after a string or a `}` the lexer reads the colon and the
	// name as one token, shaped like a keyword (`"abc":Su`, `Email{}:Su`).
	// Check both the token containing the cursor (`"abc":Su|bject`) and the
	// token ending at the cursor (`"abc":Su|`).
	for _, idx := range []int{tokenContainingPosition(tokens, line, column), indexOfTokenBefore(tokens, line, column)} {
		if idx < 1 {
			continue
		}
		if name, receiver := tokens[idx], tokens[idx-1]; name.Type == lexer.TokenKeyword &&
			name.Line == line && name.Column < column && column <= name.Column+name.RuneLen() {
			if strings.HasPrefix(name.Text, ":") && receiver.Offset+receiver.RuneLen() == name.Offset && endsReceiverAt(tokens, idx-1) {
				return true
			}
		}
	}
	idx := indexOfTokenBefore(tokens, line, column)
	if idx < 1 {
		return false
	}
	return memberNameColon(tokens, idx, line, column, true) >= 0
}

// namingAStatement reports whether the cursor is on the name a
// :PROCEDURE, :CLASS, :LABEL, :REGION or :BEGININLINECODE statement
// declares, or at the place it goes.
func namingAStatement(tokens []lexer.Token, line, column int) bool {
	idx := tokenContainingPosition(tokens, line, column)
	if idx >= 0 && tokens[idx].Type == lexer.TokenIdentifier && tokens[idx].Line == line {
		idx = indexOfPriorSignificantToken(tokens, idx)
	} else {
		idx = indexOfTokenBefore(tokens, line, column)
		if idx < 0 {
			return false
		}
		if t := tokens[idx]; t.Type == lexer.TokenIdentifier && t.Line == line && t.Column+t.RuneLen() == column {
			idx = indexOfPriorSignificantToken(tokens, idx)
		} else if t.Line != line {
			return false
		}
	}
	if idx < 0 || tokens[idx].Type != lexer.TokenKeyword {
		return false
	}
	switch strings.ToUpper(tokens[idx].Text) {
	case ":PROCEDURE", ":CLASS", ":LABEL", ":REGION", ":BEGININLINECODE":
		return true
	}
	return false
}

// afterReceiverColon reports whether the last token that ends before the
// cursor, on the cursor's line, is a colon that stands directly against a
// receiver (`oOther:|`, `aRows[1]:|`, `"abc":|`): the cursor is where the
// member name goes, or inside the one that stands there. Such a colon is
// member access and cannot begin a keyword, which a colon after a space or
// at the start of a line can.
func afterReceiverColon(tokens []lexer.Token, line, column int) bool {
	idx := indexOfTokenBefore(tokens, line, column)
	if idx < 1 {
		return false
	}
	colon := tokens[idx]
	if colon.Type != lexer.TokenPunctuation || colon.Text != ":" || colon.Line != line {
		return false
	}
	return endsReceiverAt(tokens, idx-1)
}

// endsReceiverAt reports whether tokens[i] can end a member-access receiver,
// including code blocks (`{|a| a}`), dotted names (`a.b`, `o.prop`,
// `o.2.Request`), digit-bearing dotted names (`a.v2`, `a.sub_1`), and
// malformed dot-glued receiver chains (`o.2`, `o.b.`, `o.`, `o.t.`, `o.AND.`).
func endsReceiverAt(tokens []lexer.Token, i int) bool {
	if i < 0 || i >= len(tokens) {
		return false
	}
	t := tokens[i]
	if endsReceiver(t) {
		return true
	}
	if i == 0 || tokens[i-1].Offset+tokens[i-1].RuneLen() != t.Offset {
		return false
	}
	switch t.Type {
	case lexer.TokenNumber:
		if dottedMemberToken(tokens[i-1]) {
			return true
		}
		if strings.HasPrefix(t.Text, ".") || strings.HasSuffix(tokens[i-1].Text, ".") {
			return endsReceiverAt(tokens, i-1)
		}
		if i >= 3 && tokens[i-1].Type == lexer.TokenOperator && (tokens[i-1].Text == "+" || tokens[i-1].Text == "-") &&
			tokens[i-2].Offset+tokens[i-2].RuneLen() == tokens[i-1].Offset &&
			tokens[i-3].Offset+tokens[i-3].RuneLen() == tokens[i-2].Offset &&
			(strings.EqualFold(tokens[i-2].Text, "e") || strings.EqualFold(tokens[i-2].Text, ".e")) &&
			endsReceiverAt(tokens, i-3) {
			return true
		}
	case lexer.TokenUnknown:
		return strings.HasPrefix(t.Text, ".") && endsReceiverAt(tokens, i-1)
	case lexer.TokenKeyword:
		return (strings.EqualFold(t.Text, ".T.") || strings.EqualFold(t.Text, ".F.")) && endsReceiverAt(tokens, i-1)
	case lexer.TokenOperator:
		if (strings.EqualFold(t.Text, ".AND.") || strings.EqualFold(t.Text, ".OR.") || strings.EqualFold(t.Text, ".NOT.")) && endsReceiverAt(tokens, i-1) {
			return true
		}
		return i >= 2 && (t.Text == "+" || t.Text == "-") &&
			tokens[i-2].Offset+tokens[i-2].RuneLen() == tokens[i-1].Offset &&
			(strings.EqualFold(tokens[i-1].Text, "e") || strings.EqualFold(tokens[i-1].Text, ".e")) &&
			endsReceiverAt(tokens, i-2)
	}
	return false
}

// dottedMemberToken reports whether tok is a dot-prefixed member/dotted-name
// fragment (`.b`, `.prop`, `.v`, `.Request`) lexed as TokenUnknown.
func dottedMemberToken(tok lexer.Token) bool {
	if tok.Type != lexer.TokenUnknown || len(tok.Text) < 2 || tok.Text[0] != '.' {
		return false
	}
	for _, r := range tok.Text[1:] {
		if !(r == '_' || r >= 'a' && r <= 'z' || r >= 'A' && r <= 'Z' || r >= '0' && r <= '9') {
			return false
		}
	}
	return true
}

// endsReceiver reports whether tok can be the last token of what a member
// is asked of: a name, a string, a code block, NIL, a dotted member fragment,
// or what a `)`, `]` or `}` closes.
func endsReceiver(tok lexer.Token) bool {
	switch tok.Type {
	case lexer.TokenIdentifier, lexer.TokenString, lexer.TokenCodeBlock:
		return true
	case lexer.TokenKeyword:
		return strings.EqualFold(tok.Text, "NIL")
	case lexer.TokenPunctuation:
		return tok.Text == ")" || tok.Text == "]" || tok.Text == "}"
	case lexer.TokenUnknown:
		return dottedMemberToken(tok)
	}
	return false
}

// propertyBelow returns the index of the property shape has from the name
// that follows the colon at index colon on a later line, or -1.
//
// A statement runs to its `;`, so `oRow:` typed above `sText := "a";`
// reads as `oRow:sText := "a";`, an assignment to a property, until the
// line is finished (the SSL runner in the sibling project takes the two
// lines as that assignment too). Completion after that colon then offered
// `sText` as a property of the object, on no other ground than the
// statement on the next line.
func propertyBelow(shape providers.UDObjectShape, tokens []lexer.Token, colon int) int {
	next := indexOfNextSignificantToken(tokens, colon)
	if next < 0 || tokens[next].Line <= tokens[colon].Line {
		return -1
	}
	for i, prop := range shape.Properties {
		if prop.Line == tokens[next].Line && prop.Column == tokens[next].Column {
			return i
		}
	}
	return -1
}

// mergeShapeCompletions returns the shape-augmented properties of a variable
// that aren't already present (by label, case-insensitive) in the typed
// member list — a typed receiver can carry ad-hoc `oVar:prop := ...`
// properties on top of its class/returns-object members.
func mergeShapeCompletions(existing []providers.CompletionItem, shape providers.UDObjectShape) []providers.CompletionItem {
	shapeItems := providers.ShapeCompletions(shape)
	if len(shapeItems) == 0 {
		return nil
	}
	seen := make(map[string]struct{}, len(existing))
	for _, it := range existing {
		seen[strings.ToLower(it.Label)] = struct{}{}
	}
	var out []providers.CompletionItem
	for _, it := range shapeItems {
		if _, dup := seen[strings.ToLower(it.Label)]; dup {
			continue
		}
		out = append(out, it)
	}
	return out
}

// isDoProcStringContext reports whether the cursor at (line, column) sits
// inside a string literal that is the first positional argument of a
// `DoProc(...)` or `ExecFunction(...)` call. It tolerates a cursor positioned
// anywhere within the string (including at the closing quote) and is
// case-insensitive on the function name.
func isDoProcStringContext(tokens []lexer.Token, line, column int) bool {
	return dispatchCallee(tokens, line, column) != ""
}

// dispatchCallee returns "doproc" or "execfunction" when the position is
// in the string that is the first argument of that call, or "".
func dispatchCallee(tokens []lexer.Token, line, column int) string {
	stringIdx := tokenContainingPosition(tokens, line, column)
	if stringIdx < 0 || tokens[stringIdx].Type != lexer.TokenString {
		return ""
	}

	parenIdx := indexOfPriorSignificantToken(tokens, stringIdx)
	if parenIdx < 0 || tokens[parenIdx].Text != "(" {
		return ""
	}

	nameIdx := indexOfPriorSignificantToken(tokens, parenIdx)
	if nameIdx < 0 || tokens[nameIdx].Type != lexer.TokenIdentifier {
		return ""
	}
	if prev := indexOfPriorSignificantToken(tokens, nameIdx); prev >= 0 && tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":" {
		return ""
	}
	if providers.IsDotGluedName(tokens, nameIdx) {
		return ""
	}
	if name := strings.ToLower(tokens[nameIdx].Text); name == "doproc" || name == "execfunction" {
		return name
	}
	return ""
}

// identifierTokenAt returns the index of the TokenIdentifier touching the
// 1-based (line, column) position (including its start and end boundaries),
// or -1 if none does. Unlike tokenContainingPosition, it never gets shadowed
// at offset 0 by preceding whitespace or punctuation.
func identifierTokenAt(tokens []lexer.Token, line, column int) int {
	for i, tok := range tokens {
		if tok.Type != lexer.TokenIdentifier || tok.Line != line {
			continue
		}
		if column >= tok.Column && column <= tok.Column+tok.RuneLen() {
			return i
		}
	}
	return -1
}

// hasVisibleVariable reports whether name matches any variable visible in scope.
func hasVisibleVariable(vars []parser.VariableInfo, name string) bool {
	for _, v := range vars {
		if strings.EqualFold(v.Name, name) {
			return true
		}
	}
	return false
}

// tokenContainingPosition returns the index of the token whose source range
// contains (line, column), or -1 if no token does. Multi-line tokens (strings,
// comments) are handled by counting newlines in the token text.
func tokenContainingPosition(tokens []lexer.Token, line, column int) int {
	for i := range tokens {
		tok := tokens[i]
		startLine := tok.Line
		startCol := tok.Column
		endLine := startLine
		endCol := startCol
		for _, r := range tok.Text {
			if r == '\n' {
				endLine++
				endCol = 1
			} else {
				endCol++
			}
		}
		within := false
		switch {
		case line == startLine && line == endLine:
			within = column >= startCol && column <= endCol
		case line == startLine:
			within = column >= startCol
		case line == endLine:
			within = column <= endCol
		case line > startLine && line < endLine:
			within = true
		}
		if within {
			return i
		}
	}
	return -1
}

// indexOfTokenBefore returns the index of the latest token whose end
// position is at or before (line, column). Whitespace, comment, and EOF
// tokens are skipped.
func indexOfTokenBefore(tokens []lexer.Token, line, column int) int {
	best := -1
	for i, tok := range tokens {
		if tok.Type == lexer.TokenWhitespace || tok.Type == lexer.TokenComment || tok.Type == lexer.TokenEOF {
			continue
		}
		// Runes, like the column: a byte count overshoots a string holding
		// non-ASCII text and hides every token after it (issue #379).
		endCol := tok.Column + tok.RuneLen()
		if tok.Line < line || (tok.Line == line && endCol <= column) {
			best = i
			continue
		}
		break
	}
	return best
}

// indexOfPriorSignificantToken returns the most recent non-whitespace,
// non-comment, non-EOF token strictly before idx, or -1 if none exists.
func indexOfPriorSignificantToken(tokens []lexer.Token, idx int) int {
	for j := idx - 1; j >= 0; j-- {
		tok := tokens[j]
		if tok.Type == lexer.TokenWhitespace || tok.Type == lexer.TokenComment || tok.Type == lexer.TokenEOF {
			continue
		}
		return j
	}
	return -1
}

// enclosingClassName returns the name of the class declared at the file's
// top level, or "" when the file is not a class.
func enclosingClassName(tokens []lexer.Token) string {
	name, _, ok := providers.ClassStatement(tokens)
	if !ok {
		return ""
	}
	return name
}

func indexOfNextSignificantToken(tokens []lexer.Token, idx int) int {
	for j := idx + 1; j < len(tokens); j++ {
		tok := tokens[j]
		if tok.Type == lexer.TokenWhitespace || tok.Type == lexer.TokenComment || tok.Type == lexer.TokenEOF {
			continue
		}
		return j
	}
	return -1
}

func isClassMethodContext(tokens []lexer.Token, procedures []parser.ProcedureInfo, line int) bool {
	if !providers.IsClassFile(tokens) {
		return false
	}

	return parser.FindProcedureAtLine(procedures, line) != nil
}

// handleHover handles hover requests.
func (s *SSLServer) handleHover(context *glsp.Context, params *protocol.HoverParams) (*protocol.Hover, error) {
	uri := canonicalURI(params.TextDocument.URI)
	version := s.documentVersion[uri]

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	// LSP positions are 0-based UTF-16; our functions expect 1-based
	// line and rune column.
	line, column := s.positionIn(uri, content, params.Position)
	s.syncLiveProcedures()
	// A SQL data source is read as its header and its placeholders.
	content, cache, _, column := s.symbolView(uri, version, content, line, column)
	// Inside a :BEGININLINECODE body, stored text is not SSL code: return no hover.
	if providers.InlineBodyAt(cache.Tokens)(providers.Position{Line: line - 1, Character: column - 1}) {
		return nil, nil
	}

	// The lexer keeps a code block as one token. Inside one, its content
	// answers as any other code does.
	tokens, procedures, variables := cache.Tokens, cache.Procedures, cache.Variables
	block := providers.CodeBlockAt(tokens, line, column)
	if block != nil {
		tokens = block.Tokens
		procedures, variables = block.SymbolsIn(cache.Tokens, line, column, procedures, variables)
	}

	// A class site, the name on :CLASS and a field's :DECLARE say what
	// definition lands on there: the method, the class, the field
	// (feature.hover, "Classes"). A site the workspace does not settle
	// says nothing here and is read as before.
	if block == nil {
		nav := s.classNav()
		if sym := nav.symbolAt(uri, line, column, true); sym != nil {
			if md := nav.hover(sym); md != "" {
				return &protocol.Hover{Contents: protocol.MarkupContent{Kind: protocol.MarkupKindMarkdown, Value: md}}, nil
			}
		}
	}

	// Check if we're inside a string or comment
	ctx := lexer.GetContextAtPosition(tokens, line, column)
	if ctx == lexer.ContextString {
		// Dispatch-target strings are the second string-hover exception
		// (after SQL placeholders): a dotted DoProc/ExecFunction target
		// that resolves cross-file shows the target's signature, and a
		// bare 1-part target keeps same-file semantics — mirroring
		// go-to-definition — showing the local procedure's hover
		// (feature.hover A17). A dispatch string is never an SQL string,
		// so checking first is safe; unresolvable targets fall through
		// to the suppression.
		if isDoProcStringContext(tokens, line, column) {
			if dt := providers.DispatchTargetAt(tokens, line, column); dt != nil {
				var md string
				if len(dt.Parts) >= 2 {
					md = (liveResolver{s}).dispatchHoverMarkdown(dt.Raw)
				}
				if md == "" && dt.IsDoProc {
					md = providers.ProcedureHoverMarkdown(dt.Raw, providers.NonInlineProcedures(cache.Tokens, cache.Procedures))
				}
				if md == "" && len(dt.Parts) == 1 {
					if syms := s.classNav().includedProcedure(uri, dt.Raw); dt.IsDoProc && len(syms) > 0 {
						md = (liveResolver{s}).renderResolutionHover([]IndexResolution{{URI: syms[0].uri, ProcName: syms[0].name}})
					}
				}
				if md != "" {
					return &protocol.Hover{
						Contents: protocol.MarkupContent{
							Kind:  protocol.MarkupKindMarkdown,
							Value: md,
						},
					}, nil
				}
			}
		}
		// RunDS target strings show the resolved data-source summary
		// (feature.hover A14); like dispatch targets, unresolvable ones
		// fall through to the string suppression.
		if dst := providers.DataSourceTargetAt(tokens, line, column); dst != nil {
			if md := (liveResolver{s}).dataSourceHoverMarkdown(dst.Raw); md != "" {
				return &protocol.Hover{
					Contents: protocol.MarkupContent{
						Kind:  protocol.MarkupKindMarkdown,
						Value: md,
					},
				}, nil
			}
		}
		// Inside a string - check for SQL placeholder hover
		hover := providers.GetSQLPlaceholderHoverFromToken(tokens, line, column)
		if hover != nil {
			return &protocol.Hover{
				Contents: protocol.MarkupContent{
					Kind:  protocol.MarkupKindMarkdown,
					Value: hover.Contents,
				},
			}, nil
		}
		// No SQL placeholder found, return no hover for strings
		return nil, nil
	} else if ctx == lexer.ContextComment {
		// Inside a comment - return no hover
		return nil, nil
	}

	// :INCLUDE targets hover with the resolved script's summary.
	if it := providers.IncludeTargetAt(tokens, line, column); it != nil {
		if md := (liveResolver{s}).includeHoverMarkdown(it.Raw); md != "" {
			return &protocol.Hover{
				Contents: protocol.MarkupContent{
					Kind:  protocol.MarkupKindMarkdown,
					Value: md,
				},
			}, nil
		}
	}

	endpointFile := isEndpointFile(uri, content, s.settingsFor(uri).EndpointPatterns)

	// Member hover for typed receivers and shape-inferred UDObject
	// receivers (feature.hover A15-A16, issue #123): a known receiver's
	// known member shows its detail; its unknown member is null, never an
	// unrelated symbol. Typed receivers (ambient Request/Response, class
	// instances, returns objects from producer chains) are checked before
	// UDObject shapes.
	if recv, member, ok := providers.MemberAccessAt(tokens, line, column); ok && !block.HasParameter(recv) {
		receivers := providers.InferReceivers(cache.Tokens, cache.Procedures, cache.Variables, endpointFile)
		typeName := receivers.TypeAtPosition(recv, line, column)
		if typeName == "" {
			visible := providers.VisibleVariablesAtPosition(cache.Tokens, cache.Procedures, cache.Variables, line, column)
			if !hasVisibleVariable(visible, recv) && !receivers.AssignedAtPosition(recv, line, column) && providers.SettledClassInScope(cache.Tokens, recv, line, column) == "" {
				typeName = providers.AmbientReceiverType(recv, endpointFile)
			}
		}
		shape, shaped := receivers.ShapeAtPosition(recv, line, column)
		if typeName != "" || shaped {
			md := ""
			if typeName != "" {
				md = providers.RenderTypedMemberHover(typeName, recv, member)
			}
			// A typed receiver can still carry ad-hoc shape-augmented
			// properties (`oClient:MyTag := ...`) — consult the shape
			// before answering null.
			if md == "" && shaped {
				md = providers.RenderUDObjectMemberHover(shape, recv, member)
			}
			if md == "" {
				return nil, nil
			}
			return &protocol.Hover{
				Contents: protocol.MarkupContent{
					Kind:  protocol.MarkupKindMarkdown,
					Value: md,
				},
			}, nil
		}
	}

	hover := providers.GetHover(
		content,
		line,
		column,
		procedures,
		variables,
	)
	if hover == nil && endpointFile {
		// Endpoint ambients (Request/Response) apply only to bare variable
		// references — never member accesses (oOther:Request), :LABEL/:REGION
		// names, dotted identifiers/dot-glued tails (Request.b, o.b.Request),
		// or shadowed code-block/local names. Check `tokens` (not `cache.Tokens`)
		// so code-block bodies also resolve endpoint ambients.
		if idx := identifierTokenAt(tokens, line, column); idx >= 0 && !block.HasParameter(tokens[idx].Text) && !providers.IsDottedOrDotGluedAt(cache.Tokens, line, column) {
			var role parser.IdentifierRole
			if block != nil {
				role = block.Role(idx)
			} else if roles := parser.IdentifierRoles(tokens); idx < len(roles) {
				role = roles[idx]
			}
			isBareVar := role == parser.RoleVariable || role == parser.RoleUnclassified
			prev := indexOfPriorSignificantToken(tokens, idx)
			afterColon := prev >= 0 && tokens[prev].Type == lexer.TokenPunctuation && tokens[prev].Text == ":"
			if isBareVar && !afterColon {
				hover = providers.GetEndpointAmbientHover(tokens[idx].Text)
			}
			if hover != nil {
				name := tokens[idx].Text
				receivers := providers.InferReceivers(cache.Tokens, cache.Procedures, cache.Variables, endpointFile)
				if receivers.AssignedAtPosition(name, line, column) || providers.SettledClassInScope(cache.Tokens, name, line, column) != "" {
					hover = nil
				}
			}
		}
	}

	if hover == nil {
		return nil, nil
	}

	return &protocol.Hover{
		Contents: protocol.MarkupContent{
			Kind:  protocol.MarkupKindMarkdown,
			Value: hover.Contents,
		},
	}, nil
}

// handleDefinition handles go-to-definition requests.
func (s *SSLServer) handleDefinition(context *glsp.Context, params *protocol.DefinitionParams) (any, error) {
	uri := canonicalURI(params.TextDocument.URI)
	version := s.documentVersion[uri]

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	content, cache, _, column := s.symbolView(uri, version, content, line, column)

	s.syncLiveProcedures()
	// A class site and the name on :CLASS go to the declaration in the
	// class: the method's name, the field's, the class's (feature.definition,
	// "Classes"). A site the workspace does not settle is read as before.
	var locations []providers.Location
	nav := s.classNav()
	if sym := nav.symbolAt(uri, line, column, false); sym != nil {
		locations = nav.declaration(sym)
	}
	for _, sym := range nav.includedProcedureAt(uri, cache.Tokens, line, column) {
		locations = append(locations, nav.declaration(sym)...)
	}
	if locations == nil {
		locations = providers.FindDefinitionCrossFile(
			content,
			cache.Tokens,
			line,
			column,
			uri,
			cache.Procedures,
			cache.Variables,
			liveResolver{s},
		)
	}

	switch len(locations) {
	case 0:
		return nil, nil
	case 1:
		// Preserve the historical single-Location wire shape.
		return s.outputPositions().location(locations[0]), nil
	default:
		return s.outputPositions().locations(locations), nil
	}
}

// handleReferences handles find references requests. Procedure subjects
// extend cross-file through dispatch call sites (issue #125,
// feature.references A10-A14); everything else — variables, parameters —
// keeps the single-file path, and a nil workspace index reproduces the
// single-file behavior exactly.
func (s *SSLServer) handleReferences(context *glsp.Context, params *protocol.ReferenceParams) ([]protocol.Location, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	// Get cached procedures and variables for scope-aware search
	version := s.documentVersion[uri]
	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	content, cache, _, column := s.symbolView(uri, version, content, line, column)
	s.syncLiveProcedures()

	// Cursor on a dotted dispatch string: the subject is the resolved
	// procedure, wherever it lives — same-file word matches would name an
	// unrelated local symbol. Entry-point subjects (2-part Cat.Script) and
	// unresolvable targets keep today's behavior (D5 deferred).
	if s.workspaceIndex != nil {
		if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil && len(dt.Parts) >= 2 {
			res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))
			if len(res) > 0 {
				if !res[0].IsEntry {
					return s.outputPositions().locations(s.crossFileProcedureReferences(
						res[0].URI, res[0].ProcName, params.Context.IncludeDeclaration)), nil
				}
				// Cross-file script entry point takes precedence over any
				// same-file dotted :PROCEDURE A.B; (consistent with definition/hover/callGraph).
				return nil, nil
			}
		}
	}

	// Cursor on a class site or on the name on :CLASS: the subject is the
	// method, the field or the class it reaches, wherever that is declared
	// (feature.references, "Classes").
	nav := s.classNav()
	if sym := nav.symbolAt(uri, line, column, false); sym != nil {
		return s.outputPositions().locations(nav.references(sym, params.Context.IncludeDeclaration, "")), nil
	}

	// Cursor on a 1-part DoProc of a procedure an included script has: the
	// subject is that procedure.
	if syms := nav.includedProcedureAt(uri, cache.Tokens, line, column); len(syms) > 0 {
		return s.outputPositions().locations(s.crossFileProcedureReferences(
			syms[0].uri, syms[0].name, params.Context.IncludeDeclaration)), nil
	}

	locations := providers.FindReferencesWithScope(
		content,
		line,
		column,
		uri,
		params.Context.IncludeDeclaration,
		cache.Procedures,
		cache.Variables,
	)
	if s.workspaceIndex != nil && len(locations) > 0 {
		filtered := locations[:0]
		for _, loc := range locations {
			if loc.URI == uri && s.dottedResolvesCrossFile(cache.Tokens, loc.Range.Start.Line+1, loc.Range.Start.Character+1) {
				continue
			}
			filtered = append(filtered, loc)
		}
		locations = filtered
	}

	// Cursor on a field of this file's class, written as a name of its
	// own (its :DECLARE): the member sites that reach the field follow.
	if providers.RenamesClassField(content, line, column, cache.Procedures, cache.Variables) {
		field := lexer.GetWordAtPosition(content, line, column)
		locations = append(locations, nav.sites(&classSymbol{kind: symbolField, uri: uri, name: field}, "")...)
	}

	// Cursor on a procedure defined in this file: extend with dispatch
	// sites across the workspace (plus dotted self-sites the same-file
	// whole-content match cannot see). A local/parameter that shadows the
	// procedure's name keeps the scope-aware single-file result (F3).
	// The method calls that reach it follow, whatever the index holds: a
	// class's own `Me:` calls need none.
	if word := lexer.GetWordAtPosition(content, line, column); word != "" {
		if procName, ok := procedureSubjectAt(cache, content, word, line, column); ok {
			if s.workspaceIndex != nil {
				locations = append(locations, s.dispatchSiteReferences(uri, procName, locations)...)
			}
			locations = append(locations, s.methodSiteReferences(uri, procName)...)
		}
	}

	return s.outputPositions().locations(locations), nil
}

// handleDocumentSymbol handles document symbol requests.
func (s *SSLServer) handleDocumentSymbol(context *glsp.Context, params *protocol.DocumentSymbolParams) (any, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	cache := s.documents.ParseDocument(uri, version)
	symbols := providers.GetDocumentSymbolsFromTokens(cache.Tokens, cache.AST)

	m := s.mapperFor(uri, content)
	result := make([]protocol.DocumentSymbol, 0, len(symbols))
	for _, sym := range symbols {
		docSym := convertDocumentSymbol(m, sym)
		result = append(result, docSym)
	}

	return result, nil
}

func (s *SSLServer) handleWorkspaceSymbol(context *glsp.Context, params *protocol.WorkspaceSymbolParams) ([]protocol.SymbolInformation, error) {
	if params == nil {
		return nil, nil
	}

	query := params.Query
	results := make([]protocol.SymbolInformation, 0)
	out := s.outputPositions()

	// Phase 1: Results from open documents (highest priority — most up-to-date)
	openURIs := s.documents.OpenURIs()
	for _, uri := range s.documents.AllDocuments() {
		version := s.documentVersion[uri]
		cache := s.documents.ParseDocument(uri, version)
		// Match the index's classification: procedures in a :CLASS file are
		// methods, so a symbol keeps its kind whether its file is open or not.
		kind := protocol.SymbolKindFunction
		if providers.IsClassFile(cache.Tokens) {
			kind = protocol.SymbolKindMethod
		}
		inline := providers.InlineBodyAt(cache.Tokens)
		for _, proc := range cache.Procedures {
			if inline(providers.ProcedureNameRange(cache.Tokens, proc).Start) {
				continue
			}
			if query != "" && !containsSubstring(proc.Name, query) {
				continue
			}
			// The location is the name: an editor puts the caret at its
			// start, where references and rename answer.
			results = append(results, protocol.SymbolInformation{
				Name:     proc.Name,
				Kind:     kind,
				Location: protocol.Location{URI: uri, Range: out.rng(uri, providers.ProcedureNameRange(cache.Tokens, proc))},
			})
		}
	}

	// Phase 2: Results from workspace index (excludes open documents)
	if s.workspaceIndex != nil {
		for _, sym := range s.workspaceIndex.SearchSymbols(query, openURIs) {
			// A file is read to convert the range only when it has to be:
			// a search lists up to 500 files. When the client keeps leading
			// byte-order marks, line-0 symbols must also shift past any BOM.
			nameRange := (*utf16Mapper)(nil).rng(sym.NameRange)
			if sym.HasAstral || (s.documents.ClientKeepsMarks() && sym.NameRange.Start.Line == 0) {
				nameRange = out.rng(sym.URI, sym.NameRange)
			}
			results = append(results, protocol.SymbolInformation{
				Name:     sym.Name,
				Kind:     protocol.SymbolKind(sym.Kind),
				Location: protocol.Location{URI: sym.URI, Range: nameRange},
			})
		}
	}

	// Cap results
	if len(results) > maxSymbolResults {
		results = results[:maxSymbolResults]
	}

	// No match is an empty list, not null (A5).
	return results, nil
}

func containsSubstring(value, query string) bool {
	if query == "" {
		return true
	}

	valueLower := strings.ToLower(value)
	queryLower := strings.ToLower(query)

	return strings.Contains(valueLower, queryLower)
}

// colonStartsToken reports whether the ':' just typed at `position` begins a
// new token — i.e. the character immediately before it is whitespace, or the
// ':' is at the start of a line.
//
// `position` points to the cursor location AFTER the ':' was inserted, so the
// ':' itself sits one UTF-16 unit before it. The position is converted to a
// byte offset in the line, so a non-ASCII character earlier on the line
// cannot shift the check (issue #258).
func colonStartsToken(content string, position protocol.Position) bool {
	lineStart := positionOffset(content, int(position.Line), 0)
	colon := positionOffset(content, int(position.Line), int(position.Character)) - 1
	if colon <= lineStart {
		return true
	}
	// The no-break space that stands for a kept byte-order mark is white
	// space to the lexer, like any other: a colon typed first in such a
	// file begins a keyword too.
	if strings.HasSuffix(content[:colon], markPlace) {
		return true
	}
	c := content[colon-1]
	return c == ' ' || c == '\t' || c == '\r'
}

// keywordCompletionsForColonTrigger builds keyword completion items for a
// ':' trigger. Each item carries a TextEdit that replaces the typed ':' with
// ':KEYWORD' so the editor cannot end up with '::KEYWORD'. See issue #12.
func keywordCompletionsForColonTrigger(position protocol.Position) []protocol.CompletionItem {
	// The typed ':' lives at the column before the cursor. At the start of
	// a line there is none to replace.
	colonRange := protocol.Range{Start: position, End: position}
	if position.Character > 0 {
		colonRange.Start.Character--
	}
	items := providers.GetKeywordCompletions()
	result := make([]protocol.CompletionItem, 0, len(items))
	plain := protocol.InsertTextFormatPlainText
	for _, c := range items {
		detail := c.Detail
		doc := protocol.MarkupContent{Kind: protocol.MarkupKindMarkdown, Value: c.Documentation}
		newText := c.InsertText
		edit := protocol.TextEdit{Range: colonRange, NewText: newText}
		var editAny any = edit
		result = append(result, protocol.CompletionItem{
			Label:            c.Label,
			Kind:             ptrTo(protocol.CompletionItemKind(c.Kind)),
			Detail:           &detail,
			Documentation:    &doc,
			InsertTextFormat: &plain,
			TextEdit:         editAny,
		})
	}
	return result
}

func toProtocolCompletionItems(items []providers.CompletionItem) []protocol.CompletionItem {
	result := make([]protocol.CompletionItem, 0, len(items))
	for _, c := range items {
		item := protocol.CompletionItem{
			Label:  c.Label,
			Kind:   ptrTo(protocol.CompletionItemKind(c.Kind)),
			Detail: &c.Detail,
			Documentation: &protocol.MarkupContent{
				Kind:  protocol.MarkupKindMarkdown,
				Value: c.Documentation,
			},
			InsertText:       &c.InsertText,
			InsertTextFormat: ptrTo(protocol.InsertTextFormat(c.InsertTextFormat)),
		}
		result = append(result, item)
	}
	return result
}

// replacingCompletionItems converts items that all replace one range of
// the document: what is typed of a name so far.
func replacingCompletionItems(items []providers.CompletionItem, replace protocol.Range) []protocol.CompletionItem {
	result := toProtocolCompletionItems(items)
	for i := range result {
		result[i].TextEdit = protocol.TextEdit{Range: replace, NewText: items[i].InsertText}
	}
	return result
}

func ensureRangeContainsSelection(fullRange providers.Range, selectionRange providers.Range) providers.Range {
	if isPositionBefore(selectionRange.Start, fullRange.Start) {
		fullRange.Start = selectionRange.Start
	}

	if isPositionAfter(selectionRange.End, fullRange.End) {
		fullRange.End = selectionRange.End
	}

	return fullRange
}

func isPositionBefore(left providers.Position, right providers.Position) bool {
	if left.Line != right.Line {
		return left.Line < right.Line
	}
	return left.Character < right.Character
}

func isPositionAfter(left providers.Position, right providers.Position) bool {
	if left.Line != right.Line {
		return left.Line > right.Line
	}
	return left.Character > right.Character
}

// convertDocumentSymbol converts our DocumentSymbol to protocol.DocumentSymbol,
// its ranges mapped to UTF-16 by m.
func convertDocumentSymbol(m *utf16Mapper, sym providers.DocumentSymbol) protocol.DocumentSymbol {
	rangeToUse := ensureRangeContainsSelection(sym.Range, sym.SelectionRange)
	selectionRange := sym.SelectionRange

	docSym := protocol.DocumentSymbol{
		Name:           sym.Name,
		Kind:           protocol.SymbolKind(sym.Kind),
		Range:          m.rng(rangeToUse),
		SelectionRange: m.rng(selectionRange),
	}

	if sym.Detail != "" {
		docSym.Detail = &sym.Detail
	}

	if len(sym.Children) > 0 {
		children := make([]protocol.DocumentSymbol, 0, len(sym.Children))
		for _, child := range sym.Children {
			children = append(children, convertDocumentSymbol(m, child))
		}
		docSym.Children = children
	}

	return docSym
}

// handleFoldingRange handles folding range requests.
func (s *SSLServer) handleFoldingRange(context *glsp.Context, params *protocol.FoldingRangeParams) ([]protocol.FoldingRange, error) {
	uri := canonicalURI(params.TextDocument.URI)

	if _, ok := s.documents.GetDocument(uri); !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	cache := s.documents.ParseDocument(uri, version)
	ranges := providers.GetFoldingRangesFromTokens(cache.Tokens, cache.AST)

	result := make([]protocol.FoldingRange, 0, len(ranges))
	for _, r := range ranges {
		fr := protocol.FoldingRange{
			StartLine: protocol.UInteger(r.StartLine),
			EndLine:   protocol.UInteger(r.EndLine),
		}

		switch r.Kind {
		case "comment":
			kind := string(protocol.FoldingRangeKindComment)
			fr.Kind = &kind
		case "region":
			kind := string(protocol.FoldingRangeKindRegion)
			fr.Kind = &kind
		}

		result = append(result, fr)
	}

	return result, nil
}

// handleSignatureHelp handles signature help requests.
func (s *SSLServer) handleSignatureHelp(context *glsp.Context, params *protocol.SignatureHelpParams) (*protocol.SignatureHelp, error) {
	uri := canonicalURI(params.TextDocument.URI)

	if _, ok := s.documents.GetDocument(uri); !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	cache := s.documents.ParseDocument(uri, version)

	// The client's UTF-16 character offset becomes a rune index in place,
	// the unit the providers count in (issue #258).
	params.Position = s.runePosition(uri, params.Position)

	// The SQL of a SQL data source is not SSL: a function called there is
	// the database's, and SSL's of the same name has other parameters.
	if isDataSourceURI(uri) {
		if content, ok := s.documents.GetDocument(uri); ok {
			if _, _, inSQL := providers.DataSourceSQLCompletion(content, int(params.Position.Line)+1, int(params.Position.Character)+1); inSQL {
				return nil, nil
			}
		}
	}

	// Get signature help - LSP positions are 0-based, our functions expect 1-based
	help := providers.GetSignatureHelpFromTokens(
		cache.Tokens,
		int(params.Position.Line)+1,
		int(params.Position.Character)+1,
	)

	if help == nil {
		return nil, nil
	}

	// Convert to protocol types
	signatures := make([]protocol.SignatureInformation, 0, len(help.Signatures))
	for _, sig := range help.Signatures {
		params := make([]protocol.ParameterInformation, 0, len(sig.Parameters))
		for _, param := range sig.Parameters {
			params = append(params, protocol.ParameterInformation{
				Label: param.Label,
				Documentation: &protocol.MarkupContent{
					Kind:  protocol.MarkupKindMarkdown,
					Value: param.Documentation,
				},
			})
		}

		signatures = append(signatures, protocol.SignatureInformation{
			Label: sig.Label,
			Documentation: &protocol.MarkupContent{
				Kind:  protocol.MarkupKindMarkdown,
				Value: sig.Documentation,
			},
			Parameters: params,
		})
	}

	return &protocol.SignatureHelp{
		Signatures:      signatures,
		ActiveSignature: ptrTo(protocol.UInteger(help.ActiveSignature)),
		ActiveParameter: ptrTo(protocol.UInteger(help.ActiveParameter)),
	}, nil
}

// handleFormatting handles document formatting requests.
func (s *SSLServer) handleFormatting(context *glsp.Context, params *protocol.DocumentFormattingParams) ([]protocol.TextEdit, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	// SQL-mode data source (plain SQL or directives-then-SQL): the SSL
	// formatter would inject semicolons and re-case bind variables, so
	// return no edits (feature.formatting A9, issues #84/#104).
	if isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {
		return nil, nil
	}

	// Get formatting edits. The white space the server holds for a
	// byte-order mark is no part of the text to lay out, and neither is
	// a further mark after it: what follows them is formatted, and what
	// comes back for the first line is as many places further right.
	if s.documents.HasBareCR(uri) {
		return s.formatBareCR(uri, content), nil
	}
	if s.documents.HasMark(uri) {
		places, bytes := leadingMarks(content)
		edits := providers.FormatDocument(content[bytes:], s.formattingFor(uri))
		if formatsToItself(edits, content[bytes:]) {
			return []protocol.TextEdit{}, nil
		}
		for i := range edits {
			r := &edits[i].Range
			if r.Start.Line == 0 {
				r.Start.Character += places
			}
			if r.End.Line == 0 {
				r.End.Character += places
			}
		}
		return s.mapperFor(uri, content).textEdits(edits), nil
	}
	edits := providers.FormatDocument(content, s.formattingFor(uri))
	if formatsToItself(edits, content) {
		return []protocol.TextEdit{}, nil
	}

	return s.mapperFor(uri, content).textEdits(edits), nil
}

// formatsToItself reports whether a whole-document format of text gives
// text back. The answer is then no edit: a whole-document edit of the
// same text made the client send the document again, and the server
// check it again, for nothing.
func formatsToItself(edits []providers.TextEdit, text string) bool {
	return len(edits) == 1 && edits[0].NewText == text
}

// formatBareCR formats the open document uri, whose client's text has a
// line end of CR alone. The output has LF line endings, so the whole
// text is replaced, also when nothing else changes; a CR inside a string
// or a `:REGION` body is part of a value and stays as the client has it
// (feature.formatting A10). content is the stored text, in which every
// line is one the client counts.
// formattingFor is the formatting settings for the document at uri: a
// data source's say so.
func (s *SSLServer) formattingFor(uri string) providers.FormattingOptions {
	opts := s.settingsFor(uri).Formatting
	opts.DataSource = isDataSourceURI(uri)
	return opts
}

func (s *SSLServer) formatBareCR(uri, content string) []protocol.TextEdit {
	raw, _ := s.documents.ClientText(uri)
	// The client's text without the marks at its start, which stay.
	places, bytes := 0, 0
	if s.documents.HasMark(uri) {
		places, bytes = leadingMarks(content)
		raw = raw[len(providers.ByteOrderMark)+bytes-len(markPlace):]
	}
	formatted := providers.KeepValueLineEnds(raw)
	if providers.HasUnterminatedString(formatted) {
		return nil
	}
	if edits := providers.FormatDocument(formatted, s.formattingFor(uri)); len(edits) > 0 {
		formatted = edits[0].NewText
	}
	if formatted == raw {
		return nil
	}
	lastLine := strings.Count(content, "\n")
	lastStart := strings.LastIndexByte(content, '\n') + 1
	whole := providers.Range{
		Start: providers.Position{Line: 0, Character: places},
		End:   providers.Position{Line: lastLine, Character: utf8.RuneCountInString(content[lastStart:])},
	}
	return s.mapperFor(uri, content).textEdits([]providers.TextEdit{{Range: whole, NewText: formatted}})
}

// handleRangeFormatting handles document range formatting requests.
func (s *SSLServer) handleRangeFormatting(context *glsp.Context, params *protocol.DocumentRangeFormattingParams) ([]protocol.TextEdit, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	// Same SQL-mode gate as handleFormatting (feature.formatting A9).
	if isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {
		return nil, nil
	}

	// A CR alone inside a string or a :REGION body is part of a value,
	// and the stored text holds LF there: an edit over such lines would
	// write the LF into the value. Format Document handles it; a
	// selection in such a document is left as it is.
	if s.documents.HasBareCR(uri) {
		if raw, _ := s.documents.ClientText(uri); providers.KeepValueLineEnds(raw) != providers.LineEndsAsLF(raw) {
			return nil, nil
		}
	}

	// Get formatting edits for the specified range. The provider widens
	// the range to whole lines and ignores both characters, so they need
	// no conversion from UTF-16.
	// The white space the server holds for a byte-order mark is no part
	// of the first line: with it there, the line's own indentation would
	// not be read as the selection's. The lines are formatted without it,
	// and what comes back for the first line is one place further right.
	text := content
	marked := s.documents.HasMark(uri)
	places := 0
	if marked {
		var bytes int
		places, bytes = leadingMarks(content)
		text = content[bytes:]
	}
	edits := providers.FormatDocumentRange(
		text,
		int(params.Range.Start.Line),
		lastSelectedLine(params.Range),
		int(params.Range.End.Character),
		s.formattingFor(uri),
	)
	if marked {
		for i := range edits {
			r := &edits[i].Range
			if r.Start.Line == 0 {
				r.Start.Character += places
			}
			if r.End.Line == 0 {
				r.End.Character += places
			}
		}
	}

	return s.mapperFor(uri, content).textEdits(edits), nil
}

// lastSelectedLine is the last line a selection holds text of. One that
// ends at the start of a line ends with the line before: selecting whole
// lines sends that (Shift+Down), and the line the cursor rests on is not
// in the selection (feature.formatting A18).
func lastSelectedLine(r protocol.Range) int {
	if r.End.Character == 0 && r.End.Line > r.Start.Line {
		return int(r.End.Line) - 1
	}
	return int(r.End.Line)
}

// prepareRenameAt resolves PrepareRename with workspace precedence: when a
// dotted dispatch target resolves cross-file, that target takes precedence
// over any same-file dotted :PROCEDURE A.B; (consistent with definition, hover,
// callGraph, references, and rename).
func (s *SSLServer) prepareRenameAt(uri, content string, cache *DocumentCache, line, column int) *providers.PrepareRenameResult {
	if s.workspaceIndex != nil {
		if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil && len(dt.Parts) >= 2 {
			s.syncLiveProcedures()
			if res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw)); len(res) > 0 {
				return providers.PrepareRenameDispatchTarget(cache.Tokens, line, column)
			}
		}
	}
	return providers.PrepareRename(
		content,
		line,
		column,
		uri,
		cache.Procedures,
		cache.Variables,
	)
}

// handlePrepareRename handles prepare rename requests.
func (s *SSLServer) handlePrepareRename(context *glsp.Context, params *protocol.PrepareRenameParams) (any, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	stored := content
	content, cache, _, column := s.symbolView(uri, version, content, line, column)
	result := s.prepareRenameAt(uri, content, cache, line, column)

	if result == nil || s.namesAScript(cache, line, column) {
		return nil, nil
	}
	// What rename refuses whatever the new name, prepare refuses too, so
	// an editor does not ask for a name it cannot use, and for the reason
	// rename gives: the other scripts' checks go first, as there.
	if err := s.renameWaitsForTheIndex(content, line, column); err != nil {
		return nil, err
	}
	defer s.keepAnswers()()
	if err := s.variableSharedByInclude(uri, content, cache, line, column); err != nil {
		return nil, err
	}
	if why := providers.RenameSplitsABinding(content, line, column, cache.Procedures, cache.Variables); why != "" {
		return nil, fmt.Errorf("cannot rename: %s", why)
	}

	return protocol.RangeWithPlaceholder{
		Range:       s.mapperFor(uri, stored).rng(result.Range),
		Placeholder: result.Placeholder,
	}, nil
}

// namesAScript reports whether the cursor is on a dotted dispatch string
// that names a script, not a procedure (`ExecFunction("Core.Lib")`):
// renaming a script is renaming its file, so prepare rename refuses.
func (s *SSLServer) namesAScript(cache *DocumentCache, line, column int) bool {
	if s.workspaceIndex == nil {
		return false
	}
	dt := providers.DispatchTargetAt(cache.Tokens, line, column)
	if dt == nil || len(dt.Parts) < 2 {
		return false
	}
	res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))
	return len(res) > 0 && !slices.ContainsFunc(res, func(r IndexResolution) bool { return !r.IsEntry })
}

// countTargets says what a dispatch target may mean: "2 procedures", or
// "1 script and 1 procedure" when a candidate is a script's entry point.
func countTargets(res []IndexResolution) string {
	scripts := 0
	for _, r := range res {
		if r.IsEntry {
			scripts++
		}
	}
	of := func(n int, what string) string {
		if n == 1 {
			return "1 " + what
		}
		return fmt.Sprintf("%d %ss", n, what)
	}
	if scripts == 0 {
		return of(len(res), "procedure")
	}
	return of(scripts, "script") + " and " + of(len(res)-scripts, "procedure")
}

// handleRename handles rename requests. Procedure subjects rename
// workspace-wide through dispatch call sites (issue #125, feature.rename
// A9-A15); class-file procedures refuse the cross-file path (D8) and keep
// same-file behavior; a nil workspace index reproduces the single-file
// rename exactly.
func (s *SSLServer) handleRename(context *glsp.Context, params *protocol.RenameParams) (*protocol.WorkspaceEdit, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	stored := content
	content, cache, dataSource, column := s.symbolView(uri, version, content, line, column)
	// Rename refuses where prepare rename refuses: a client may skip
	// prepare, and the procedure paths below reach other files.
	if s.prepareRenameAt(uri, content, cache, line, column) == nil {
		if providers.RenamesClassField(content, line, column, cache.Procedures, cache.Variables) {
			field := lexer.GetWordAtPosition(content, line, column)
			return nil, fmt.Errorf("cannot rename: '%s' is a field of this class, used as Me:%s and through its objects, here and in other files; rename does not edit member names", field, field)
		}
		return nil, nil
	}
	// A new name that is no user name (`Me`, a keyword) is refused with
	// no edits, and said, before any other check gives a reason that is
	// not it.
	if !providers.IsValidNewName(params.NewName) {
		return nil, fmt.Errorf("cannot rename: '%s' is not a name rename gives: a name starts with a letter or '_', then letters, digits or '_', and is not a keyword, a built-in function or class, NIL, Me, Base or Constructor", params.NewName)
	}
	if dataSource {
		// A parameter renamed to another parameter's name, or to an
		// `@name` the SQL already has, would become one with it.
		word := lexer.GetWordAtPosition(content, line, column)
		if word != "" && !strings.EqualFold(word, params.NewName) && providers.DataSourceNameTaken(stored, params.NewName) {
			return nil, fmt.Errorf("cannot rename: '%s' is already used where this symbol is", params.NewName)
		}
	}
	if providers.RenameMakesAMarkerANumber(content, line, column, params.NewName, cache.Procedures, cache.Variables) {
		return nil, fmt.Errorf("cannot rename: this name stands in a ?name? placeholder of SQL, where SQLExecute reads '%s' as a number, not a variable", params.NewName)
	}
	s.syncLiveProcedures()
	if err := s.renameWaitsForTheIndex(content, line, column); err != nil {
		return nil, err
	}
	defer s.keepAnswers()()
	// A name taken in this file refuses the rename whatever other files
	// hold: the cheap look goes before theirs.
	if providers.RenameNameMayBeBuilt(content, line, column, params.NewName, cache.Procedures, cache.Variables) {
		return nil, fmt.Errorf("cannot rename: '%s' may be a name this file builds where it runs (a ?name? placeholder of SQL made of pieces, GetByName or ExecUdf of built text), which would find this variable; rename does not edit that", params.NewName)
	}
	if providers.RenameConflicts(content, line, column, params.NewName, cache.Procedures, cache.Variables) {
		return nil, fmt.Errorf("cannot rename: '%s' is already used where this symbol is", params.NewName)
	}
	if err := s.variableSharedByInclude(uri, content, cache, line, column); err != nil {
		return nil, err
	}
	if err := s.variableNameTakenByInclude(uri, content, cache, line, column, params.NewName); err != nil {
		return nil, err
	}

	if s.workspaceIndex != nil {
		// Subject: dotted dispatch string under the cursor. Conservative
		// end to end — the subject itself must resolve unambiguously to a
		// procedure (D1); entry points are out of scope (D4/D5).
		if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil && len(dt.Parts) >= 2 {
			res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))
			if len(res) == 1 && !res[0].IsEntry {
				if err := s.procedureRenameRefused(res[0].URI, res[0].ProcName, params.NewName); err != nil {
					return nil, err
				}
				// A class's method is no dispatch target: its rename
				// starts at its header (D8).
				if s.isClassFile(res[0].URI) {
					return nil, nil
				}
				if changes, left := s.crossFileRename(res[0].URI, res[0].ProcName, params.NewName); changes != nil {
					s.tellCallsLeft(context, res[0].URI, res[0].ProcName, params.NewName, left)
					return s.outputPositions().workspaceEdit(changes), nil
				}
				// Say why, as the header does, when the target script has
				// the name already.
				if text, procs, vars, ok := s.definitionFileSymbols(res[0].URI); ok {
					if l, c := procedureNamePosition(text, procs, res[0].ProcName); l > 0 && providers.RenameConflicts(text, l, c, params.NewName, procs, vars) {
						return nil, fmt.Errorf("cannot rename: '%s' is already used where this symbol is", params.NewName)
					}
				}
			}
			// Say why, as the header path does for the calls it leaves:
			// a null answer looks like a rename that did nothing.
			if len(dt.Parts) >= 3 && len(res) > 0 && s.inNamedCategory(strings.Join(dt.Parts[:len(dt.Parts)-1], "."), res) == nil {
				// Found by the script's name alone, in another category.
				res = nil
			}
			switch {
			case len(res) == 1 && res[0].IsEntry:
				return nil, fmt.Errorf("cannot rename: '%s' names a script, not a procedure; a script is renamed with its file", dt.Raw)
			case len(res) == 0:
				return nil, fmt.Errorf("cannot rename: no procedure in the workspace is '%s'", dt.Raw)
			case len(res) > 1:
				return nil, fmt.Errorf("cannot rename: '%s' may be any of %s in the workspace; rename the one you mean from its :PROCEDURE line", dt.Raw, countTargets(res))
			}
			return nil, nil
		}
	}
	// Subject: a procedure defined in this file — unless a local or
	// parameter shadows the name at the cursor (F3), which keeps the
	// scope-aware single-file path. Without a workspace index only a
	// class file goes this way, for its own `Me:` calls.
	if word := lexer.GetWordAtPosition(content, line, column); word != "" && (s.workspaceIndex != nil || providers.IsClassFile(cache.Tokens)) {
		if procName, ok := procedureSubjectAt(cache, content, word, line, column); ok {
			if err := s.procedureRenameRefused(uri, procName, params.NewName); err != nil {
				return nil, err
			}
			if changes, left := s.crossFileRename(uri, procName, params.NewName); changes != nil {
				s.tellCallsLeft(context, uri, procName, params.NewName, left)
				return s.outputPositions().workspaceEdit(changes), nil
			}
		}
	}

	result := providers.Rename(
		content,
		line,
		column,
		params.NewName,
		uri,
		cache.Procedures,
		cache.Variables,
	)

	if result == nil {
		// Say why: an editor shows the message, where a null answer looks
		// like a rename that did nothing. A name taken was said above.
		if why := providers.RenameSplitsABinding(content, line, column, cache.Procedures, cache.Variables); why != "" {
			return nil, fmt.Errorf("cannot rename: %s", why)
		}
		return nil, nil
	}

	return s.outputPositions().workspaceEdit(result.Changes), nil
}

// handleInlayHint handles textDocument/inlayHint requests.
func (s *SSLServer) handleInlayHint(context *glsp.Context, params *InlayHintParams) ([]InlayHint, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	// SQL-mode data sources hold SQL below their SSL header: emit SSL parameter
	// hints for :PARAMETERS default expressions in the header only, never inside
	// SQL bodies or `--` comments (matching feature.signature_help A16).
	version := s.documentVersion[uri]
	var tokens []lexer.Token
	var procedures []parser.ProcedureInfo
	if isDataSourceURI(uri) && providers.IsSQLModeDataSource(content) {
		header, _ := providers.SplitDataSourceHeader(content)
		if strings.TrimSpace(header) == "" {
			return nil, nil
		}
		tokens = lexer.NewLexer(header).Tokenize()
	} else {
		cache := s.documents.ParseDocument(uri, version)
		tokens, procedures = cache.Tokens, cache.Procedures
	}

	// Convert 0-based LSP range to 1-based internal range
	startLine := int(params.Range.Start.Line) + 1
	endLine := int(params.Range.End.Line) + 1

	// Get inlay hints from provider
	hints := providers.GetInlayHints(
		tokens,
		providers.HintTargets{Procedures: procedures, Elsewhere: s.hintTarget(uri)},
		startLine,
		endLine,
		s.settingsFor(uri).InlayHints,
	)

	if len(hints) == 0 {
		return nil, nil
	}

	// Convert to protocol format: 0-based, the rune column as UTF-16.
	m := s.mapperFor(uri, content)
	result := make([]InlayHint, 0, len(hints))
	kind := InlayHintKindParameter
	for _, h := range hints {
		result = append(result, InlayHint{
			Position: InlayHintPosition{
				Line:      uint32(h.Line - 1),
				Character: uint32(m.character(h.Line-1, h.Character-1)),
			},
			Label:        h.Label + ":",
			Kind:         &kind,
			PaddingRight: true,
		})
	}

	return result, nil
}

// dispatchStringPrefix returns the string content typed before the cursor
// inside a dispatch-target string literal — the segment prefix that decides
// the completion level ("" | "Cat." | "Cat.Script.").
func dispatchStringPrefix(tokens []lexer.Token, line, column int) string {
	idx := tokenContainingPosition(tokens, line, column)
	if idx < 0 || tokens[idx].Type != lexer.TokenString {
		return ""
	}
	tok := tokens[idx]
	// Content starts after the opening quote; the cursor column is 1-based.
	start := tok.Column + 1
	if column <= start {
		return ""
	}
	// The column counts runes, so the content is cut by runes: a byte
	// index stopped short after a non-ASCII character, or split one
	// (issue #379).
	end := column - start
	content := []rune(tok.Text)[1:] // strip opening quote
	if end > len(content) {
		end = len(content)
	}
	return string(content[:end])
}
