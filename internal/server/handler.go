package server

import (
	"fmt"
	"strings"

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
	version := s.documentVersion[uri]

	cache := s.documents.ParseDocument(uri, version)

	// Check if we're inside a string or comment - if so, return no completions
	// (with one exception below).
	// LSP positions are 0-based UTF-16; our functions expect 1-based
	// line and rune column.
	line, column := s.position(uri, params.Position)
	if lexer.IsInsideStringOrComment(cache.Tokens, line, column) {
		// Exception: inside a DoProc("…") / ExecFunction("…") string argument,
		// offer dispatch-target completions (vs-code-ssl-formatter#74; the
		// segment-aware cross-file levels are feature.completion A7-A10):
		// level 0 = same-file procedures + categories, "Cat." = its
		// scripts, "Cat.Script."/"Script." = that script's procedures.
		if isDoProcStringContext(cache.Tokens, line, column) {
			prefix := dispatchStringPrefix(cache.Tokens, line, column)
			ctx := (liveResolver{s}).dispatchCompletionContext(prefix, cache.Procedures)
			return toProtocolCompletionItems(providers.GetDispatchTargetSegmentCompletions(ctx)), nil
		}
		return []protocol.CompletionItem{}, nil
	}

	// Computed ahead of the context-aware shortcuts: the endpoint gate
	// controls the ambient Request:/Response: member surface (issue #123).
	endpointFile := false
	if content, ok := s.documents.GetDocument(uri); ok {
		endpointFile = isEndpointFile(uri, content, s.settings.EndpointPatterns)
	}

	// Context-aware shortcuts: if the cursor is right after `<ClassName>{`
	// or after a member-access `:`, return the focused completion list
	// instead of the full inventory. This produces better suggestions in
	// editors that display unfiltered LSP results.
	if focused := s.contextAwareCompletions(uri, cache, line, column, endpointFile); focused != nil {
		return toProtocolCompletionItems(focused), nil
	}

	// A member name typed after a receiver nothing is known of: the
	// answer is the one the colon itself gets there, no list. The general
	// list is names that stand on their own, and its `Me:Method()` items
	// accepted here wrote `Me:Me:Method()` (feature.completion A21).
	if typingMemberName(cache.Tokens, line, column) {
		return []protocol.CompletionItem{}, nil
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
			return []protocol.CompletionItem{}, nil
		}
		if !colonStartsToken(content, params.Position) {
			return []protocol.CompletionItem{}, nil
		}
		return keywordCompletionsForColonTrigger(params.Position), nil
	}

	classMethodContext := isClassMethodContext(cache.Tokens, cache.Procedures, line)
	dsFile := isDataSourceURI(uri)
	visibleVars := providers.VisibleVariables(cache.Procedures, cache.Variables, line)
	completions := providers.GetAllCompletions(cache.Procedures, visibleVars, classMethodContext, dsFile, endpointFile)
	snippets := providers.GetSnippetCompletions(dsFile)

	items := make([]protocol.CompletionItem, 0, len(completions)+len(snippets))
	items = append(items, toProtocolCompletionItems(completions)...)
	items = append(items, toProtocolCompletionItems(snippets)...)

	return items, nil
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
		// Constructor context: previous non-trivial token must be a built-in class name.
		if prior := indexOfPriorSignificantToken(cache.Tokens, idx); prior >= 0 {
			tok := cache.Tokens[prior]
			if tok.Type == lexer.TokenIdentifier && constants.IsSSLClass(tok.Text) {
				return providers.GetClassConstructorCompletions(tok.Text)
			}
		}
	case ":":
		// Member-access context.
		if prior := indexOfPriorSignificantToken(cache.Tokens, idx); prior >= 0 {
			tok := cache.Tokens[prior]
			if tok.Type != lexer.TokenIdentifier {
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
				// Endpoint ambients complete from their backing returns
				// object (issue #123 D1).
				if typeName := providers.AmbientReceiverType(tok.Text, endpointFile); typeName != "" {
					return providers.GetReturnsMemberCompletions(typeName)
				}
				// Typed receivers — class instances and returns objects
				// tracked through producer chains (issue #123 D2); checked
				// before UDObject shapes, with any ad-hoc shape-augmented
				// properties of the same variable merged in.
				receivers := providers.InferReceivers(cache.Tokens, cache.Procedures, cache.Variables, endpointFile)
				shape, shaped := receivers.ShapeAt(tok.Text, tok.Line)
				if typeName := receivers.TypeAt(tok.Text, tok.Line); typeName != "" {
					if items := providers.GetTypedMemberCompletions(typeName); items != nil {
						return append(items, mergeShapeCompletions(items, shape)...)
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
// identifier with a colon directly before it and a receiver before that.
// Otherwise -1.
//
// The receiver is found as it is for the colon itself, across spaces and
// a line break (`oMail` / `:Su` on a continuation line), unless attached
// is set: then it has to stand directly against the colon. That is the
// test for a colon that cannot be the start of a keyword, which a colon
// after a space or at the start of a line can be (`:RETU`).
func memberNameColon(tokens []lexer.Token, idx, line, column int, attached bool) int {
	if idx < 2 {
		return -1
	}
	name, colon := tokens[idx], tokens[idx-1]
	if name.Type != lexer.TokenIdentifier || name.Line != line || name.Column+name.RuneLen() != column {
		return -1
	}
	if colon.Type != lexer.TokenPunctuation || colon.Text != ":" {
		return -1
	}
	at := idx - 2
	if !attached {
		at = indexOfPriorSignificantToken(tokens, idx-1)
	}
	if at < 0 {
		return -1
	}
	switch receiver := tokens[at]; receiver.Type {
	case lexer.TokenIdentifier, lexer.TokenString:
		return idx - 1
	case lexer.TokenPunctuation:
		if receiver.Text == ")" || receiver.Text == "]" || receiver.Text == "}" {
			return idx - 1
		}
	}
	return -1
}

// typingMemberName reports whether the cursor is at the end of a member
// name being typed directly after a receiver and its colon.
func typingMemberName(tokens []lexer.Token, line, column int) bool {
	idx := indexOfTokenBefore(tokens, line, column)
	if idx < 1 {
		return false
	}
	// Directly after a string or a `}` the lexer reads the colon and the
	// name as one token, shaped like a keyword (`"abc":Su`, `Email{}:Su`).
	if name, receiver := tokens[idx], tokens[idx-1]; name.Type == lexer.TokenKeyword &&
		name.Line == line && name.Column+name.RuneLen() == column {
		return receiver.Type == lexer.TokenString ||
			(receiver.Type == lexer.TokenPunctuation && receiver.Text == "}")
	}
	return memberNameColon(tokens, idx, line, column, true) >= 0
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
	stringIdx := tokenContainingPosition(tokens, line, column)
	if stringIdx < 0 || tokens[stringIdx].Type != lexer.TokenString {
		return false
	}

	parenIdx := indexOfPriorSignificantToken(tokens, stringIdx)
	if parenIdx < 0 || tokens[parenIdx].Text != "(" {
		return false
	}

	nameIdx := indexOfPriorSignificantToken(tokens, parenIdx)
	if nameIdx < 0 || tokens[nameIdx].Type != lexer.TokenIdentifier {
		return false
	}
	name := strings.ToLower(tokens[nameIdx].Text)
	return name == "doproc" || name == "execfunction"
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
// top level, or "" when the file is not a class. SSL allows only one class
// per file, so we just walk forward until we find `:CLASS <name>`.
func enclosingClassName(tokens []lexer.Token) string {
	for i, tok := range tokens {
		if tok.Type == lexer.TokenKeyword && strings.EqualFold(tok.Text, ":CLASS") {
			if next := indexOfNextSignificantToken(tokens, i); next >= 0 {
				if tokens[next].Type == lexer.TokenIdentifier {
					return tokens[next].Text
				}
			}
			return ""
		}
	}
	return ""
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
	if !isClassFileFromTokens(tokens) {
		return false
	}

	for _, proc := range procedures {
		if line >= proc.StartLine && line <= proc.EndLine {
			return true
		}
	}

	return false
}

// handleHover handles hover requests.
func (s *SSLServer) handleHover(context *glsp.Context, params *protocol.HoverParams) (*protocol.Hover, error) {
	uri := canonicalURI(params.TextDocument.URI)
	version := s.documentVersion[uri]

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	cache := s.documents.ParseDocument(uri, version)

	// LSP positions are 0-based UTF-16; our functions expect 1-based
	// line and rune column.
	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	content, cache, _ = s.symbolView(uri, version, content)

	// The lexer keeps a code block as one token. Inside one, its content
	// answers as any other code does.
	tokens, procedures, variables := cache.Tokens, cache.Procedures, cache.Variables
	block := providers.CodeBlockAt(tokens, line, column)
	if block != nil {
		tokens = block.Tokens
		procedures, variables = block.Symbols(line, column, procedures, variables)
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
				} else {
					md = providers.ProcedureHoverMarkdown(dt.Raw, cache.Procedures)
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

	endpointFile := isEndpointFile(uri, content, s.settings.EndpointPatterns)

	// Member hover for typed receivers and shape-inferred UDObject
	// receivers (feature.hover A15-A16, issue #123): a known receiver's
	// known member shows its detail; its unknown member is null, never an
	// unrelated symbol. Typed receivers (ambient Request/Response, class
	// instances, returns objects from producer chains) are checked before
	// UDObject shapes.
	if recv, member, ok := providers.MemberAccessAt(tokens, line, column); ok && !block.HasParameter(recv) {
		typeName := providers.AmbientReceiverType(recv, endpointFile)
		receivers := providers.InferReceivers(cache.Tokens, cache.Procedures, cache.Variables, endpointFile)
		if typeName == "" {
			typeName = receivers.TypeAt(recv, line)
		}
		shape, shaped := receivers.ShapeAt(recv, line)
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

	var hover *providers.Hover
	if endpointFile {
		if word := lexer.GetWordAtPosition(content, line, column); word != "" {
			hover = providers.GetEndpointAmbientHover(word)
		}
	}
	if hover == nil {
		hover = providers.GetHover(
			content,
			line,
			column,
			procedures,
			variables,
		)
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

	cache := s.documents.ParseDocument(uri, version)
	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	content, cache, _ = s.symbolView(uri, version, content)

	s.syncLiveProcedures()
	locations := providers.FindDefinitionCrossFile(
		content,
		cache.Tokens,
		line,
		column,
		uri,
		cache.Procedures,
		cache.Variables,
		liveResolver{s},
	)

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
	cache := s.documents.ParseDocument(uri, version)
	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	content, cache, _ = s.symbolView(uri, version, content)
	s.syncLiveProcedures()

	// Cursor on a dotted dispatch string: the subject is the resolved
	// procedure, wherever it lives — same-file word matches would name an
	// unrelated local symbol. Entry-point subjects (2-part Cat.Script) and
	// unresolvable targets keep today's behavior (D5 deferred).
	if s.workspaceIndex != nil {
		if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil && len(dt.Parts) >= 2 {
			res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))
			if len(res) > 0 && !res[0].IsEntry {
				return s.outputPositions().locations(s.crossFileProcedureReferences(
					res[0].URI, res[0].ProcName, params.Context.IncludeDeclaration)), nil
			}
		}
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

	// Cursor on a procedure defined in this file: extend with dispatch
	// sites across the workspace (plus dotted self-sites the same-file
	// whole-content match cannot see). A local/parameter that shadows the
	// procedure's name keeps the scope-aware single-file result (F3).
	if s.workspaceIndex != nil {
		if word := lexer.GetWordAtPosition(content, line, column); word != "" {
			if procName, ok := procedureSubjectAt(cache, content, word, line, column); ok {
				locations = append(locations, s.dispatchSiteReferences(uri, procName, locations)...)
			}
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
		if isClassFileFromTokens(cache.Tokens) {
			kind = protocol.SymbolKindMethod
		}
		for _, proc := range cache.Procedures {
			if query != "" && !containsSubstring(proc.Name, query) {
				continue
			}
			rangeInfo := providers.Range{
				Start: providers.Position{Line: proc.StartLine - 1, Character: 0},
				End:   providers.Position{Line: proc.EndLine - 1, Character: 0},
			}
			results = append(results, protocol.SymbolInformation{
				Name:     proc.Name,
				Kind:     kind,
				Location: protocol.Location{URI: uri, Range: out.rng(uri, rangeInfo)},
			})
		}
	}

	// Phase 2: Results from workspace index (excludes open documents)
	if s.workspaceIndex != nil {
		for _, sym := range s.workspaceIndex.SearchSymbols(query, openURIs) {
			rangeInfo := providers.Range{
				Start: providers.Position{Line: sym.StartLine - 1, Character: 0},
				End:   providers.Position{Line: sym.EndLine - 1, Character: 0},
			}
			results = append(results, protocol.SymbolInformation{
				Name:     sym.Name,
				Kind:     protocol.SymbolKind(sym.Kind),
				Location: protocol.Location{URI: sym.URI, Range: out.rng(sym.URI, rangeInfo)},
			})
		}
	}

	// Cap results
	if len(results) > maxSymbolResults {
		results = results[:maxSymbolResults]
	}

	if len(results) == 0 {
		return nil, nil
	}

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

	// Get formatting edits
	edits := providers.FormatDocument(content, s.settings.Formatting)

	return s.mapperFor(uri, content).textEdits(edits), nil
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

	// Get formatting edits for the specified range. The provider widens
	// the range to whole lines and ignores both characters, so they need
	// no conversion from UTF-16.
	// The white space the server holds for a byte-order mark is no part
	// of the first line: with it there, the line's own indentation would
	// not be read as the selection's. The lines are formatted without it,
	// and what comes back for the first line is one place further right.
	text := content
	marked := s.documents.HasMark(uri)
	if marked {
		text = content[len(markPlace):]
	}
	edits := providers.FormatDocumentRange(
		text,
		int(params.Range.Start.Line),
		int(params.Range.Start.Character),
		lastSelectedLine(params.Range),
		int(params.Range.End.Character),
		s.settings.Formatting,
	)
	if marked {
		for i := range edits {
			r := &edits[i].Range
			if r.Start.Line == 0 {
				r.Start.Character++
			}
			if r.End.Line == 0 {
				r.End.Character++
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

// handlePrepareRename handles prepare rename requests.
func (s *SSLServer) handlePrepareRename(context *glsp.Context, params *protocol.PrepareRenameParams) (any, error) {
	uri := canonicalURI(params.TextDocument.URI)

	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return nil, nil
	}

	version := s.documentVersion[uri]
	cache := s.documents.ParseDocument(uri, version)

	line, column := s.positionIn(uri, content, params.Position)
	// A SQL data source is read as its header and its placeholders.
	stored := content
	content, cache, _ = s.symbolView(uri, version, content)
	result := providers.PrepareRename(
		content,
		line,
		column,
		uri,
		cache.Procedures,
		cache.Variables,
	)

	if result == nil {
		return nil, nil
	}

	return protocol.RangeWithPlaceholder{
		Range:       s.mapperFor(uri, stored).rng(result.Range),
		Placeholder: result.Placeholder,
	}, nil
}

// handleRename handles rename requests.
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
	content, cache, dataSource := s.symbolView(uri, version, content)
	if dataSource {
		// A parameter renamed to another parameter's name, or to an
		// `@name` the SQL already has, would become one with it.
		word := lexer.GetWordAtPosition(content, line, column)
		if word != "" && !strings.EqualFold(word, params.NewName) && providers.DataSourceNameTaken(stored, params.NewName) &&
			providers.PrepareRename(content, line, column, uri, cache.Procedures, cache.Variables) != nil {
			return nil, fmt.Errorf("cannot rename: '%s' is already used where this symbol is", params.NewName)
		}
	}
	s.syncLiveProcedures()

	if s.workspaceIndex != nil {
		// Subject: dotted dispatch string under the cursor. Conservative
		// end to end — the subject itself must resolve unambiguously to a
		// procedure (D1); entry points are out of scope (D4/D5).
		if dt := providers.DispatchTargetAt(cache.Tokens, line, column); dt != nil && len(dt.Parts) >= 2 {
			res := (liveResolver{s}).overlayResolutions(s.workspaceIndex.ResolveDispatchTarget(dt.Raw))
			if len(res) == 1 && !res[0].IsEntry {
				if changes := s.crossFileRename(res[0].URI, res[0].ProcName, params.NewName); changes != nil {
					return s.outputPositions().workspaceEdit(changes), nil
				}
			}
			return nil, nil
		}
		// Subject: a procedure defined in this file — unless a local or
		// parameter shadows the name at the cursor (F3), which keeps the
		// scope-aware single-file path. A refusal (class file, D8) falls
		// back to the same-file path below.
		if word := lexer.GetWordAtPosition(content, line, column); word != "" {
			if procName, ok := procedureSubjectAt(cache, content, word, line, column); ok {
				if changes := s.crossFileRename(uri, procName, params.NewName); changes != nil {
					return s.outputPositions().workspaceEdit(changes), nil
				}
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
		// Say why when the name is taken: an editor shows the message,
		// where a null answer looks like a rename that did nothing.
		if providers.RenameConflicts(content, line, column, params.NewName, cache.Procedures, cache.Variables) {
			return nil, fmt.Errorf("cannot rename: '%s' is already used where this symbol is", params.NewName)
		}
		if providers.RenamesClassField(content, line, column, cache.Procedures, cache.Variables) {
			field := lexer.GetWordAtPosition(content, line, column)
			return nil, fmt.Errorf("cannot rename: '%s' is a field of this class, used as Me:%s and through its objects, here and in other files; rename does not edit member names", field, field)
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

	version := s.documentVersion[uri]
	cache := s.documents.ParseDocument(uri, version)

	// Convert 0-based LSP range to 1-based internal range
	startLine := int(params.Range.Start.Line) + 1
	endLine := int(params.Range.End.Line) + 1

	// Get inlay hints from provider
	hints := providers.GetInlayHints(
		cache.Tokens,
		cache.Procedures,
		startLine,
		endLine,
		s.settings.InlayHints,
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
