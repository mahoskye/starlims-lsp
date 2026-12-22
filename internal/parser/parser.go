// Package parser provides AST parsing for STARLIMS Scripting Language (SSL).
package parser

import (
	"regexp"
	"strings"
	"unicode"

	"starlims-lsp/internal/constants"
	"starlims-lsp/internal/lexer"
)

// NodeType represents the type of an AST node.
type NodeType int

const (
	NodeProgram NodeType = iota
	NodeBlock
	NodeStatement
	NodeComment
	NodeRegionStart
	NodeRegionEnd
	NodeProcedure
	NodeClass
	NodeUnknown
)

// String returns the string representation of a NodeType.
func (n NodeType) String() string {
	switch n {
	case NodeProgram:
		return "Program"
	case NodeBlock:
		return "Block"
	case NodeStatement:
		return "Statement"
	case NodeComment:
		return "Comment"
	case NodeRegionStart:
		return "RegionStart"
	case NodeRegionEnd:
		return "RegionEnd"
	case NodeProcedure:
		return "Procedure"
	case NodeClass:
		return "Class"
	default:
		return "Unknown"
	}
}

// Node represents an AST node.
type Node struct {
	Type      NodeType
	Tokens    []lexer.Token
	Children  []*Node
	Parent    *Node
	StartLine int
	EndLine   int
	Name      string
}

// ProcedureInfo contains information about a procedure.
type ProcedureInfo struct {
	Name       string
	Parameters []string
	StartLine  int
	EndLine    int
	Node       *Node
	// Doc is the parsed leading docblock immediately preceding the
	// :PROCEDURE declaration (if any). Zero value means no docblock.
	Doc ProcedureDoc
	// IsPrivate is true when a /*@private; or /*@protected; visibility
	// annotation immediately precedes the :PROCEDURE declaration. Both
	// annotations make the procedure unreachable via DoProc/ExecFunction
	// dispatch, so cross-file surfaces treat them alike.
	IsPrivate bool
}

// ProcedureDoc holds the structured pieces of a procedure's leading docblock,
// parsed from the SSL convention documented in the SSL style guide:
//
//	/*
//	 * Procedure: ProcedureName
//	 * Description: Brief description
//	 * Parameters:
//	 *   sParam1 - Description
//	 * Returns: sResult - Description
//	;
//
// Empty fields mean the docblock either didn't include them or wasn't present
// at all. Raw is the original comment text (without `/*` / `;` framing) so
// callers can fall back to the raw form.
type ProcedureDoc struct {
	Description string
	// ParameterDocs is keyed by parameter name (preserves doc-block casing).
	ParameterDocs map[string]string
	Returns       string
	Raw           string
}

// VariableScope represents the scope of a variable.
type VariableScope string

const (
	ScopeLocal     VariableScope = "local"
	ScopePublic    VariableScope = "public"
	ScopeParameter VariableScope = "parameter"
)

// VariableInfo contains information about a variable.
type VariableInfo struct {
	Name   string
	Line   int
	Column int
	Scope  VariableScope
}

var (
	regionStartPattern = regexp.MustCompile(`(?i)^/\*\s*region`)
	regionEndPattern   = regexp.MustCompile(`(?i)^/\*\s*endregion`)
)

// Parser parses SSL tokens into an AST.
type Parser struct {
	tokens []lexer.Token
	// tokenIndex maps a token's Offset to its index in tokens. Nodes hold
	// copies of tokens, so this is how a node's token is located in the
	// stream without a linear scan per lookup (built on first use).
	tokenIndex map[int]int
	// paramDecls maps the token index of each :PARAMETERS keyword to its
	// declaration statement (built on first use).
	paramDecls map[int]DeclarationStatement
}

// NewParser creates a new Parser.
func NewParser(tokens []lexer.Token) *Parser {
	return &Parser{tokens: tokens}
}

// Parse parses tokens into an AST.
func (p *Parser) Parse() *Node {
	root := &Node{
		Type:      NodeProgram,
		Tokens:    nil,
		Children:  nil,
		StartLine: 0,
		EndLine:   0,
	}

	statements := p.groupStatements(p.tokens)
	currentNode := root
	stack := []*Node{root}

	for _, stmt := range statements {
		blockStart := p.isBlockStart(stmt)
		blockEnd := p.isBlockEnd(stmt)
		blockMiddle := p.isBlockMiddle(stmt)

		if blockMiddle {
			currentNode = p.handleBlockMiddle(stmt, currentNode, &stack)
			continue
		}

		if blockEnd {
			currentNode = p.handleBlockEnd(stmt, currentNode, &stack)
		}

		currentNode.Children = append(currentNode.Children, stmt)

		if blockStart {
			currentNode = p.handleBlockStart(stmt, currentNode, &stack)
		}
	}

	if len(p.tokens) > 0 {
		lastLine := p.tokens[len(p.tokens)-1].Line
		for len(stack) > 0 {
			node := stack[len(stack)-1]
			stack = stack[:len(stack)-1]
			if node.EndLine == 0 || node.EndLine <= node.StartLine {
				node.EndLine = lastLine
			}
		}
	}

	return root
}

// ExtractProcedures extracts all procedures from the AST.
func (p *Parser) ExtractProcedures(root *Node) []ProcedureInfo {
	var procedures []ProcedureInfo
	p.findProcedures(root, &procedures)
	return procedures
}

func (p *Parser) findProcedures(node *Node, procedures *[]ProcedureInfo) {
	for i, child := range node.Children {
		firstToken := p.getFirstSignificantToken(child)
		if firstToken != nil && p.getNormalizedText(firstToken) == "PROCEDURE" {
			name := p.extractProcedureName(child)
			if name != "" {
				idx := p.indexOf(firstToken)
				*procedures = append(*procedures, ProcedureInfo{
					Name:       name,
					Parameters: p.procedureParameters(idx),
					StartLine:  child.StartLine,
					EndLine:    p.findProcedureEndLine(node, i),
					Node:       child,
					Doc:        p.extractProcedureDoc(idx),
					IsPrivate:  p.isPrivateProcedure(idx),
				})
			}
		}
		p.findProcedures(child, procedures)
	}
}

// indexOf returns the index in the token stream of a token copied out of
// it, or -1. The Offset index is built once per parser, so per-procedure
// lookups stay O(1) and ExtractProcedures stays linear in the document
// (issue #258).
func (p *Parser) indexOf(token *lexer.Token) int {
	if p.tokenIndex == nil {
		p.tokenIndex = make(map[int]int, len(p.tokens))
		for i := range p.tokens {
			p.tokenIndex[p.tokens[i].Offset] = i
		}
	}
	if i, ok := p.tokenIndex[token.Offset]; ok && p.tokens[i].Line == token.Line {
		return i
	}
	return -1
}

// procedureParameters returns the names declared by the :PARAMETERS
// statement of the procedure whose :PROCEDURE keyword is at token index
// procIdx, or nil when it has none. Names come from the declaration
// statement (CollectDeclarations), so layout cannot hide one: an inline
// comment in the list, a bare `:PARAMETERS` with its names on later
// lines, and any number of comments between :PROCEDURE and :PARAMETERS
// all keep every name (issue #258). The search covers the procedure's
// leading statements and stops at a nested block, the procedure's end,
// or the next procedure — a later :PARAMETERS is never borrowed from
// outside the procedure.
func (p *Parser) procedureParameters(procIdx int) []string {
	if procIdx < 0 {
		return nil
	}
	if p.paramDecls == nil {
		p.paramDecls = map[int]DeclarationStatement{}
		for _, decl := range CollectDeclarations(p.tokens) {
			if decl.Scope == ScopeParameter {
				p.paramDecls[decl.Start] = decl
			}
		}
	}

	// The header runs to its `;` — or, when that is missing, up to the
	// next keyword, so an unterminated header cannot swallow the
	// :PARAMETERS statement on the following line.
	i := procIdx + 1
	for ; i < len(p.tokens); i++ {
		t := &p.tokens[i]
		if t.Type == lexer.TokenPunctuation && t.Text == ";" {
			i++
			break
		}
		if t.Type == lexer.TokenKeyword {
			break
		}
	}

	for i < len(p.tokens) {
		t := &p.tokens[i]
		if t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment {
			i++
			continue
		}
		if t.Type == lexer.TokenKeyword {
			kw := p.getNormalizedText(t)
			if kw == "PARAMETERS" {
				decl, ok := p.paramDecls[i]
				if !ok {
					return nil
				}
				var names []string
				for _, v := range decl.Names {
					names = append(names, v.Name)
				}
				return names
			}
			if kw == "ENDPROC" || constants.IsBlockStartKeyword(kw) {
				return nil
			}
		}
		i = statementEnd(p.tokens, i) + 1
	}
	return nil
}

// extractProcedureDoc walks backward from the :PROCEDURE token (at token
// index idx) in the global token stream to find the immediately preceding /* ... ; comment block. The
// search skips whitespace tokens; any non-whitespace, non-comment token aborts
// (the comment isn't "attached" to this procedure). Multiple adjacent comment
// blocks are concatenated, with the closest one to the procedure taking
// precedence for parsed fields.
func (p *Parser) extractProcedureDoc(idx int) ProcedureDoc {
	if idx <= 0 {
		return ProcedureDoc{}
	}

	var commentText string
	for j := idx - 1; j >= 0; j-- {
		t := p.tokens[j]
		if t.Type == lexer.TokenWhitespace {
			continue
		}
		if t.Type == lexer.TokenComment {
			// A visibility annotation sits between the docblock and the
			// :PROCEDURE line — skip it and keep walking to the docblock.
			if _, ok := ParseVisibilityAnnotation(t.Text); ok {
				continue
			}
			if _, ok := ParseNearMissVisibilityAnnotation(t.Text); ok {
				continue
			}
			commentText = t.Text
		}
		break
	}
	if commentText == "" {
		return ProcedureDoc{}
	}
	return parseProcedureDoc(commentText)
}

// isPrivateProcedure reports whether an effective visibility annotation
// precedes the :PROCEDURE token at index idx: the nearest comment is the
// exact form (`/*@private;` / `/*@protected;`) on the line immediately
// before. A blank line, an intervening comment, or a near-miss spelling
// leaves the procedure public — the same verdict the visibility_annotation
// diagnostic reports (issue #255).
func (p *Parser) isPrivateProcedure(idx int) bool {
	if idx <= 0 {
		return false
	}

	for j := idx - 1; j >= 0; j-- {
		t := p.tokens[j]
		if t.Type == lexer.TokenWhitespace {
			continue
		}
		if t.Type == lexer.TokenComment {
			if _, ok := ParseVisibilityAnnotation(t.Text); !ok {
				return false
			}
			attach, _ := VisibilityAnnotationAttachment(p.tokens, j)
			return attach == AnnotationAttached
		}
		break
	}
	return false
}

// ExtractTopLevelParameters returns the names and 1-based line of the
// script's entry-point :PARAMETERS statement. Cross-script 2-part
// ExecFunction("Category.Script") calls bind their arguments to this list.
// Returns (nil, -1) when the script has none.
//
// The placement rule is diag.parameters_first's script level: the
// statement must come before any top-level executable statement, and
// leading :PROCEDURE ... :ENDPROC blocks are allowed before it (issue
// #258: the walk used to give up at the first :PROCEDURE). Comments,
// :INCLUDE directives, and :BEGININLINECODE blocks are transparent, as
// they are to that rule. The walk reads the token stream.
func (p *Parser) ExtractTopLevelParameters() ([]string, int) {
	depth := 0 // nesting inside :PROCEDURE / :BEGININLINECODE scopes
	for i := 0; i < len(p.tokens); {
		t := &p.tokens[i]
		switch t.Type {
		case lexer.TokenWhitespace, lexer.TokenComment, lexer.TokenEOF:
			i++
			continue
		}
		end := statementEnd(p.tokens, i)
		if t.Type != lexer.TokenKeyword {
			if depth == 0 {
				return nil, -1
			}
			i = end + 1
			continue
		}
		switch p.getNormalizedText(t) {
		case "PROCEDURE", "BEGININLINECODE":
			depth++
		case "ENDPROC", "ENDINLINECODE":
			if depth > 0 {
				depth--
			}
		case "INCLUDE":
		case "PARAMETERS":
			if depth == 0 {
				var params []string
				for _, v := range CollectDeclarations(p.tokens[i : end+1])[0].Names {
					params = append(params, v.Name)
				}
				return params, t.Line
			}
		default:
			if depth == 0 {
				return nil, -1
			}
		}
		i = end + 1
	}
	return nil, -1
}

// parseProcedureDoc reads the SSL convention docblock format. It is tolerant
// of variations: lines may or may not start with `*`, fields may be missing,
// and the Parameters section may be absent.
func parseProcedureDoc(raw string) ProcedureDoc {
	body := raw
	body = strings.TrimPrefix(body, "/*")
	body = strings.TrimSuffix(body, ";")

	doc := ProcedureDoc{Raw: strings.TrimSpace(body)}

	type section int
	const (
		sectionNone section = iota
		sectionParams
	)

	current := sectionNone
	descParts := []string{}
	for _, line := range strings.Split(body, "\n") {
		stripped := strings.TrimSpace(line)
		stripped = strings.TrimPrefix(stripped, "*")
		stripped = strings.TrimSpace(stripped)
		if stripped == "" {
			continue
		}

		lower := strings.ToLower(stripped)
		switch {
		case strings.HasPrefix(lower, "procedure:"):
			current = sectionNone
		case strings.HasPrefix(lower, "description:"):
			current = sectionNone
			descParts = append(descParts, strings.TrimSpace(stripped[len("description:"):]))
		case strings.HasPrefix(lower, "parameters:"):
			current = sectionParams
			rest := strings.TrimSpace(stripped[len("parameters:"):])
			if rest != "" {
				addParamDoc(&doc, rest)
			}
		case strings.HasPrefix(lower, "returns:"):
			current = sectionNone
			doc.Returns = strings.TrimSpace(stripped[len("returns:"):])
		default:
			if current == sectionParams {
				addParamDoc(&doc, stripped)
			} else if len(descParts) > 0 {
				descParts = append(descParts, stripped)
			}
		}
	}
	doc.Description = strings.TrimSpace(strings.Join(descParts, " "))
	return doc
}

// addParamDoc records a "name - description" line into the params map. Lines
// that don't match this shape are recorded under the bare name (no description).
func addParamDoc(doc *ProcedureDoc, line string) {
	if doc.ParameterDocs == nil {
		doc.ParameterDocs = map[string]string{}
	}
	dash := strings.IndexAny(line, "-:")
	if dash <= 0 {
		name := strings.Fields(line)
		if len(name) == 0 {
			return
		}
		doc.ParameterDocs[name[0]] = ""
		return
	}
	name := strings.TrimSpace(line[:dash])
	desc := strings.TrimSpace(line[dash+1:])
	if name == "" {
		return
	}
	doc.ParameterDocs[name] = desc
}

// WrittenName is the name a :PROCEDURE gives, from its first token at j:
// the compiler reads letters, digits, '_' and '.' as one name (the SSL
// runner: `:PROCEDURE A.B;` is "a.b", no clash with `A`, and a clash with
// an included `A.B`).
func WrittenName(tokens []lexer.Token, j int) string {
	var b strings.Builder
	b.WriteString(tokens[j].Text)
	end := tokens[j].Offset + tokens[j].RuneLen()
	for k := j + 1; k < len(tokens) && tokens[k].Offset == end && tokens[k].Text != "" &&
		strings.IndexFunc(tokens[k].Text, func(r rune) bool { return r != '.' && r != '_' && !unicode.IsLetter(r) && !unicode.IsDigit(r) }) < 0; k++ {
		b.WriteString(tokens[k].Text)
		end += tokens[k].RuneLen()
	}
	return b.String()
}

func (p *Parser) extractProcedureName(stmt *Node) string {
	foundProcedure := false
	for k, token := range stmt.Tokens {
		if token.Type == lexer.TokenWhitespace || token.Type == lexer.TokenComment {
			continue
		}
		if p.getNormalizedText(&token) == "PROCEDURE" {
			foundProcedure = true
			continue
		}
		if foundProcedure && token.Type == lexer.TokenIdentifier {
			return WrittenName(stmt.Tokens, k)
		}
	}
	// A statement node is one line; the name may be on the next. Only a name
	// its `;` follows counts: after a header still being typed, the next
	// line is a statement of its own.
	if first := p.getFirstSignificantToken(stmt); first != nil {
		if i := p.indexOf(first); i >= 0 {
			name := p.nextSignificant(i + 1)
			if name < len(p.tokens) && p.tokens[name].Type == lexer.TokenIdentifier {
				if end := p.nextSignificant(name + 1); end < len(p.tokens) && p.tokens[end].Text == ";" {
					return WrittenName(p.tokens, name)
				}
			}
		}
	}
	return ""
}

// nextSignificant returns the index of the first token at or after i that
// is neither whitespace nor a comment, or len(p.tokens).
func (p *Parser) nextSignificant(i int) int {
	for i < len(p.tokens) && (p.tokens[i].Type == lexer.TokenWhitespace || p.tokens[i].Type == lexer.TokenComment) {
		i++
	}
	return i
}

// findProcedureEndLine returns the line of the :ENDPROC after the
// :PROCEDURE statement parent.Children[startIdx].
func (p *Parser) findProcedureEndLine(parent *Node, startIdx int) int {
	for i := startIdx + 1; i < len(parent.Children); i++ {
		child := parent.Children[i]
		firstToken := p.getFirstSignificantToken(child)
		if firstToken != nil && p.getNormalizedText(firstToken) == "ENDPROC" {
			return child.EndLine
		}
	}

	// No :ENDPROC — the unclosed procedure extends to the end of the file,
	// like other unclosed blocks (the mistake is reported by unclosed_block).
	if len(p.tokens) > 0 {
		if lastLine := p.tokens[len(p.tokens)-1].Line; lastLine > parent.Children[startIdx].EndLine {
			return lastLine
		}
	}
	return parent.Children[startIdx].EndLine
}

// ExtractVariables extracts all declared variables. Declarations are
// resolved from the token stream statement by statement
// (CollectDeclarations, issue #184), because the AST-node walk this
// replaced grouped tokens by line and lost every name of a declaration
// written as a bare `:DECLARE` followed by its names on later lines. It
// takes no AST: the root parameter the walk needed was removed once
// nothing read it (issue #257).
func (p *Parser) ExtractVariables() []VariableInfo {
	var variables []VariableInfo
	for _, decl := range CollectDeclarations(p.tokens) {
		variables = append(variables, decl.Names...)
	}
	return variables
}

// --- Block Handlers ---

func (p *Parser) handleBlockMiddle(stmt *Node, currentNode *Node, stack *[]*Node) *Node {
	shouldPop := true
	firstToken := p.getFirstSignificantToken(stmt)
	isCase := firstToken != nil && constants.IsCaseKeyword(p.getNormalizedText(firstToken))

	if isCase && len(*stack) > 1 {
		currentBlock := (*stack)[len(*stack)-1]
		starter := p.getBlockStarter(currentBlock)
		if starter != nil {
			starterToken := p.getFirstSignificantToken(starter)
			if starterToken != nil && p.getNormalizedText(starterToken) == "BEGINCASE" {
				shouldPop = false
			}
		}
	}

	activeNode := currentNode
	if shouldPop && len(*stack) > 1 {
		popped := (*stack)[len(*stack)-1]
		*stack = (*stack)[:len(*stack)-1]
		popped.EndLine = stmt.StartLine - 1
		activeNode = (*stack)[len(*stack)-1]
	}

	activeNode.Children = append(activeNode.Children, stmt)

	newBlock := &Node{
		Type:      NodeBlock,
		Tokens:    nil,
		Children:  nil,
		Parent:    activeNode,
		StartLine: stmt.EndLine + 1,
		EndLine:   0,
	}
	activeNode.Children = append(activeNode.Children, newBlock)
	*stack = append(*stack, newBlock)

	return newBlock
}

func (p *Parser) handleBlockEnd(stmt *Node, currentNode *Node, stack *[]*Node) *Node {
	activeNode := currentNode

	first := p.getFirstSignificantToken(stmt)
	// :ENDPROC closes its procedure even when a block inside it was left
	// open: everything above the nearest PROCEDURE block is closed with
	// it, so an unclosed :IF cannot stretch the procedure — and nest every
	// later procedure inside it — to the end of the file (issue #258).
	// The unclosed inner block is reported by diag.unclosed_block.
	if first != nil && p.getNormalizedText(first) == "ENDPROC" {
		for k := len(*stack) - 1; k > 0; k-- {
			starter := p.getBlockStarter((*stack)[k])
			if starter == nil {
				continue
			}
			st := p.getFirstSignificantToken(starter)
			if st == nil {
				continue
			}
			kw := p.getNormalizedText(st)
			if kw == "BEGININLINECODE" {
				return currentNode
			}
			if kw != "PROCEDURE" {
				continue
			}
			for len(*stack) > k {
				popped := (*stack)[len(*stack)-1]
				*stack = (*stack)[:len(*stack)-1]
				popped.EndLine = stmt.EndLine
			}
			return (*stack)[len(*stack)-1]
		}
	}

	if first != nil && p.getNormalizedText(first) == "ENDINLINECODE" {
		for k := len(*stack) - 1; k > 0; k-- {
			starter := p.getBlockStarter((*stack)[k])
			if starter == nil {
				continue
			}
			if st := p.getFirstSignificantToken(starter); st != nil && p.getNormalizedText(st) == "BEGININLINECODE" {
				for len(*stack) > k {
					popped := (*stack)[len(*stack)-1]
					*stack = (*stack)[:len(*stack)-1]
					popped.EndLine = stmt.EndLine
				}
				return (*stack)[len(*stack)-1]
			}
		}
	}

	if len(*stack) > 1 {
		popped := (*stack)[len(*stack)-1]
		*stack = (*stack)[:len(*stack)-1]
		popped.EndLine = stmt.EndLine
		activeNode = (*stack)[len(*stack)-1]
	}

	if first != nil && p.getNormalizedText(first) == "ENDCASE" {
		if len(*stack) > 1 {
			currentBlock := (*stack)[len(*stack)-1]
			starter := p.getBlockStarter(currentBlock)
			if starter != nil {
				starterToken := p.getFirstSignificantToken(starter)
				if starterToken != nil && p.getNormalizedText(starterToken) == "BEGINCASE" {
					popped := (*stack)[len(*stack)-1]
					*stack = (*stack)[:len(*stack)-1]
					popped.EndLine = stmt.EndLine
					activeNode = (*stack)[len(*stack)-1]
				}
			}
		}
	}
	return activeNode
}

func (p *Parser) handleBlockStart(stmt *Node, currentNode *Node, stack *[]*Node) *Node {
	newBlock := &Node{
		Type:      NodeBlock,
		Tokens:    nil,
		Children:  nil,
		Parent:    currentNode,
		StartLine: stmt.StartLine,
		EndLine:   stmt.EndLine,
	}

	currentNode.Children = append(currentNode.Children, newBlock)
	*stack = append(*stack, newBlock)
	return newBlock
}

// --- Statement Grouping ---

func (p *Parser) groupStatements(tokens []lexer.Token) []*Node {
	var statements []*Node
	var currentTokens []lexer.Token

	for i := 0; i < len(tokens); i++ {
		token := tokens[i]

		if token.Type == lexer.TokenEOF {
			break
		}

		currentTokens = append(currentTokens, token)

		if token.Type == lexer.TokenPunctuation && token.Text == ";" {
			statements = append(statements, p.createNode(currentTokens))
			currentTokens = nil
		} else if token.Type == lexer.TokenWhitespace && strings.Contains(token.Text, "\n") {
			if p.isStatementContinuation(tokens, i, currentTokens) {
				continue
			}
			statements = append(statements, p.createNode(currentTokens))
			currentTokens = nil
		} else if token.Type == lexer.TokenComment {
			// A comment inside an unfinished statement belongs to it:
			// splitting it out used to discard the statement's earlier
			// tokens, so `:IF bA .AND. /* why;` lost its :IF from the
			// tree (issue #258). A comment with nothing significant before
			// it stands alone, as before.
			if hasSignificantToken(currentTokens[:len(currentTokens)-1]) {
				continue
			}
			statements = append(statements, p.createNode([]lexer.Token{token}))
			currentTokens = nil
		} else if token.Type == lexer.TokenRegionBody {
			// A region body is opaque payload, not part of the following
			// :ENDREGION statement — isolate it so block-end detection still
			// sees :ENDREGION as the statement's first significant token.
			statements = append(statements, p.createNode([]lexer.Token{token}))
			currentTokens = nil
		}
	}

	if len(currentTokens) > 0 {
		statements = append(statements, p.createNode(currentTokens))
	}

	return statements
}

// hasSignificantToken reports whether tokens holds anything other than
// whitespace and comments.
func hasSignificantToken(tokens []lexer.Token) bool {
	for _, t := range tokens {
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			return true
		}
	}
	return false
}

func (p *Parser) isStatementContinuation(tokens []lexer.Token, currentIndex int, currentStatementTokens []lexer.Token) bool {
	j := currentIndex + 1
	for j < len(tokens) && tokens[j].Type == lexer.TokenWhitespace {
		j++
	}

	if j >= len(tokens) {
		return false
	}

	next := tokens[j]
	// The last significant token decides: a comment trailing an operator
	// (`bA .AND. /* why;`) leaves the statement open.
	k := len(currentStatementTokens) - 2
	for k >= 0 && (currentStatementTokens[k].Type == lexer.TokenWhitespace ||
		currentStatementTokens[k].Type == lexer.TokenComment) {
		k--
	}

	if k < 0 {
		return false
	}

	last := currentStatementTokens[k]

	lastIsContinuation := last.Type == lexer.TokenOperator ||
		last.Text == "," || last.Text == "(" || last.Text == "[" || last.Text == "{"
	// A line-leading member-access `:` (punctuation, never a keyword
	// token) continues a call chain from the previous line.
	nextIsContinuation := next.Type == lexer.TokenOperator ||
		next.Text == "," || next.Text == "." || next.Text == ")" ||
		next.Text == "]" || next.Text == "}" || next.Text == ";" ||
		(next.Type == lexer.TokenPunctuation && next.Text == ":")
	isFunctionCall := next.Text == "(" &&
		(last.Type == lexer.TokenIdentifier || last.Type == lexer.TokenKeyword)
	// A keyword that takes an operand and ends its line has it on the next
	// (`:IF⏎nA > 0;`, `:RETURN⏎nA;`): the compiler reads on. One that
	// names something does when the next line starts with a bare name
	// (`:PROCEDURE⏎Total;`); above a statement (`:PROCEDURE⏎nA := 1;`) it
	// is a header still being typed. So does a :FOR header across its :TO
	// and :STEP.
	nextColonKeyword := next.Type == lexer.TokenKeyword && strings.HasPrefix(next.Text, ":")
	awaitsOperand := false
	if last.Type == lexer.TokenKeyword && !nextColonKeyword {
		switch kw := p.getNormalizedText(&last); {
		case expressionAtLineEnd[kw]:
			awaitsOperand = true
		case nameAtLineEnd[kw] && next.Type == lexer.TokenIdentifier:
			after := j + 1
			for after < len(tokens) && (tokens[after].Type == lexer.TokenWhitespace || tokens[after].Type == lexer.TokenComment) {
				after++
			}
			// A dotted path (`Lab.Base;`) lexes its `.Base` as one token.
			awaitsOperand = after < len(tokens) && (tokens[after].Text == ";" || tokens[after].Text == "," || strings.HasPrefix(tokens[after].Text, "."))
		}
	}
	forHeader := nextColonKeyword && (strings.EqualFold(next.Text, ":TO") || strings.EqualFold(next.Text, ":STEP"))

	return lastIsContinuation || nextIsContinuation || isFunctionCall || awaitsOperand || forHeader
}

// expressionAtLineEnd and nameAtLineEnd are the keywords whose operand,
// an expression or a name (list), may start on the next line.
var (
	expressionAtLineEnd = map[string]bool{
		"IF": true, "WHILE": true, "CASE": true, "FOR": true, "TO": true, "STEP": true, "RETURN": true,
	}
	nameAtLineEnd = map[string]bool{
		"PROCEDURE": true, "CLASS": true, "LABEL": true, "REGION": true, "BEGININLINECODE": true,
		"PARAMETERS": true, "DECLARE": true, "PUBLIC": true, "DEFAULT": true, "INCLUDE": true, "INHERIT": true,
	}
)

func (p *Parser) createNode(tokens []lexer.Token) *Node {
	if len(tokens) == 0 {
		return &Node{Type: NodeStatement, Tokens: nil, Children: nil, StartLine: 0, EndLine: 0}
	}

	nodeType := NodeStatement
	if len(tokens) == 1 && tokens[0].Type == lexer.TokenComment {
		text := tokens[0].Text
		if p.isRegionStartText(text) {
			nodeType = NodeRegionStart
		} else if p.isRegionEndText(text) {
			nodeType = NodeRegionEnd
		} else {
			nodeType = NodeComment
		}
	}

	return &Node{
		Type:      nodeType,
		Tokens:    tokens,
		Children:  nil,
		StartLine: tokens[0].Line,
		EndLine:   tokens[len(tokens)-1].Line,
	}
}

// --- Helpers ---

func (p *Parser) getNormalizedText(token *lexer.Token) string {
	return strings.ToUpper(strings.TrimPrefix(token.Text, ":"))
}

func (p *Parser) isRegionStartText(text string) bool {
	return regionStartPattern.MatchString(text)
}

func (p *Parser) isRegionEndText(text string) bool {
	return regionEndPattern.MatchString(text)
}

func (p *Parser) isBlockStart(node *Node) bool {
	first := p.getFirstSignificantToken(node)
	if first == nil || first.Type != lexer.TokenKeyword {
		return false
	}
	return constants.IsBlockStartKeyword(p.getNormalizedText(first))
}

func (p *Parser) isBlockEnd(node *Node) bool {
	first := p.getFirstSignificantToken(node)
	if first == nil || first.Type != lexer.TokenKeyword {
		return false
	}
	return constants.IsBlockEndKeyword(p.getNormalizedText(first))
}

func (p *Parser) isBlockMiddle(node *Node) bool {
	first := p.getFirstSignificantToken(node)
	if first == nil || first.Type != lexer.TokenKeyword {
		return false
	}
	text := p.getNormalizedText(first)
	return constants.IsBlockMiddleKeyword(text) || constants.IsCaseKeyword(text)
}

func (p *Parser) getFirstSignificantToken(node *Node) *lexer.Token {
	for i := range node.Tokens {
		t := &node.Tokens[i]
		if t.Type != lexer.TokenWhitespace && t.Type != lexer.TokenComment {
			return t
		}
	}
	return nil
}

func (p *Parser) getBlockStarter(blockNode *Node) *Node {
	if blockNode.Parent == nil {
		return nil
	}
	siblings := blockNode.Parent.Children
	for i, sibling := range siblings {
		if sibling == blockNode && i > 0 {
			return siblings[i-1]
		}
	}
	return nil
}

// FindProcedureAtLine finds the procedure containing a specific line.
func FindProcedureAtLine(procedures []ProcedureInfo, line int) *ProcedureInfo {
	for i := range procedures {
		proc := &procedures[i]
		if line >= proc.StartLine && line <= proc.EndLine {
			return proc
		}
	}
	return nil
}

// ControlFlowBlock represents a control flow block (IF, WHILE, FOR, etc.).
type ControlFlowBlock struct {
	Kind      string // "IF", "WHILE", "FOR", "BEGINCASE", "TRY", "REGION", "BEGININLINECODE"
	StartLine int
	EndLine   int
}

// controlFlowPairs maps block start keywords to their corresponding end keywords.
// :REGION and :BEGININLINECODE are named text/code blocks with multi-line
// bodies; they fold like control flow (issue #255).
var controlFlowPairs = map[string]string{
	"IF":              "ENDIF",
	"WHILE":           "ENDWHILE",
	"FOR":             "NEXT",
	"BEGINCASE":       "ENDCASE",
	"TRY":             "ENDTRY",
	"REGION":          "ENDREGION",
	"BEGININLINECODE": "ENDINLINECODE",
}

// ExtractControlFlowBlocks extracts all control flow blocks from tokens.
// Uses a stack-based approach to match start/end keyword pairs.
func ExtractControlFlowBlocks(tokens []lexer.Token) []ControlFlowBlock {
	var blocks []ControlFlowBlock

	// Stack to track open blocks: each entry is {kind, startLine}
	type stackItem struct {
		kind      string
		startLine int
	}
	var stack []stackItem

	for _, token := range tokens {
		if token.Type != lexer.TokenKeyword {
			continue
		}

		// Normalize: remove leading colon and uppercase
		normalized := strings.ToUpper(strings.TrimPrefix(token.Text, ":"))

		// Check if this is a block start keyword
		if _, isStart := controlFlowPairs[normalized]; isStart {
			stack = append(stack, stackItem{
				kind:      normalized,
				startLine: token.Line,
			})
			continue
		}

		// Check if this is a block end keyword
		for startKw, endKw := range controlFlowPairs {
			if normalized == endKw {
				// Find matching start on stack (search from top)
				for i := len(stack) - 1; i >= 0; i-- {
					if stack[i].kind == startKw {
						// Found match - create block and remove from stack
						blocks = append(blocks, ControlFlowBlock{
							Kind:      stack[i].kind,
							StartLine: stack[i].startLine,
							EndLine:   token.Line,
						})
						// Remove this item from stack
						stack = append(stack[:i], stack[i+1:]...)
						break
					}
				}
				break
			}
		}
	}

	// Any remaining items on stack are unclosed - extend to last token line
	if len(stack) > 0 && len(tokens) > 0 {
		lastLine := tokens[len(tokens)-1].Line
		for _, item := range stack {
			blocks = append(blocks, ControlFlowBlock{
				Kind:      item.kind,
				StartLine: item.startLine,
				EndLine:   lastLine,
			})
		}
	}

	return blocks
}
