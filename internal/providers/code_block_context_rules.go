package providers

import (
	"slices"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// codeBlockContextCodes are the rules that judge an expression by what is
// around it in the file: the class's fields and methods, the labels and
// declarations of the procedure, the type a variable was given. They are
// run on the bodies of code blocks by checkCodeBlockBodiesInContext.
var codeBlockContextCodes = map[string]bool{
	CodeDoProcInClass:              true,
	CodeUnqualifiedFieldAssignment: true,
	CodeUnqualifiedFieldRead:       true,
	CodeBranchTargetLabel:          true,
	CodeInvalidNativeMember:        true,
	CodeGlobalAssignment:           true,
	CodeUndeclaredVariable:         true,
	CodeUndeclaredAssignment:       true,
	CodeInvalidSqlParam:            true,
	CodeHungarianTypeMismatch:      true,
}

// liftedBody is the body of one code block where it stands in the
// document, with the parameters in force in it: its own and those of the
// blocks around it, lower-cased.
type liftedBody struct {
	start, end Position
	parameters map[string]bool
}

// holds reports whether the position is inside the body.
func (b liftedBody) holds(p Position) bool {
	if p.Line < b.start.Line || (p.Line == b.start.Line && p.Character < b.start.Character) {
		return false
	}
	return p.Line < b.end.Line || (p.Line == b.end.Line && p.Character < b.end.Character)
}

// liftCodeBlockBodies returns the document's tokens with the body of every
// code block written again as a statement of its own, directly after the
// statement the block stands in, and where each body is. A block's token
// stays where it was. A body keeps its place in the document (line,
// column and offset), so a finding on it names the text in the block.
//
// A body lifted so is read by the parser and the rules as one more
// statement of the procedure that holds the block. That is what a block is
// to the runner: it reads and writes the procedure's variables
// (`fn := {|q| n := q}; Eval(fn, 9)` leaves 9 in `n`), and inside a class
// method a bare name in it misses the field as it does in a statement.
const maxNestedCodeBlockDepth = 64

func liftCodeBlockBodies(tokens []lexer.Token) ([]lexer.Token, []liftedBody) {
	var bodies []liftedBody
	var waiting [][]lexer.Token
	var collect func(block lexer.Token, outer map[string]bool, depth int)
	collect = func(tok lexer.Token, outer map[string]bool, depth int) {
		if depth >= maxNestedCodeBlockDepth {
			return
		}
		block := readCodeBlock(tok)
		if block == nil || tok.Unterminated || !strings.HasSuffix(tok.Text, "}") {
			return
		}
		body := block.body()
		if len(body) == 0 {
			return
		}
		parameters := make(map[string]bool, len(outer)+len(block.Parameters))
		for name := range outer {
			parameters[name] = true
		}
		for _, p := range block.Parameters {
			parameters[strings.ToLower(p.Name)] = true
		}
		line, column := positionAfter(tok.Line, tok.Column, strings.TrimSuffix(tok.Text, "}"))
		last := body[len(body)-1]
		// The `;` that ends the lifted statement stands where the block's
		// `}` does.
		end := lexer.Token{Type: lexer.TokenPunctuation, Text: ";", Line: line, Column: column, Offset: last.Offset + last.RuneLen()}
		bodies = append(bodies, liftedBody{
			start:      Position{Line: body[0].Line - 1, Character: body[0].Column - 1},
			end:        Position{Line: line - 1, Character: column - 1},
			parameters: parameters,
		})
		waiting = append(waiting, append(body[:len(body):len(body)], end))
		for _, inner := range body {
			if inner.Type == lexer.TokenCodeBlock {
				collect(inner, parameters, depth+1)
			}
		}
	}

	out := make([]lexer.Token, 0, len(tokens))
	flush := func() {
		for _, body := range waiting {
			out = append(out, body...)
		}
		waiting = nil
	}
	for _, tok := range tokens {
		if tok.Type == lexer.TokenEOF {
			flush()
		}
		out = append(out, tok)
		switch {
		case tok.Type == lexer.TokenCodeBlock:
			collect(tok, nil, 0)
		case tok.Type == lexer.TokenPunctuation && tok.Text == ";":
			flush()
		}
	}
	flush()
	return out, bodies
}

// checkCodeBlockBodiesInContext runs, on the bodies of the code blocks,
// the rules that judge an expression by the file around it
// (feature.diagnostics_pipeline A41). checkCodeBlockBodies reads a body by
// itself, which is all its rules need; these read the class, the
// procedure and its declarations, so they are run once on the file with
// every body lifted out as a statement, and only what they report inside
// a body is kept.
//
// A parameter of a block is the block's own: it stands before a field, a
// global or a variable of the same name (`q := "outer"` keeps its value
// after `Eval({|q| q := 7}, 5)`). The rules know nothing of block
// parameters, so a finding on one is dropped here.
func checkCodeBlockBodiesInContext(tokens []lexer.Token, opts DiagnosticOptions) []Diagnostic {
	lifted, bodies := liftCodeBlockBodies(tokens)
	if len(bodies) == 0 {
		return nil
	}
	p := parser.NewParser(lifted)
	ast := p.Parse()
	stmts := parser.ExtractStatementExpressions(lifted)

	var found []Diagnostic
	found = append(found, checkClassContextRules(lifted, p.ExtractProcedures(ast))...)
	found = append(found, checkBranchTargetLabels(lifted)...)
	found = append(found, checkInvalidNativeMember(lifted, stmts)...)
	found = append(found, checkGlobalAssignment(lifted, p.ExtractVariables(), opts.GlobalVariables)...)
	if opts.CheckHungarianTypes {
		found = append(found, checkHungarianTypeMismatch(lifted, stmts)...)
	}
	if opts.CheckUndeclaredVars && (opts.IncludesResolved || len(ExtractIncludeTargets(tokens)) == 0) {
		found = append(found, checkUndeclaredVariables(lifted, p, opts.GlobalVariables, opts.IncludeDeclaredVariables, opts.IsEndpointFile)...)
	}
	if opts.CheckUndeclaredAssignments && (opts.IncludesResolved || len(ExtractIncludeTargets(tokens)) == 0) {
		found = append(found, checkUndeclaredAssignments(lifted, p, opts.GlobalVariables, opts.IncludeDeclaredVariables, opts.IsEndpointFile)...)
	}
	if opts.CheckSQLParams {
		found = append(found, checkSQLParameterValidation(lifted, ast, p, opts.GlobalVariables, opts.IncludeDeclaredVariables)...)
	}

	// The name a finding is about: the identifier it points at, or the
	// `?name?` of a SQL string it points into. Dotted names (`a.b`, `a.v2_3`,
	// `a.AND + 1`) are keyed by their full dotted name across every constituent
	// identifier token so dotted code-block parameters match cleanly.
	names := make(map[Position]string)
	for i, tok := range lifted {
		switch tok.Type {
		case lexer.TokenIdentifier:
			pos := Position{Line: tok.Line - 1, Character: tok.Column - 1}
			if _, set := names[pos]; !set {
				names[pos] = strings.ToLower(tok.Text)
			}
			if raw, end := dottedNameFromOpt(lifted, i, false); raw != "" {
				for j := i; j < end; j++ {
					if lifted[j].Type == lexer.TokenIdentifier {
						names[Position{Line: lifted[j].Line - 1, Character: lifted[j].Column - 1}] = raw
					}
				}
			}
		case lexer.TokenString:
			line, column := tok.Line-1, tok.Column-1
			runes := []rune(tok.Text)
			for i, r := range runes {
				if r == '?' {
					if end := slices.Index(runes[i+1:], '?'); end > 0 {
						base := extractBaseVarName(string(runes[i+1 : i+1+end]))
						if base != "" {
							names[Position{Line: line, Character: column}] = strings.ToLower(base)
						}
					}
				}
				if r == '\n' {
					line, column = line+1, 0
				} else {
					column++
				}
			}
		}
	}
	var diagnostics []Diagnostic
	for _, d := range found {
		if !codeBlockContextCodes[d.Code] {
			continue
		}
		// The innermost body that holds the finding: bodies are listed
		// outer before inner.
		inside := -1
		for i, body := range bodies {
			if body.holds(d.Range.Start) {
				inside = i
			}
		}
		if inside < 0 {
			continue
		}
		if name, ok := names[d.Range.Start]; ok && bodies[inside].parameters[name] {
			continue
		}
		diagnostics = append(diagnostics, d)
	}
	return diagnostics
}
