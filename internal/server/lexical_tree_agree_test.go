package server

import (
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// lastNodeEnd returns the end of the last node of kind in a syntax tree,
// looking into children.
func lastNodeEnd(nodes []SyntaxTreeNode, kind string) (end protocol.Position, found bool) {
	for _, n := range nodes {
		if n.Kind == kind {
			end, found = n.Range.End, true
		}
		if e, ok := lastNodeEnd(n.Children, kind); ok {
			end, found = e, true
		}
	}
	return end, found
}

// [spec feature.lexical_tokens/A14] A comment, a string, a code block or a
// :REGION body with no end runs to the end of the text, final line breaks
// included: where the syntax tree ends the same node, and where what is
// typed next still belongs to it.
func TestLexicalTokens_UnendedTokenRunsToTheEndOfTheText(t *testing.T) {
	// The token ends at the end of the text, or just after `after`, or just
	// before `before`. node is the syntax tree's node that ends with it.
	for name, c := range map[string]struct{ text, kind, node, after, before string }{
		"a comment":                      {text: "nA := 1;\n/* never ended\nstill\n", kind: "comment", node: "comment"},
		"a comment and blank lines":      {text: "/* never ended\n\n\n", kind: "comment", node: "banner"},
		"a comment without a line break": {text: "nA := 1;\n/* never ended", kind: "comment", node: "comment"},
		"a comment after longer letters": {text: "sA := \"😀\"; /* never ended 😀\n", kind: "comment", node: "comment"},
		"a string":                       {text: "sA := \"never ended\nstill\n", kind: "string", node: "statement"},
		"a string in single quotes":      {text: "sA := 'never ended\n\n", kind: "string", node: "statement"},
		"a string in brackets":           {text: "sA := [never ended\n\n", kind: "string", node: "statement"},
		"a string without a line break":  {text: "sA := \"never ended", kind: "string", node: "statement"},
		"a code block":                   {text: "fnA := {|x| x +\n\n", kind: "codeBlock", node: "statement"},
		"a region body":                  {text: ":REGION Sql;\nselect 1\n\n", kind: "text", node: "text"},
		"a region body that is ended":    {text: ":REGION Sql;\nselect 1\n\n:ENDREGION;\nnA := 1;\n", kind: "text", node: "text", before: ":ENDREGION"},
		"an ended body, closer indented": {text: ":REGION Sql;\nselect 1\n\t:ENDREGION;\n", kind: "text", node: "text", before: "\t:ENDREGION"},
		"an ended body on one line":      {text: ":REGION Sql; select 1 :ENDREGION;\n", kind: "text", node: "text", before: ":ENDREGION"},
		"a comment that is ended":        {text: "/* ended\nhere;\n\nnA := 1;\n", kind: "comment", node: "banner", after: "here;"},
		"a string that is ended":         {text: "sA := \"ended\nhere\"", kind: "string", after: "here\""},
	} {
		for _, eol := range []string{"\n", "\r\n"} {
			text := strings.ReplaceAll(c.text, "\n", eol)
			s := newTestServerWithDocument(text)

			var lexical LexicalTokensResult
			callCustom(t, s, MethodLexicalTokens, LexicalTokensParams{TextDocument: TextDocumentIdentifier{URI: testURI}}, &lexical)
			var got *protocol.Position
			for i := range lexical.Tokens {
				if lexical.Tokens[i].Kind == c.kind {
					got = &lexical.Tokens[i].Range.End
				}
			}
			if got == nil {
				t.Errorf("%s: no %s token in %+v", name, c.kind, lexical.Tokens)
				continue
			}

			want := positionAt(text, len(text))
			switch {
			case c.after != "":
				want = positionAt(text, strings.Index(text, c.after)+len(c.after))
			case c.before != "":
				want = positionAt(text, strings.Index(text, c.before))
			}
			if *got != want {
				t.Errorf("%s (%q line ends): the %s token ends at %+v, want %+v", name, eol, c.kind, *got, want)
			}

			if c.node == "" {
				continue
			}
			var tree SyntaxTreeResult
			callCustom(t, s, MethodSyntaxTree, SyntaxTreeParams{TextDocument: TextDocumentIdentifier{URI: testURI}}, &tree)
			nodeEnd, ok := lastNodeEnd(tree.Nodes, c.node)
			if !ok {
				t.Errorf("%s: no %s node in the tree %+v", name, c.node, tree.Nodes)
				continue
			}
			if nodeEnd != *got {
				t.Errorf("%s (%q line ends): the %s token ends at %+v and the tree's %s node at %+v", name, eol, c.kind, *got, c.node, nodeEnd)
			}
		}
	}
}
