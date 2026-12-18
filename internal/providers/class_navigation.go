// What hover says of a class, a method and a field reached through a class
// site, and how the sites of a class symbol are highlighted. Normative
// behavior: catalog/features/hover.md and document_highlight.md, "Classes".
package providers

import (
	"fmt"
	"strings"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// RenderClassMethodHover renders hover for a method reached as Me:Name(),
// Base:Name() or oVar:Name(): what a procedure's hover says, under origin,
// the line that names the class or script that declares it.
func RenderClassMethodHover(p WorkspaceProcInfo, origin string) string {
	return renderProcedureHoverWithOrigin(parser.ProcedureInfo{
		Name:       p.Name,
		Parameters: p.Parameters,
		Doc:        p.Doc,
		StartLine:  p.StartLine,
		EndLine:    p.EndLine,
	}, origin)
}

// RenderClassHover renders hover for a class named by :CLASS, :INHERIT or
// CreateUdObject: its name, the parent it inherits as written ("" for
// none), its file, and how many fields and methods it declares. extra is
// the count of further class files the name resolves to.
func RenderClassHover(display, parent, file string, fields, methods, extra int) string {
	var b strings.Builder
	fmt.Fprintf(&b, "**%s**\n\n*Class*", display)
	if parent != "" {
		fmt.Fprintf(&b, "\n\n**Inherits:** `%s`", parent)
	}
	if file != "" {
		fmt.Fprintf(&b, "\n\n**File:** `%s`", file)
	}
	fmt.Fprintf(&b, "\n\n%d field(s), %d method(s)", fields, methods)
	if extra > 0 {
		fmt.Fprintf(&b, "\n\n*+%d other match(es) — use go-to-definition to choose*", extra)
	}
	return b.String()
}

// RenderClassFieldHover renders hover for a field of a class: its name,
// the class that declares it, and where, as an editor counts the place
// (both from 1).
func RenderClassFieldHover(name, class string, line, column int) string {
	return fmt.Sprintf("**%s**\n\n*field of class `%s`*\n\n**Declared at:** Line %d, Column %d", name, class, line, column)
}

// HighlightsOf classifies ranges of text as document highlight does: a
// declaration or the target of an assignment is a Write, anything else a
// Read.
func HighlightsOf(text string, tokens []lexer.Token, ranges []Range) []DocumentHighlight {
	lineStarts := computeLineRuneStarts(strings.Split(text, "\n"))
	highlights := make([]DocumentHighlight, 0, len(ranges))
	for _, r := range ranges {
		highlights = append(highlights, DocumentHighlight{Range: r, Kind: classifyHighlightKind(tokens, r, lineStarts)})
	}
	return highlights
}
