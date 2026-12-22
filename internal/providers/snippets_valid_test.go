package providers

import (
	"regexp"
	"testing"
)

func expandSnippetDefaults(src string) string {
	withDefault := regexp.MustCompile(`\$\{\d+:([^}]*)\}`)
	bare := regexp.MustCompile(`\$\{\d+\}|\$\d+`)
	// Expand nested defaults (up to 3 passes) then strip bare stops like ${0} or $0.
	out := src
	for range 3 {
		next := withDefault.ReplaceAllString(out, "$1")
		if next == out {
			break
		}
		out = next
	}
	return bare.ReplaceAllString(out, "")
}

func expandSnippetWithStubBodies(src string) string {
	// Fill body-only tab stop lines (e.g. `\t${1}` inside `:TRY;`/`:FINALLY;`)
	// with a valid statement so structural rules like try_structure/finally_empty
	// verify the surrounding template cleanly.
	bodyLine := regexp.MustCompile(`(?m)^([ \t]+)\$\{\d+\}[ \t]*$`)
	return expandSnippetDefaults(bodyLine.ReplaceAllString(src, "${1}nStub := 0;"))
}

// A snippet is the server's own word for how a file is written, so what
// it expands to must pass the server's own rules: the SQL data source
// snippet wrote its parameter as `?sParam1?`, which
// datasource_sql_question_placeholder reports as an error in that file.
// [spec feature.snippets/A8]
func TestSnippets_ADataSourceSnippetExpandsToWhatTheRulesAccept(t *testing.T) {
	for _, item := range GetSnippetCompletions(true) {
		text := expandSnippetDefaults(item.InsertText)
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = true
		for _, d := range GetDiagnostics(text, opts) {
			if d.Severity == SeverityError {
				t.Errorf("snippet %q expands to text with an error: %s: %s\n%s", item.Label, d.Code, d.Message, text)
			}
		}
	}
}

// [spec feature.snippets/A5]
func TestSnippets_StandardSnippetsExpandWithoutCompileErrors(t *testing.T) {
	// Snippets that are fragments requiring enclosing syntax (e.g., `:DEFAULT`
	// after `:PARAMETERS`, `:INHERIT` after `:CLASS`, `Base:` inside a class).
	wrap := map[string]func(string) string{
		"default": func(s string) string { return ":PARAMETERS sParam;\n" + s },
		"inherit": func(s string) string { return ":CLASS Demo;\n" + s },
		"else":    func(s string) string { return ":IF .T.;\n\tx := 1;\n" + s + "\n:ENDIF;" },
	}
	for _, item := range GetSnippetCompletions(false) {
		text := expandSnippetWithStubBodies(item.InsertText)
		if fn, ok := wrap[item.Label]; ok {
			text = fn(text)
		}
		opts := DefaultDiagnosticOptions()
		for _, d := range GetDiagnostics(text, opts) {
			if d.Severity == SeverityError {
				t.Errorf("standard snippet %q expands to text with an error: %s: %s\n%s", item.Label, d.Code, d.Message, text)
			}
		}
	}
}
