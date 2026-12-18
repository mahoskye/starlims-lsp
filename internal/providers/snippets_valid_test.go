package providers

import (
	"regexp"
	"testing"
)

// A snippet is the server's own word for how a file is written, so what
// it expands to must pass the server's own rules: the SQL data source
// snippet wrote its parameter as `?sParam1?`, which
// datasource_sql_question_placeholder reports as an error in that file.
// [spec feature.snippets/A8]
func TestSnippets_ADataSourceSnippetExpandsToWhatTheRulesAccept(t *testing.T) {
	stop := regexp.MustCompile(`\$\{\d+:([^}]*)\}`)
	for _, item := range GetSnippetCompletions(true) {
		text := stop.ReplaceAllString(item.InsertText, "$1")
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = true
		for _, d := range GetDiagnostics(text, opts) {
			if d.Severity == SeverityError {
				t.Errorf("snippet %q expands to text with an error: %s: %s\n%s", item.Label, d.Code, d.Message, text)
			}
		}
	}
}
