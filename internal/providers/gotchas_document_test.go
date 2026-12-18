package providers

import (
	"os"
	"strings"
	"testing"
)

// [spec diag.unexpected_token] docs/ssl-reference/gotchas.md showed a region
// named by a quoted string as correct code, and --validate reports that
// header. The SSL runner (built from compiler source) compiles
// `:REGION Name;` and stops on `:REGION "Name";`, so the document was the
// one that was wrong. The examples of gotcha #22 have to validate, and the
// quoted name has to stay reported (QA round before v0.36).
func TestGotchasDocument_RegionExamplesValidate(t *testing.T) {
	data, err := os.ReadFile("../../docs/ssl-reference/gotchas.md")
	if err != nil {
		t.Fatal(err)
	}
	doc := string(data)
	start := strings.Index(doc, "## Gotcha #22:")
	if start < 0 {
		t.Fatal("gotcha #22 is not in the document")
	}
	section := doc[start:]
	if end := strings.Index(section[1:], "\n## "); end >= 0 {
		section = section[:end+1]
	}
	fences := strings.Split(section, "```ssl\n")[1:]
	if len(fences) < 2 {
		t.Fatalf("want the section's two examples, got %d", len(fences))
	}
	for _, fence := range fences {
		code := fence[:strings.Index(fence, "```")]
		for _, d := range GetDiagnostics(code, DefaultDiagnosticOptions()) {
			if d.Severity == SeverityError {
				t.Errorf("an example of gotcha #22 is reported: line %d %s: %s\n%s", d.Range.Start.Line+1, d.Code, d.Message, code)
			}
		}
	}

	quoted := ":REGION \"ReportTemplate\";\n\tDear $name$\n:ENDREGION;\n"
	got := unexpectedTokens(t, quoted)
	if len(got) != 1 || got[0].Range.Start.Line != 0 || got[0].Range.Start.Character != 8 ||
		got[0].Message != "Unexpected string \"ReportTemplate\" - expected a region name after ':REGION'" {
		t.Errorf("a quoted region name: got %+v", got)
	}
	if got := unexpectedTokens(t, ":REGION ReportTemplate;\n\tDear $name$\n:ENDREGION;\n"); len(got) != 0 {
		t.Errorf("a bare region name: got %+v", got)
	}
}
