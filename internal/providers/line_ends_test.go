package providers

import "testing"

// A CR that no LF follows is a line end. Read with LF in its place a text
// keeps every offset; the text to format keeps the CR inside a value.
// [spec feature.diagnostics_pipeline/A48]
func TestLineEnds_BareCR(t *testing.T) {
	cases := []struct{ raw, read, format string }{
		{":DECLARE n;\rn := 1;\r", ":DECLARE n;\nn := 1;\n", ":DECLARE n;\nn := 1;\n"},
		{":DECLARE n;\r\nn := 1;\r\n", ":DECLARE n;\r\nn := 1;\r\n", ":DECLARE n;\r\nn := 1;\r\n"},
		{"/* a\rnote;\rn := 1;\r", "/* a\nnote;\nn := 1;\n", "/* a\nnote;\nn := 1;\n"},
		{"s := \"a\rb\";\rn := 1;", "s := \"a\nb\";\nn := 1;", "s := \"a\rb\";\nn := 1;"},
		{"s := 'ü\rb' + [c\rd];\r", "s := 'ü\nb' + [c\nd];\n", "s := 'ü\rb' + [c\rd];\n"},
		{":REGION Notes;\rfree\rtext\r:ENDREGION;\rn := 1;\r", ":REGION Notes;\nfree\ntext\n:ENDREGION;\nn := 1;\n", ":REGION Notes;\rfree\rtext\r:ENDREGION;\nn := 1;\n"},
		{"n := 1;\r\r\nm := 2;\r", "n := 1;\n\r\nm := 2;\n", "n := 1;\n\r\nm := 2;\n"},
		{"n := 1;", "n := 1;", "n := 1;"},
		{"\r", "\n", "\n"},
	}
	for _, c := range cases {
		if got := HasBareCR(c.raw); got != (c.raw != c.read) {
			t.Errorf("HasBareCR(%q) = %v", c.raw, got)
		}
		if got := LineEndsAsLF(c.raw); got != c.read || len(got) != len(c.raw) {
			t.Errorf("LineEndsAsLF(%q) = %q, want %q", c.raw, got, c.read)
		}
		if got := KeepValueLineEnds(c.raw); got != c.format {
			t.Errorf("KeepValueLineEnds(%q) = %q, want %q", c.raw, got, c.format)
		}
	}
}
