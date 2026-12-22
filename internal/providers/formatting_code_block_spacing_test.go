package providers

import (
	"strings"
	"testing"
)

// [spec feature.formatting/A22] — with operator spacing off, a code block
// keeps the spacing around its operators as written, as a statement does.
// Taking it out glued `.AND.` to the names beside it, and SSL reads
// `x.AND.a` as one name.
func TestFormatDocument_CodeBlockKeepsOperatorSpacingWhenOff(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.OperatorSpacing = false
	src := ":DECLARE f, g, a, n;\n" +
		"f := {|x| x .AND. a .OR. .NOT. x};\n" +
		"g := {|x| x+a};\n" +
		"n := a + 1;\n"
	got := applyProviderEdits(t, src, FormatDocument(src, opts))
	for _, line := range strings.Split(strings.TrimSpace(src), "\n")[1:] {
		if !strings.Contains(got, line+"\n") {
			t.Errorf("formatted with operator spacing off:\n%s\nwant the line kept as written: %s", got, line)
		}
	}
}
