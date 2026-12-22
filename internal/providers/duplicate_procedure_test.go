package providers

import (
	"strings"
	"testing"
)

// [spec diag.duplicate_procedure] — a procedure name defined twice in one
// file, in any case, does not compile ("Duplicate procedure a" in the SSL
// runner); the second name is reported, with or without a comment before
// it, and different names are not.
func TestDuplicateProcedure(t *testing.T) {
	got := GetDiagnostics(":PROCEDURE A;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE /* again; a;\n:RETURN 2;\n:ENDPROC;\n", DiagnosticOptions{})
	var found []Diagnostic
	for _, d := range got {
		if d.Code == CodeDuplicateProcedure {
			found = append(found, d)
		}
	}
	if len(found) != 1 || found[0].Range.Start.Line != 3 || !strings.Contains(found[0].Message, "line 1") {
		t.Errorf("got %+v, want one on line 4 naming line 1", found)
	}
	if got := allCodes(":PROCEDURE A;\n:ENDPROC;\n:PROCEDURE B;\n:ENDPROC;\n"); strings.Contains(got, "duplicate_procedure") {
		t.Errorf("different names: %s", got)
	}
	inline := ":PROCEDURE Main;\n:RETURN GetInlineCode(\"TplA\");\n:ENDPROC;\n:BEGININLINECODE TplA;\n:PROCEDURE Main;\n:RETURN 1;\n:ENDPROC;\n:ENDINLINECODE;\n:RETURN DoProc(\"Main\");\n"
	if got := allCodes(inline); strings.Contains(got, "duplicate_procedure") {
		t.Errorf("a procedure in an inline-code body: %s", got)
	}
}
