package providers

import (
	"strings"
	"testing"
)

// applyRange range-formats lines first..last (0-based) and returns the
// whole document.
func applyRange(t *testing.T, doc string, first, last int, opts FormattingOptions) string {
	t.Helper()
	edits := FormatDocumentRange(doc, first, 0, last, 0, opts)
	if len(edits) != 1 {
		t.Fatalf("lines %d..%d: want one edit, got %d", first, last, len(edits))
	}
	lines := strings.Split(doc, "\n")
	r := edits[0].Range
	out := append([]string{}, lines[:r.Start.Line]...)
	out = append(out, edits[0].NewText)
	return strings.Join(append(out, lines[r.End.Line+1:]...), "\n")
}

// [spec feature.formatting/A16]
func TestFormatDocumentRange_FormattedCodeUnchangedAtAnyDepth(t *testing.T) {
	src := `:PROCEDURE Run;
:PARAMETERS nA, aRows;
:DECLARE i, sOut;
:FOR i := 1 :TO Len(aRows);
:IF aRows[i] > nA;
sOut := "over";
:ELSE;
:BEGINCASE;
:CASE nA == 1;
sOut := "one";
:EXITCASE;
:OTHERWISE;
sOut := SQLExecute("select a, b, c, d from Orders where a = 1 and b = 'some longer value' and c = 3 and d = 4");
:EXITCASE;
:ENDCASE;
:ENDIF;
:NEXT;
:TRY;
DoProc("Save", {sOut});
:CATCH;
sOut := "";
:ENDTRY;
:RETURN sOut;
:ERROR;
:RETURN "";
:ENDPROC;

:PROCEDURE Other;
:RETURN 1;
:ENDPROC;
`
	for _, style := range []string{"tab", "space"} {
		opts := DefaultFormattingOptions()
		opts.IndentStyle = style
		doc := FormatDocument(src, opts)[0].NewText
		n := strings.Count(doc, "\n")
		for first := 0; first < n; first++ {
			for last := first; last < n; last++ {
				if got := applyRange(t, doc, first, last, opts); got != doc {
					t.Fatalf("%s: lines %d..%d changed formatted code:\n%s", style, first, last, got)
				}
			}
		}
	}
}

// A first line indented less than its depth, or with other characters than
// the configured unit, keeps its place; closers step out from there.
// [spec feature.formatting/A16]
func TestFormatDocumentRange_StepsOutFromFirstLine(t *testing.T) {
	cases := []struct {
		name, doc   string
		first, last int
		want        string
	}{
		{"flat file", ":PROCEDURE P;\n:IF bA;\nnB:=1;\n:ENDIF;\nnC:=2;\n:ENDPROC;\n", 2, 4,
			":PROCEDURE P;\n:IF bA;\nnB := 1;\n:ENDIF;\nnC := 2;\n:ENDPROC;\n"},
		{"one level short", ":PROCEDURE P;\n:IF bA;\n\tnB:=1;\n:ENDIF;\nnC:=2;\n:ENDPROC;\n", 2, 4,
			":PROCEDURE P;\n:IF bA;\n\tnB := 1;\n:ENDIF;\nnC := 2;\n:ENDPROC;\n"},
		{"indented with spaces", ":IF bA;\n    nB:=1;\n:ENDIF;\nnC:=2;\n", 1, 3,
			":IF bA;\n    nB := 1;\n:ENDIF;\nnC := 2;\n"},
		{"deeper than its depth", "\t\t:IF bA;\n\t\t\tnB:=1;\n\t\t:ENDIF;\n\t\tnC:=2;\n", 1, 3,
			"\t\t:IF bA;\n\t\t\tnB := 1;\n\t\t:ENDIF;\n\t\tnC := 2;\n"},
		{"opener below the closer", ":IF bA;\n\tnB:=1;\n:ELSE;\nnB:=2;\n:ENDIF;\n", 1, 4,
			":IF bA;\n\tnB := 1;\n:ELSE;\n\tnB := 2;\n:ENDIF;\n"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			opts := DefaultFormattingOptions()
			got := applyRange(t, tc.doc, tc.first, tc.last, opts)
			if got != tc.want {
				t.Fatalf("got:\n%q\nwant:\n%q", got, tc.want)
			}
			if again := applyRange(t, got, tc.first, tc.last, opts); again != got {
				t.Errorf("second format changed it:\n%q", again)
			}
		})
	}
}

// With spaces configured and tabs in the file, the spaces that align a
// continuation line are not indentation levels.
func TestFormatDocumentRange_AlignmentIsNotIndentation(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.IndentStyle = "space"
	doc := ":IF bA;\n\tsB := \"\";\n:ENDIF;\nsC := \"a string that is rather long to begin with, \" + sSomeVariable + \" and then goes on some more\";\n"
	once := applyRange(t, doc, 1, 3, opts)
	if !strings.Contains(once, "\n\tsB") || strings.Count(once, "\t") != 1 || strings.Count(once, "\n") != 5 {
		t.Fatalf("unexpected layout:\n%q", once)
	}
	if again := applyRange(t, once, 1, 4, opts); again != once {
		t.Errorf("second format changed it:\n%q\n%q", once, again)
	}
}
