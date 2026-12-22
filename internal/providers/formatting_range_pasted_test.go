package providers

import (
	"strings"
	"testing"
)

// [spec feature.formatting/A16] A range whose first line is indented less
// than the block that opens above it takes its place from that block's
// opening line: code pasted flush left into a block is indented as the
// block's body. The first line used to keep its place.
func TestFormatDocumentRange_BodyPastedFlushLeftIsIndented(t *testing.T) {
	cases := []struct {
		name, doc   string
		first, last int
		want        string
	}{
		{"two statements in an :IF",
			":PROCEDURE P;\n\t:IF bA;\nnB:=1;\nnC:=2;\n\t:ENDIF;\n:ENDPROC;\n", 2, 3,
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n\t\tnC := 2;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"one statement after a sibling",
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\nnC:=2;\n\t:ENDIF;\n:ENDPROC;\n", 3, 3,
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n\t\tnC := 2;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"one level short",
			":PROCEDURE P;\n\t:IF bA;\n\tnB:=1;\n\t:ENDIF;\n:ENDPROC;\n", 2, 2,
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"a block with a block in it",
			":PROCEDURE P;\n\t:DECLARE i, nB;\n\n:FOR i := 1 :TO 3;\n:IF i > 1;\nnB := i;\n:ENDIF;\n:NEXT;\n\n\t:RETURN nB;\n:ENDPROC;\n", 3, 7,
			":PROCEDURE P;\n\t:DECLARE i, nB;\n\n\t:FOR i := 1 :TO 3;\n\t\t:IF i > 1;\n\t\t\tnB := i;\n\t\t:ENDIF;\n\t:NEXT;\n\n\t:RETURN nB;\n:ENDPROC;\n"},
		{"with the line that closes the block",
			":PROCEDURE P;\n\t:IF bA;\nnB:=1;\n\t:ENDIF;\n\tnC:=2;\n:ENDPROC;\n", 2, 4,
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n\t:ENDIF;\n\tnC := 2;\n:ENDPROC;\n"},
		{"a closing line first",
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n:ENDIF;\n:ENDPROC;\n", 3, 3,
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"an :ELSE first",
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n:ELSE;\nnB := 2;\n\t:ENDIF;\n:ENDPROC;\n", 3, 4,
			":PROCEDURE P;\n\t:IF bA;\n\t\tnB := 1;\n\t:ELSE;\n\t\tnB := 2;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"a comment first",
			":PROCEDURE P;\n\t:IF bA;\n/* why;\nnB:=1;\n\t:ENDIF;\n:ENDPROC;\n", 2, 3,
			":PROCEDURE P;\n\t:IF bA;\n\t\t/* why;\n\t\tnB := 1;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"under an opening line that is itself flush left",
			":IF bA;\nnB:=1;\n:ENDIF;\n", 1, 1,
			":IF bA;\n\tnB := 1;\n:ENDIF;\n"},
		{"under an opening line indented with spaces",
			":PROCEDURE P;\n    :IF bA;\nnB:=1;\n    :ENDIF;\n:ENDPROC;\n", 2, 2,
			":PROCEDURE P;\n    :IF bA;\n    \tnB := 1;\n    :ENDIF;\n:ENDPROC;\n"},
		{"in a class method",
			":CLASS Sample;\n\n:PROCEDURE Check;\n\t:IF Me:Done;\nMe:Count:=1;\n\t:ENDIF;\n:ENDPROC;\n", 4, 4,
			":CLASS Sample;\n\n:PROCEDURE Check;\n\t:IF Me:Done;\n\t\tMe:Count := 1;\n\t:ENDIF;\n:ENDPROC;\n"},
		{"with CR LF",
			":PROCEDURE P;\r\n\t:IF bA;\r\nnB:=1;\r\n\t:ENDIF;\r\n:ENDPROC;\r\n", 2, 2,
			// The edit replaces the line with its CR: output is LF (A10).
			":PROCEDURE P;\r\n\t:IF bA;\r\n\t\tnB := 1;\n\t:ENDIF;\r\n:ENDPROC;\r\n"},
		{"a string over two lines keeps its second line",
			":PROCEDURE P;\n\t:IF bA;\nsB:=\"one\ntwo\";\n\t:ENDIF;\n:ENDPROC;\n", 2, 3,
			":PROCEDURE P;\n\t:IF bA;\n\t\tsB := \"one\ntwo\";\n\t:ENDIF;\n:ENDPROC;\n"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			opts := DefaultFormattingOptions()
			got := applyRange(t, tc.doc, tc.first, tc.last, opts)
			if got != tc.want {
				t.Fatalf("got:\n%q\nwant:\n%q", got, tc.want)
			}
			if again := applyRange(t, got, tc.first, tc.last, opts); again != got {
				t.Errorf("a second format changed it:\n%q", again)
			}
			if before, after := statementHeads(tc.doc), statementHeads(got); strings.Join(before, " ") != strings.Join(after, " ") {
				t.Errorf("the statements changed:\nbefore: %v\nafter:  %v", before, after)
			}
		})
	}
}

// [spec feature.formatting/A16] With spaces configured the pasted body is
// indented with spaces.
func TestFormatDocumentRange_BodyPastedFlushLeftIsIndentedWithSpaces(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.IndentStyle = "space"
	doc := ":PROCEDURE P;\n    :IF bA;\nnB:=1;\n    :ENDIF;\n:ENDPROC;\n"
	want := ":PROCEDURE P;\n    :IF bA;\n        nB := 1;\n    :ENDIF;\n:ENDPROC;\n"
	if got := applyRange(t, doc, 2, 2, opts); got != want {
		t.Errorf("got:\n%q\nwant:\n%q", got, want)
	}
}

// [spec feature.formatting/A16] In a formatted document, whole statements
// pasted flush left into it come back, by Format Selection on them, as
// Format Document lays them out.
func TestFormatDocumentRange_PastedStatementsComeBackAsAFullFormat(t *testing.T) {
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
sOut := "other";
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
		lines := strings.Split(doc, "\n")
		n := len(lines) - 1
		for first := 0; first < n; first++ {
			for last := first; last < n; last++ {
				pasted := append([]string{}, lines...)
				for l := first; l <= last; l++ {
					pasted[l] = strings.TrimLeft(pasted[l], " \t")
				}
				if strings.TrimSpace(pasted[first]) == "" {
					continue // the edit starts on the blank line, and says nothing of it
				}
				if got := applyRange(t, strings.Join(pasted, "\n"), first, last, opts); got != doc {
					t.Fatalf("%s: lines %d..%d pasted flush left came back as:\n%s", style, first, last, got)
				}
			}
		}
	}
}

// [spec feature.formatting/A16] A block whose other statements are flush
// left is written so, and a statement in it keeps its place: a range does
// not leave one line indented among lines that are not.
func TestFormatDocumentRange_BlockWrittenFlushLeftStaysFlushLeft(t *testing.T) {
	for _, tc := range []struct {
		name, doc   string
		first, last int
		want        string
	}{
		{"the statement above is flush left",
			":PROCEDURE P;\n:IF bA;\nnA := 0;\nnB:=1;\n:ENDIF;\n:ENDPROC;\n", 3, 3,
			":PROCEDURE P;\n:IF bA;\nnA := 0;\nnB := 1;\n:ENDIF;\n:ENDPROC;\n"},
		{"the block's first statement, and the one below is flush left",
			":PROCEDURE P;\n:IF bA;\nnA:=0;\nnB := 1;\n:ENDIF;\n:ENDPROC;\n", 2, 2,
			":PROCEDURE P;\n:IF bA;\nnA := 0;\nnB := 1;\n:ENDIF;\n:ENDPROC;\n"},
		{"the block's only statement, under an opening line that is not indented either",
			":PROCEDURE P;\n:IF bA;\n:RETURN   1;\n:ENDIF;\n:ENDPROC;\n", 2, 2,
			":PROCEDURE P;\n:IF bA;\n:RETURN 1;\n:ENDIF;\n:ENDPROC;\n"},
		{"the statement above is indented more than the block asks for",
			":PROCEDURE P;\n\t:IF bA;\n\t\t\tnA := 0;\n\t\tnB:=1;\n\t:ENDIF;\n:ENDPROC;\n", 3, 3,
			":PROCEDURE P;\n\t:IF bA;\n\t\t\tnA := 0;\n\t\tnB := 1;\n\t:ENDIF;\n:ENDPROC;\n"},
	} {
		t.Run(tc.name, func(t *testing.T) {
			if got := applyRange(t, tc.doc, tc.first, tc.last, DefaultFormattingOptions()); got != tc.want {
				t.Errorf("got:\n%q\nwant:\n%q", got, tc.want)
			}
		})
	}
}

// [spec feature.formatting/A16] A first line indented more than the block
// above it asks for keeps its place, as it did.
func TestFormatDocumentRange_FirstLineIndentedMoreKeepsItsPlace(t *testing.T) {
	doc := ":PROCEDURE P;\n\t:IF bA;\n\t\t\t\tnB:=1;\n\t:ENDIF;\n:ENDPROC;\n"
	want := ":PROCEDURE P;\n\t:IF bA;\n\t\t\t\tnB := 1;\n\t:ENDIF;\n:ENDPROC;\n"
	if got := applyRange(t, doc, 2, 2, DefaultFormattingOptions()); got != want {
		t.Errorf("got:\n%q\nwant:\n%q", got, want)
	}
}
