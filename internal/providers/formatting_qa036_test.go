package providers

import (
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// statementHeads returns the first code token of every statement in text,
// in upper case: what the statements are, whatever their layout. A test
// compares it before and after a format to see that no statement was lost,
// gained or cut in two.
func statementHeads(text string) []string {
	var heads []string
	atStart := true
	for _, t := range lexer.NewLexer(text).Tokenize() {
		switch {
		case t.Type == lexer.TokenWhitespace || t.Type == lexer.TokenComment || t.Type == lexer.TokenEOF:
		case t.Text == ";":
			atStart = true
		case atStart:
			heads = append(heads, strings.ToUpper(t.Text))
			atStart = false
		}
	}
	return heads
}

// rangeOnEachLineChangesNothing range-formats every line of formatted text
// on its own and expects the text back (feature.formatting A14).
func rangeOnEachLineChangesNothing(t *testing.T, formatted string, opts FormattingOptions) {
	t.Helper()
	for i := 0; i < strings.Count(formatted, "\n"); i++ {
		edits := FormatDocumentRange(formatted, i, 0, i, 0, opts)
		if len(edits) == 0 {
			continue
		}
		lines := strings.Split(formatted, "\n")
		r := edits[0].Range
		got := strings.Join(append(append(append([]string{}, lines[:r.Start.Line]...), edits[0].NewText), lines[r.End.Line+1:]...), "\n")
		if got != formatted {
			t.Errorf("a range format of line %d changed formatted text:\n%s\nto:\n%s", i, formatted, got)
			return
		}
	}
}

// formatsStable formats text, checks that the result formats to itself and
// holds the statements the input held, and returns it.
func formatsStable(t *testing.T, text string, opts FormattingOptions) string {
	t.Helper()
	out := formatAll(text, opts)
	if again := formatAll(out, opts); again != out {
		t.Errorf("a second format changed the text:\nfirst:\n%s\nsecond:\n%s", out, again)
	}
	if before, after := statementHeads(text), statementHeads(out); strings.Join(before, " ") != strings.Join(after, " ") {
		t.Errorf("formatting changed the statements:\nbefore: %v\nafter:  %v\n%s", before, after, out)
	}
	return out
}

// [spec fmt.indent_style] A bracket opened on the last line of a string
// that spans lines aligns its continuation lines with its first item on
// that line, as after a one-line string. The column used to be counted
// from the start of the statement, the whole string included: past the
// alignment cap the arguments hung one level in, and short of it they sat
// to the right of the item they belong under.
func TestFormatDocument_BracketAfterMultiLineStringAligns(t *testing.T) {
	for _, tc := range []struct{ name, in, want string }{
		{
			name: "the closing quote on its own line",
			in:   ":PROCEDURE Build;\n:PARAMETERS bAll;\n:DECLARE sSQL;\nsSQL := \"\n    SELECT ordno\n    FROM orders\n\" + IIf(bAll,\n\"\",\n\" and owner = 2\");\n:RETURN sSQL;\n:ENDPROC;\n",
			want: "\tsSQL := \"\n    SELECT ordno\n    FROM orders\n\" + IIf(bAll,\n" +
				"        \"\",\n" +
				"        \" and owner = 2\");\n",
		},
		{
			name: "the closing quote at the statement's indentation, as a SQL layout leaves it",
			in:   ":PROCEDURE Build;\n:PARAMETERS bAll;\n:DECLARE sSQL;\nsSQL := \"\n\t    SELECT ordno\n\t    FROM orders\n\t\" + IIf(bAll,\n\"\",\n\" and owner = 2\");\n:RETURN sSQL;\n:ENDPROC;\n",
			want: "\tsSQL := \"\n\t    SELECT ordno\n\t    FROM orders\n\t\" + IIf(bAll,\n" +
				"\t        \"\",\n" +
				"\t        \" and owner = 2\");\n",
		},
		{
			name: "text before the closing quote",
			in:   ":PROCEDURE Build;\n:PARAMETERS bAll;\n:DECLARE sSQL;\nsSQL := \"select ordno\nfrom orders\" + IIf(bAll,\n\"\",\n\" and owner = 2\");\n:RETURN sSQL;\n:ENDPROC;\n",
			want: "\tsSQL := \"select ordno\nfrom orders\" + IIf(bAll,\n" +
				"                   \"\",\n" +
				"                   \" and owner = 2\");\n",
		},
		{
			name: "the last line of the string indented with a tab",
			in:   ":PROCEDURE Build;\n:PARAMETERS bAll;\n:DECLARE sSQL;\nsSQL := \"select ordno\n\tfrom orders\" + IIf(bAll,\n\"\",\n\" and owner = 2\");\n:RETURN sSQL;\n:ENDPROC;\n",
			want: "\tsSQL := \"select ordno\n\tfrom orders\" + IIf(bAll,\n" +
				"\t                   \"\",\n" +
				"\t                   \" and owner = 2\");\n",
		},
		{
			name: "a one-line string, the model",
			in:   ":PROCEDURE Build;\n:PARAMETERS bAll;\n:DECLARE sSQL;\nsSQL := \"x\" + IIf(bAll,\n\"\",\n\" and owner = 2\");\n:RETURN sSQL;\n:ENDPROC;\n",
			want: "\tsSQL := \"x\" + IIf(bAll,\n" +
				"\t                  \"\",\n" +
				"\t                  \" and owner = 2\");\n",
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			out := formatsStable(t, tc.in, DefaultFormattingOptions())
			if !strings.Contains(out, tc.want) {
				t.Errorf("got:\n%s\nwant it to hold:\n%s", out, tc.want)
			}
			rangeOnEachLineChangesNothing(t, out, DefaultFormattingOptions())
		})
	}
}

// [spec fmt.indent_style] A bracket that hangs after a string over several
// lines, and its closer, keep the place they had: one level past the line
// the statement starts on, and back on it.
func TestFormatDocument_BracketAfterMultiLineStringHangsFromItsStatement(t *testing.T) {
	in := ":PROCEDURE Build;\n:PARAMETERS bAll;\n:DECLARE sSQL;\n:IF bAll;\nsSQL := \"select ordno\nfrom orders\" + IIf(\nbAll,\n\"\"\n);\n:ENDIF;\n:RETURN sSQL;\n:ENDPROC;\n"
	want := "\t\tsSQL := \"select ordno\nfrom orders\" + IIf(\n\t\t\tbAll,\n\t\t\t\"\"\n\t\t);\n"
	if out := formatsStable(t, in, DefaultFormattingOptions()); !strings.Contains(out, want) {
		t.Errorf("got:\n%s\nwant it to hold:\n%s", out, want)
	}
}

// [spec feature.formatting/A19] A chain that goes on, on the next line,
// with a member named like a keyword stays one statement. The lexer reads
// `:Next` there as the keyword, and the formatter put a ';' before it and
// wrote `:NEXT (10);`: a statement that ran became two that do not.
func TestFormatDocument_ChainMemberNamedLikeAKeywordIsNotCut(t *testing.T) {
	for _, tc := range []struct{ name, in, want string }{
		{
			name: "a call",
			in:   ":PROCEDURE Pick;\n:DECLARE oRandom, nPick;\noRandom := LimsNETConnect(\"\", \"System.Random\");\nnPick := oRandom\n:Next(10);\n:RETURN nPick;\n:ENDPROC;\n",
			want: "\tnPick := oRandom\n\t\t:Next(10);\n",
		},
		{
			name: "two calls, each on its line",
			in:   ":PROCEDURE Pick;\n:DECLARE oCursor, sRow;\nsRow := oCursor\n:Next(1)\n:Next(2);\n:RETURN sRow;\n:ENDPROC;\n",
			want: "\tsRow := oCursor\n\t\t:Next(1)\n\t\t:Next(2);\n",
		},
		{
			name: "a property with a member after it",
			in:   ":PROCEDURE Tell;\n:PARAMETERS oResult;\n:DECLARE sText;\nsText := oResult\n:Error:Message;\n:RETURN sText;\n:ENDPROC;\n",
			want: "\tsText := oResult\n\t\t:Error:Message;\n",
		},
		{
			name: "a property that is assigned",
			in:   ":PROCEDURE Mark;\n:PARAMETERS oJob;\noJob\n:Default := 5;\n:RETURN oJob;\n:ENDPROC;\n",
			want: "\toJob\n\t\t:Default := 5;\n",
		},
		{
			name: "in a :FOR body, whose own :NEXT stays the keyword",
			in:   ":PROCEDURE Pick;\n:PARAMETERS oRandom;\n:DECLARE i, nPick;\n:FOR i := 1 :TO 3;\nnPick := oRandom\n:next(10);\n:NEXT;\n:RETURN nPick;\n:ENDPROC;\n",
			want: "\t:FOR i := 1 :TO 3;\n\t\tnPick := oRandom\n\t\t\t:next(10);\n\t:NEXT;\n",
		},
		{
			name: "with CR LF",
			in:   ":PROCEDURE Pick;\r\n:PARAMETERS oRandom;\r\n:DECLARE nPick;\r\nnPick := oRandom\r\n:Next(10);\r\n:RETURN nPick;\r\n:ENDPROC;\r\n",
			want: "\tnPick := oRandom\n\t\t:Next(10);\n",
		},
		{
			name: "in a class",
			in:   ":CLASS Picker;\n:DECLARE oRandom;\n:PROCEDURE Pick;\n:DECLARE nPick;\nnPick := Me:oRandom\n:Next(10);\n:RETURN nPick;\n:ENDPROC;\n",
			want: "\tnPick := Me:oRandom\n\t\t:Next(10);\n",
		},
	} {
		t.Run(tc.name, func(t *testing.T) {
			out := formatsStable(t, tc.in, DefaultFormattingOptions())
			if !strings.Contains(out, tc.want) {
				t.Errorf("got:\n%s\nwant it to hold:\n%s", out, tc.want)
			}
			rangeOnEachLineChangesNothing(t, out, DefaultFormattingOptions())
		})
	}
}

// [spec feature.formatting/A19] A range on the member's line alone is
// widened to the chain's statement and leaves it one statement too.
func TestFormatDocumentRange_ChainMemberNamedLikeAKeywordIsNotCut(t *testing.T) {
	doc := ":PROCEDURE Pick;\n\t:PARAMETERS oRandom;\n\t:DECLARE nPick;\n\n\tnPick := oRandom\n:Next( 10 );\n\n\t:RETURN nPick;\n:ENDPROC;\n"
	want := ":PROCEDURE Pick;\n\t:PARAMETERS oRandom;\n\t:DECLARE nPick;\n\n\tnPick := oRandom\n\t\t:Next(10);\n\n\t:RETURN nPick;\n:ENDPROC;\n"
	for _, line := range []int{4, 5} {
		if got := applyRange(t, doc, line, line, DefaultFormattingOptions()); got != want {
			t.Errorf("a range on line %d:\n%s\nwant:\n%s", line, got, want)
		}
	}
}

// [spec fmt.semicolon_enforcement] A keyword that can be the keyword is
// still read as one after a statement that lost its ';': the ';' is put
// back and the keyword keeps its casing and its place in the block.
func TestFormatDocument_LostSemicolonBeforeAKeywordIsStillRepaired(t *testing.T) {
	in := ":PROCEDURE Sum;\n:PARAMETERS aRows, nMax;\n:DECLARE i, nSum, nLast;\nnSum := 0;\n" +
		":FOR i := 1 :TO Len(aRows)\n:step 2;\n" +
		":IF aRows[i] > nMax;\nnLast := nMax\n:else;\nnLast := aRows[i]\n:ENDIF;\n" +
		"nSum := nSum + nLast\n:NEXT;\n" +
		"DoProc(\"Log\", {nSum})\n:IF (nSum > nMax);\nnSum := nMax\n:ENDIF;\n" +
		"nLast := nSum\n:RETURN nSum;\n:ENDPROC;\n"
	want := ":PROCEDURE Sum;\n\t:PARAMETERS aRows, nMax;\n\t:DECLARE i, nSum, nLast;\n\n\tnSum := 0;\n\n" +
		"\t:FOR i := 1 :TO Len(aRows)\n\t\t:STEP 2;\n" +
		"\t\t:IF aRows[i] > nMax;\n\t\t\tnLast := nMax;\n\t\t:ELSE;\n\t\t\tnLast := aRows[i];\n\t\t:ENDIF;\n\n" +
		"\t\tnSum := nSum + nLast;\n\t:NEXT;\n\n" +
		"\tDoProc(\"Log\", {nSum});\n\n\t:IF (nSum > nMax);\n\t\tnSum := nMax;\n\t:ENDIF;\n\n" +
		"\tnLast := nSum;\n\n\t:RETURN nSum;\n:ENDPROC;\n"
	out := formatAll(in, DefaultFormattingOptions())
	if out != want {
		t.Errorf("got:\n%s\nwant:\n%s", out, want)
	}
	if again := formatAll(out, DefaultFormattingOptions()); again != out {
		t.Errorf("a second format changed the text:\n%s", again)
	}
}
