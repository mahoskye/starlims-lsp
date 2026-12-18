package providers

import (
	"strings"
	"testing"
)

func commentRunsIntoCode(src string) []Diagnostic {
	return diagsWithCode(GetDiagnostics(src, allDiagnosticOptions()), CodeCommentRunsIntoCode)
}

// [spec diag.comment_runs_into_code] A comment with no `;` of its own runs
// on to the `;` of the statement below it, and the statement never runs.
func TestCommentRunsIntoCode_Flags(t *testing.T) {
	tests := []struct {
		name, src string
		line, col int // 0-based start: the comment's `/*`
		endCol    int // end of the comment's first line
		fragment  string
	}{
		{"an assignment", ":DECLARE nA, nB;\n/* reset the count\nnA := 1;\nnB := nA;\n", 1, 0, 18, "'nA := 1' on line 3"},
		{"a condition", ":DECLARE nA;\nnA := 1;\n\t/* skip the empty ones\n\t:IF nA > 0;\n\t\tnA := 0;\n\t:ENDIF;\n", 2, 1, 23, "':IF nA > 0' on line 4"},
		{"a declaration", "/* the totals\n:DECLARE nGross, nNet;\nnGross := 0;\n", 0, 0, 13, "':DECLARE nGross, nNet' on line 2"},
		{"a procedure header", ":DECLARE nA;\nnA := 1;\n/* the helper below\n:PROCEDURE Helper;\n:RETURN 1;\n:ENDPROC;\n", 2, 0, 19, "':PROCEDURE Helper' on line 4"},
		{"a return", ":PROCEDURE Total;\n:PARAMETERS nA;\n/* done\n:RETURN nA;\n:ENDPROC;\n", 2, 0, 7, "':RETURN nA' on line 4"},
		{"a block end", ":DECLARE nA;\n:IF nA > 0;\n\tnA := 0;\n\t/* leave it at zero\n:ENDIF;\n", 3, 1, 20, "':ENDIF' on line 5"},
		{"a property", ":DECLARE oRow;\n/* name the row\noRow:Name := \"first\";\n", 1, 0, 15, "'oRow:Name := \"first\"' on line 3"},
		{"an element and a compound operator", ":DECLARE aRows;\n/* count it\naRows[1] += 2;\n", 1, 0, 11, "'aRows[1] += 2' on line 3"},
		{"prose over two lines", ":DECLARE nA;\n/* reset the count\n   before the loop starts\nnA := 1;\n", 1, 0, 18, "'nA := 1' on line 4"},
		{"a blank line before the statement", ":DECLARE nA;\n/* reset the count\n\nnA := 1;\n", 1, 0, 18, "'nA := 1' on line 4"},
		{"a statement over two lines", ":DECLARE sSQL;\n/* the query\nsSQL := \"select a\" +\n\t\" from t\";\n", 1, 0, 12, "'sSQL := \"select a\" + \" from t\"' on line 3"},
		{"a banner line with no end", ":DECLARE nA;\n/* ************\nnA := 1;\n", 1, 0, 15, "'nA := 1' on line 3"},
		{"the opener alone, then prose", ":DECLARE nA;\n/*\nreset the count\nnA := 1;\n", 1, 0, 2, "'nA := 1' on line 4"},
		{"CR LF", ":DECLARE nA;\r\n/* reset the count\r\nnA := 1;\r\n", 1, 0, 18, "'nA := 1' on line 3"},
		{"a character outside the BMP", ":DECLARE nA;\n/* \U0001F9EA reset\nnA := 1;\n", 1, 0, 10, "'nA := 1' on line 3"},
		{"a lower-case keyword", ":DECLARE nA;\n/* done\n:return nA;\n", 1, 0, 7, "':return nA' on line 3"},
		{"after a statement on the line", ":DECLARE nA; /* reset the count\nnA := 1;\n", 0, 13, 31, "'nA := 1' on line 2"},
		{"a long statement is cut in the message", ":DECLARE sText;\n/* the text\nsText := \"a text that is rather long, longer than the message has room for\";\n", 1, 0, 11, "'sText := \"a text that is rather long, longer ...' on line 3"},
	}
	for _, tc := range tests {
		t.Run(tc.name, func(t *testing.T) {
			got := commentRunsIntoCode(tc.src)
			if len(got) != 1 {
				t.Fatalf("want one finding, got %+v", got)
			}
			d := got[0]
			if d.Severity != SeverityWarning {
				t.Errorf("severity = %v, want warning", d.Severity)
			}
			want := Range{Start: Position{Line: tc.line, Character: tc.col}, End: Position{Line: tc.line, Character: tc.endCol}}
			if d.Range != want {
				t.Errorf("range = %+v, want %+v", d.Range, want)
			}
			if !strings.Contains(d.Message, tc.fragment) {
				t.Errorf("message %q does not name %s", d.Message, tc.fragment)
			}
		})
	}
}

// The comments a developer writes every day, over several lines: prose,
// headers, lists, examples, and code that is commented out and ended
// properly. None is reported.
func TestCommentRunsIntoCode_OrdinaryCommentsAreSilent(t *testing.T) {
	comments := []struct{ name, text string }{
		// prose
		{"prose ended on its last line", "/* Work out the due date from the received date\n   and the turnaround of the test;"},
		{"prose with the end on a line of its own", "/*\nWork out the due date from the received date\nand the turnaround of the test\n;"},
		{"prose that names a variable and an operator", "/* The total is kept in nTotal and\n   nTotal is never reset here;"},
		{"prose with a colon keyword in the middle of a line", "/* Leaves the loop with :EXITWHILE as soon as\n   the first open order is found;"},
		{"prose with an assignment in the middle of a line", "/* After this block nCount := 0 holds\n   for every lab without orders;"},
		{"one line", "/* reset the count;"},
		// headers
		{"a star header", "/*\n * Procedure: DueDate\n * Parameters: dReceived - the day the sample came in\n * Returns: the day the result is due\n;"},
		{"a dot-leader header", "/* ********************************************************\nDescription.. : Works out the day a result is due\nReturns...... : a date\n******************************************************** ;"},
		{"a banner", "/* ==============================\n   Totals\n   ============================== ;"},
		{"a header that ends in an example call", "/*\n * Usage:\n *   DoProc(\"DueDate\", {dReceived, nDays})\n;"},
		// lists
		{"a list of steps", "/* Steps:\n   1. read the orders\n   2. add the working days\n   3. write the due date;"},
		{"a list of settings with their values", "/* Defaults:\n   nMax := 10 when nothing is set\n   nMin := 1;"},
		{"a list of keywords", "/* Blocks this script uses:\n   :IF and :ENDIF\n   :WHILE and :ENDWHILE;"},
		{"a list of names", "/* Parameters:\n   sLab - the lab\n   nDays - the working days;"},
		{"a labelled line that holds an assignment", "/* Resets the counter\n   Result: nDue := 0;"},
		// examples in documentation
		{"an example, then the end on a line of its own", "/* Call it like this:\nnDue := DoProc(\"DueDate\", {dReceived, 3})\n;"},
		{"an example followed by more prose", "/* Call it like this:\nnDue := DoProc(\"DueDate\", {dReceived, 3})\nand keep the result;"},
		{"a keyword example, then the end on a line of its own", "/* The branch ends with\n:EXITCASE\n;"},
		// code that is commented out
		{"one statement commented out", "/* nDue := nDue + 1;"},
		{"three statements under one opener, their own ends taken out", "/* nA := 1\nnB := 2\nnC := 3;"},
		{"a statement over two lines commented out", "/* nDue := DoProc(\"DueDate\",\n\t{dReceived, 3});"},
		{"a block commented out line by line", "/* :IF nDue > 0;\n/* \tnDue := 0;\n/* :ENDIF;"},
		{"a block under one opener", "/* :IF nDue > 0\n\tnDue := 0\n:ENDIF;"},
		{"a call and a statement under one opener", "/* DoProc(\"Recount\")\nnDue := 0;"},
		{"the opener on a line of its own above the code", "/*\nnDue := 0;"},
		{"commented out with a doubled opener", "/*/* nA := 1\nnDue := 0;"},
		{"commented out with the slash form", "/*/ nA := 1\nnDue := 0;"},
		{"a lead-in, then two statements with their ends taken out", "/* the old way, kept for the audit\nnA := 1\nnDue := nA;"},
		// what other rules report
		{"closed the C way: comment_swallows_code reports it", "/* reset the count\n*/\nnDue := 0;"},
		// not a statement
		{"a call below prose is not judged", "/* send the feed\nDoProc(\"SendFeed\", {nDue});"},
		{"a word that looks like a keyword", "/* see the note\n:Note this is no keyword;"},
		{"half a statement", "/* the limit\nnDue := ;"},
		{"a doc line that names a keyword", "/* the names\n:DECLARE the names of the totals;"},
	}
	if len(comments) < 20 {
		t.Fatalf("want at least twenty comments, have %d", len(comments))
	}
	for _, tc := range comments {
		t.Run(tc.name, func(t *testing.T) {
			src := ":PROCEDURE DueDate;\n:PARAMETERS dReceived, nDays;\n:DECLARE nDue, nA, nB, nC;\n" + tc.text + "\n:RETURN nDue;\n:ENDPROC;\n"
			if got := commentRunsIntoCode(src); len(got) != 0 {
				t.Errorf("reported: %+v\n%s", got, tc.text)
			}
			// The same comment with Windows line endings.
			if got := commentRunsIntoCode(strings.ReplaceAll(src, "\n", "\r\n")); len(got) != 0 {
				t.Errorf("reported with CR LF: %+v\n%s", got, tc.text)
			}
		})
	}
}

// One finding per cause, and the ways out the message gives end it.
func TestCommentRunsIntoCode_NeighboursAndWaysOut(t *testing.T) {
	// A comment closed the C way is comment_swallows_code's, once.
	cStyle := ":DECLARE nA;\n/* reset the count\n*/\nnA := 1;\n"
	if got := commentRunsIntoCode(cStyle); len(got) != 0 {
		t.Errorf("a comment with a `*/`: %+v", got)
	}
	if got := diagsWithCode(GetDiagnostics(cStyle, allDiagnosticOptions()), CodeCommentSwallowsCode); len(got) != 1 {
		t.Errorf("comment_swallows_code: want one, got %+v", got)
	}

	// A comment that never ends is comment_termination's.
	if got := commentRunsIntoCode(":DECLARE nA;\n/* reset the count\nnA := 1\n"); len(got) != 0 {
		t.Errorf("a comment with no end at all: %+v", got)
	}

	// Both ways out leave nothing to report.
	for _, mended := range []string{
		":DECLARE nA;\n/* reset the count;\nnA := 1;\n",
		":DECLARE nA;\n/* reset the count;\n/* nA := 1;\n",
	} {
		if got := commentRunsIntoCode(mended); len(got) != 0 {
			t.Errorf("%q: %+v", mended, got)
		}
	}

	// The comment above it suppresses it, as for any rule.
	suppressed := ":DECLARE nA;\n/* @ssl-disable-next-line comment_runs_into_code;\n/* off until the feed is mended\nnA := 1;\n"
	if got := commentRunsIntoCode(suppressed); len(got) != 0 {
		t.Errorf("suppressed: %+v", got)
	}

	// A SQL data source is not SSL: `/* ... */` is its comment form.
	opts := allDiagnosticOptions()
	opts.IsDataSourceFile = true
	sql := "/* orders of one lab\nby status */\nSELECT ORDNO FROM ORDERS WHERE LAB = 1\n"
	if got := diagsWithCode(GetDiagnostics(sql, opts), CodeCommentRunsIntoCode); len(got) != 0 {
		t.Errorf("a SQL data source: %+v", got)
	}
}
