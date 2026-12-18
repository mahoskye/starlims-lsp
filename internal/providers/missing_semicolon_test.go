package providers

import "testing"

// The last statement of a file has to end with `;` like every other. The
// SSL runner built from the compiler's source refuses each of the flagged
// texts with "Expected ;, found end of input".
// [spec diag.missing_semicolon]
func TestMissingSemicolon_LastStatementOfTheFile(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	flagged := map[string]Range{
		":DECLARE n;\nn := 1;\n:RETURN n\n":      {Start: Position{Line: 2, Character: 8}, End: Position{Line: 2, Character: 9}},
		":PARAMETERS a, b":                       {Start: Position{Line: 0, Character: 15}, End: Position{Line: 0, Character: 16}},
		":DECLARE n;\nn := 1\n\n\n":              {Start: Position{Line: 1, Character: 5}, End: Position{Line: 1, Character: 6}},
		":PROCEDURE P;\n:RETURN 1;\n:ENDPROC":    {Start: Position{Line: 2, Character: 0}, End: Position{Line: 2, Character: 8}},
		"x := Len(\"a\") /* why;\n":              {Start: Position{Line: 0, Character: 12}, End: Position{Line: 0, Character: 13}},
		":CLASS C;\n:DECLARE nTotal":             {Start: Position{Line: 1, Character: 9}, End: Position{Line: 1, Character: 15}},
		"x := \"a\" + 1":                         {Start: Position{Line: 0, Character: 11}, End: Position{Line: 0, Character: 12}},
		":DECLARE n;\r\nn := {|q| q + 1}\r\n":    {Start: Position{Line: 1, Character: 5}, End: Position{Line: 1, Character: 16}},
		":DECLARE n;\nDoProc(\"Work\", {n})\n\n": {Start: Position{Line: 1, Character: 18}, End: Position{Line: 1, Character: 19}},
		// The runner: "Expected ;, found end of input". The lexer reads
		// the dotted part of the path as one token of its own.
		":DECLARE n;\n:INCLUDE Chk.Lib": {Start: Position{Line: 1, Character: 12}, End: Position{Line: 1, Character: 16}},
		":INCLUDE Chk.Lib\n":            {Start: Position{Line: 0, Character: 12}, End: Position{Line: 0, Character: 16}},
		":CLASS A;\n:INHERIT Chk.Base":  {Start: Position{Line: 1, Character: 12}, End: Position{Line: 1, Character: 17}},
	}
	for text, want := range flagged {
		messages, ranges := findingsWithCode(text, CodeMissingSemicolon, opts)
		if len(ranges) != 1 || ranges[0] != want {
			t.Errorf("%q: missing_semicolon at %+v, want once at %+v", text, ranges, want)
			continue
		}
		if messages[0] != "Missing ';' - the last statement of the file is not ended" {
			t.Errorf("%q: message %q", text, messages[0])
		}
	}

	// Ended, empty, or open for a cause another rule reports.
	silent := []string{
		"",
		"\n\n",
		":DECLARE n;\nn := 1;\n",
		":DECLARE n;\nn := 1;",
		"/* only a comment;\n",
		"x := 1;\n/* a note;\n",
		"x := 1;\n/* a comment with no end\n",
		"x := \"a string with no end\n",
		"x := Len(\"a\"\n",
		"x := {1, 2\n",
		"fn := {|q| q + 1\n",
		"x := 1 2\n",
		"x := #\n",
		":PROCEDURE P;\n:RETURN 1;\n:ENDPROC;\n:REGION Notes;\nfree text\n",
		":REGION Notes;\nfree text\n:ENDREGION;\n",
	}
	for _, text := range silent {
		if _, ranges := findingsWithCode(text, CodeMissingSemicolon, opts); len(ranges) != 0 {
			t.Errorf("%q: missing_semicolon at %+v, want none", text, ranges)
		}
	}
}
