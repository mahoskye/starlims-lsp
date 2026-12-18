package providers

import (
	"fmt"
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// cursorText splits a source at its `|@` cursor mark.
func cursorText(t *testing.T, marked string) (text string, line, column int) {
	t.Helper()
	before, after, ok := strings.Cut(marked, "|@")
	if !ok {
		t.Fatalf("no cursor mark in %q", marked)
	}
	lastLine := before[strings.LastIndex(before, "\n")+1:]
	return before + after, strings.Count(before, "\n") + 1, len([]rune(lastLine)) + 1
}

func parsedSymbols(text string) ([]parser.ProcedureInfo, []parser.VariableInfo) {
	p := parser.NewParser(lexer.NewLexer(text).Tokenize())
	ast := p.Parse()
	return p.ExtractProcedures(ast), p.ExtractVariables()
}

// renamed applies a rename at the cursor mark; "" when it is refused.
func renamed(t *testing.T, marked, newName string) string {
	t.Helper()
	text, line, column := cursorText(t, marked)
	procs, vars := parsedSymbols(text)
	edit := Rename(text, line, column, newName, "file:///t.ssl", procs, vars)
	if edit == nil {
		return ""
	}
	return applyProviderEdits(t, text, edit.Changes["file:///t.ssl"])
}

// [spec feature.rename/A27]
// [spec feature.rename/A28]
// [spec feature.references/A21]
// [spec feature.references/A22]
// [spec feature.references/A23]
// [spec feature.references/A24]
func TestRename_EditsOnlyTheSymbol(t *testing.T) {
	cases := []struct{ name, marked, want string }{
		{"member and string in a code block",
			":DECLARE Total|@, fnA;\nfnA := {|o| o:Total + Total + Len(\"Total\")};\n",
			":DECLARE zNew, fnA;\nfnA := {|o| o:Total + zNew + Len(\"Total\")};\n"},
		{"block parameter hides the variable",
			":DECLARE nV|@, fnA, y;\nfnA := {|nV, b| nV * b};\ny := nV;\n",
			":DECLARE zNew, fnA, y;\nfnA := {|nV, b| nV * b};\ny := zNew;\n"},
		{"nested block and later lines",
			":DECLARE nV|@, fnA;\nfnA := {|x|\n  Eval({|nV| nV}, x) +\n  nV};\n",
			":DECLARE zNew, fnA;\nfnA := {|x|\n  Eval({|nV| nV}, x) +\n  zNew};\n"},
		{"dispatch string in a code block",
			":PROCEDURE Calc|@;\n:ENDPROC;\nfnA := {|x| DoProc(\"Calc\", {x})};\n",
			":PROCEDURE zNew;\n:ENDPROC;\nfnA := {|x| DoProc(\"zNew\", {x})};\n"},
		{"placeholders",
			":DECLARE sA|@, sB, oU, aR;\naR := SQLExecute(\"\u00e9 select ?sA?, ?oU:sA?, ?sB + sA?, ?aR[sA]?\n where a in (?SA?) and sA = '?'\");\n",
			":DECLARE zNew, sB, oU, aR;\naR := SQLExecute(\"\u00e9 select ?zNew?, ?oU:sA?, ?sB + zNew?, ?aR[zNew]?\n where a in (?zNew?) and sA = '?'\");\n"},
		{"region payload",
			":DECLARE sA|@, aR;\n:REGION Sql;\nselect sA from t where b = ?sA?\n:ENDREGION;\naR := SQLExecute(GetRegion(\"Sql\"));\n",
			":DECLARE zNew, aR;\n:REGION Sql;\nselect sA from t where b = ?zNew?\n:ENDREGION;\naR := SQLExecute(GetRegion(\"Sql\"));\n"},
		{"label and module path",
			":INCLUDE Done.Util;\n:DECLARE Done|@;\nDone := 1;\nBranch(\"LABEL Done\");\n:LABEL Done;\n",
			":INCLUDE Done.Util;\n:DECLARE zNew;\nzNew := 1;\nBranch(\"LABEL Done\");\n:LABEL Done;\n"},
		{"inline code name",
			":DECLARE Done|@;\n:BEGININLINECODE Done;\n:ENDINLINECODE;\nDone := 1;\n",
			":DECLARE zNew;\n:BEGININLINECODE Done;\n:ENDINLINECODE;\nzNew := 1;\n"},
		{"procedure with a local of its own name",
			":PROCEDURE Calc|@;\n:DECLARE Calc;\nCalc := 1;\n:ENDPROC;\n:PROCEDURE B;\nDoProc(\"Calc\");\n:ENDPROC;\n",
			":PROCEDURE zNew;\n:DECLARE Calc;\nCalc := 1;\n:ENDPROC;\n:PROCEDURE B;\nDoProc(\"zNew\");\n:ENDPROC;\n"},
		{"the local of that procedure",
			":PROCEDURE Calc;\n:DECLARE Calc;\nCa|@lc := 1;\n:ENDPROC;\n:PROCEDURE B;\nDoProc(\"Calc\");\n:ENDPROC;\n",
			":PROCEDURE Calc;\n:DECLARE zNew;\nzNew := 1;\n:ENDPROC;\n:PROCEDURE B;\nDoProc(\"Calc\");\n:ENDPROC;\n"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			if got := renamed(t, tc.marked, "zNew"); got != tc.want {
				t.Errorf("got\n%s\nwant\n%s", got, tc.want)
			}
		})
	}
}

// [spec feature.rename/A29]
func TestRename_StatementNamesRefused(t *testing.T) {
	for _, marked := range []string{
		":DECLARE Done;\n:LABEL Do|@ne;\n",
		":CLASS Do|@ne;\n",
		":INCLUDE Do|@ne.Util;\n",
		":INCLUDE Util.Done|@;\n",
		":CLASS A;\n:INHERIT Util.Do|@ne;\n",
		":REGION Do|@ne;\nx\n:ENDREGION;\n",
		":BEGININLINECODE Do|@ne;\n:ENDINLINECODE;\n",
	} {
		if got := renamed(t, marked, "zNew"); got != "" {
			t.Errorf("%q: expected no edits, got\n%s", marked, got)
		}
		text, line, column := cursorText(t, marked)
		procs, vars := parsedSymbols(text)
		if got := PrepareRename(text, line, column, "file:///t.ssl", procs, vars); got != nil {
			t.Errorf("%q: prepare-rename must reject, got %+v", marked, got)
		}
	}
}

// [spec feature.rename/A30]
func TestRename_NameInUse(t *testing.T) {
	const two = ":PROCEDURE P;\n:DECLARE sId|@, sName;\nsId := sName;\n:ENDPROC;\n:PROCEDURE Q;\n:DECLARE sOther;\nsOther := \"\";\n:ENDPROC;\n"
	cases := []struct {
		name, marked, newName string
		conflict              bool
	}{
		{"another local", two, "sName", true},
		{"another local, other casing", two, "SNAME", true},
		{"its own casing", two, "SID", false},
		{"a local of another procedure", two, "sOther", false},
		{"a procedure name", two, "Q", false},
		{"another procedure", ":PROCEDURE P|@;\n:ENDPROC;\n:PROCEDURE Q;\n:ENDPROC;\n", "q", true},
		{"a block parameter that would capture it", ":DECLARE nA|@, fnA;\nfnA := {|x| x * nA};\n", "x", true},
		{"a block parameter elsewhere", ":DECLARE nA|@, fnA;\nnA := 1;\nfnA := {|x| x};\n", "x", false},
		{"a top-level name against a local that would hide it", ":PUBLIC gA|@;\n:PROCEDURE P;\n:DECLARE sB;\nsB := gA;\n:ENDPROC;\n", "sB", true},
		{"a top-level name against an unrelated local", ":PUBLIC gA|@;\n:PROCEDURE P;\n:DECLARE sB;\nsB := 1;\n:ENDPROC;\n", "sB", false},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			text, line, column := cursorText(t, tc.marked)
			procs, vars := parsedSymbols(text)
			if got := RenameConflicts(text, line, column, tc.newName, procs, vars); got != tc.conflict {
				t.Errorf("RenameConflicts = %v, want %v", got, tc.conflict)
			}
			if got := renamed(t, tc.marked, tc.newName); (got == "") != tc.conflict {
				t.Errorf("edits = %q, want refusal %v", got, tc.conflict)
			}
		})
	}
}

// [spec feature.references/A21]
func TestReferences_FromInsideACodeBlock(t *testing.T) {
	text, line, column := cursorText(t, ":DECLARE nV, fnA;\nnV := 1;\nfnA := {|nV| n|@V * 2};\n")
	procs, vars := parsedSymbols(text)
	locs := FindReferencesWithScope(text, line, column, "file:///t.ssl", true, procs, vars)
	if len(locs) != 2 || locs[0].Range.Start != (Position{2, 9}) || locs[1].Range.Start != (Position{2, 13}) {
		t.Errorf("expected the block's own two nV, got %+v", locs)
	}
}

// [spec feature.document_highlight/A7]
func TestDocumentHighlight_PlaceholderAndCodeBlock(t *testing.T) {
	text, line, column := cursorText(t, ":DECLARE sId|@, fnA;\nfnA := {|o| o:sId + sId};\nSQLExecute(\"select a from t where b = ?sId?\");\n")
	procs, vars := parsedSymbols(text)
	got := GetDocumentHighlights(text, line, column, "file:///t.ssl", nil, procs, vars)
	if len(got) != 3 || got[0].Kind != DocumentHighlightWrite ||
		got[1].Range.Start != (Position{1, 20}) || got[1].Kind != DocumentHighlightRead ||
		got[2].Range.Start != (Position{2, 39}) || got[2].Kind != DocumentHighlightRead {
		t.Errorf("unexpected highlights %+v", got)
	}
}

// [spec feature.rename/A34] A class field is used as Me:field in its own
// methods and in the classes that inherit it, and as obj:field wherever an
// object of the class goes. Those are member accesses, which are never
// renamed (A20), so renaming the field from its :DECLARE would change the
// declaration and nothing else.
func TestRename_ClassFieldIsRefused(t *testing.T) {
	const class = ":CLASS Counter;\n:DECLARE nCount%s, sLabel;\n\n" +
		":PROCEDURE Constructor;\n:PARAMETERS nCount%s;\nMe:nCount := nCount;\n:ENDPROC;\n\n" +
		":PROCEDURE Next;\n:DECLARE nStep%s;\nnStep := 1;\nMe:nCount := Me:nCount + nStep;\n:RETURN Me:nCount;\n:ENDPROC;\n"
	mark := func(field, parameter, local string) string { return fmt.Sprintf(class, field, parameter, local) }
	cases := []struct {
		name, marked string
		field        bool
		want         string
	}{
		{"the field in its :DECLARE", mark("|@", "", ""), true, ""},
		{"the constructor's parameter of the same name", mark("", "|@", ""), false,
			":PARAMETERS zNew;\nMe:nCount := zNew;\n"},
		{"a local of a method", mark("", "", "|@"), false,
			":DECLARE zNew;\nzNew := 1;\nMe:nCount := Me:nCount + zNew;\n"},
		{"a name declared at the top of a script that is no class",
			":DECLARE nCount|@;\nnCount := 1;\n", false, ":DECLARE zNew;\nzNew := 1;\n"},
	}
	for _, tc := range cases {
		t.Run(tc.name, func(t *testing.T) {
			text, line, column := cursorText(t, tc.marked)
			procs, vars := parsedSymbols(text)
			if got := RenamesClassField(text, line, column, procs, vars); got != tc.field {
				t.Errorf("RenamesClassField = %v, want %v", got, tc.field)
			}
			prepared := PrepareRename(text, line, column, "file:///t.ssl", procs, vars)
			got := renamed(t, tc.marked, "zNew")
			if tc.field {
				if prepared != nil || got != "" {
					t.Errorf("a field must be refused: prepare %+v, edits %q", prepared, got)
				}
				return
			}
			if prepared == nil || !strings.Contains(got, tc.want) {
				t.Errorf("prepare %+v, renamed text:\n%s\nwant it to contain:\n%s", prepared, got, tc.want)
			}
			if strings.Contains(got, "Me:zNew") {
				t.Errorf("a member access was renamed:\n%s", got)
			}
		})
	}
}
