package providers

import (
	"strings"
	"testing"
)

// [spec diag.sql_values_misplaced] The message names the argument and
// where the values go, and the range is the array.
func TestSQLValuesMisplaced_WhereTheValuesGo(t *testing.T) {
	for _, c := range []struct{ line, array, message string }{
		{`RunSQL(sSql, {sId});`, `{sId}`, "Argument 2 of 'RunSQL' (sConnectionName) is a string: an array there raises when the call runs. The values for '?' are argument 3: RunSQL(sSQL,, {...})"},
		{`runsql(sSql, ({sId}));`, `({sId})`, "RunSQL(sSQL,, {...})"},
		{`aRows := LSelect(sSql, {sId});`, `{sId}`, "(aFieldList) is not implemented"},
		{`aRows := LSelect(sSql,, {sId});`, `{sId}`, "are argument 4: LSelect(sSQL,,, {...})"},
		{`aRows := LSelect1(sSql, {sId});`, `{sId}`, "are argument 3: LSelect1(sSQL,, {...})"},
		{`aRows := LSearch(sSql, "", {sId});`, `{sId}`, "are argument 4: LSearch(sSQL, vDefaultValue,, {...})"},
		{`aRows := SQLExecute(sSql, {sId});`, `{sId}`, "'SQLExecute' takes no positional values: name a variable in the SQL (?sName?)"},
		{`aRows := Eval({|x| RunSQL(sSql, {x})}, sId);`, `{x}`, "RunSQL(sSQL,, {...})"},
	} {
		text := ":DECLARE sSql, sId, aRows;\nsSql := \"\";\nsId := \"\";\n" + c.line + "\n"
		got := findingsOf(t, text, CodeSQLValuesMisplaced)
		if len(got) != 1 {
			t.Errorf("%s: want one finding, got %+v", c.line, got)
			continue
		}
		at := strings.Index(c.line, c.array)
		if r := got[0].Range; r.Start.Line != 3 || r.Start.Character != at || r.End.Character != at+len(c.array) {
			t.Errorf("%s: range %+v, want the array", c.line, r)
		}
		if got[0].Severity != SeverityError || !strings.Contains(got[0].Message, c.message) {
			t.Errorf("%s: severity %d, message %q; want an error with %q", c.line, got[0].Severity, got[0].Message, c.message)
		}
	}
}

// [spec diag.sql_values_misplaced] What is not certain to raise is not
// reported.
func TestSQLValuesMisplaced_Silent(t *testing.T) {
	for _, line := range []string{
		`RunSQL(sSql,, {sId});`, `aRows := LSelect(sSql,,, {sId});`, `aRows := LSearch(sSql, {"A"},, {sId});`,
		`aRows := GetDataSet(sSql, {sId});`, `RunSQL(sSql, aRows);`, `RunSQL(sSql, aRows[1]);`, `oDb:RunSQL(sSql, {sId});`,
		`RunSQL(sSql, BuildArray({sId}));`, `/* RunSQL(sSql, {sId});`, `sId := "RunSQL(sSql, {sId})";`,
	} {
		if got := findingsOf(t, ":DECLARE sSql, sId, aRows, oDb;\n"+line+"\n", CodeSQLValuesMisplaced); len(got) != 0 {
			t.Errorf("%s: want nothing, got %+v", line, got)
		}
	}
}
