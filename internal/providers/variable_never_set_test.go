package providers

import (
	"fmt"
	"strings"
	"testing"
)

func neverSet(text string, change func(*DiagnosticOptions)) string {
	opts := DefaultDiagnosticOptions()
	opts.CheckVariablesNeverSet = true
	if change != nil {
		change(&opts)
	}
	var found []string
	for _, d := range diagsWithCode(GetDiagnostics(text, opts), CodeVariableNeverSet) {
		line := []rune(strings.Split(text, "\n")[d.Range.Start.Line])
		_, read, _ := strings.Cut(d.Message, "on line ")
		read, _, _ = strings.Cut(read, ",")
		found = append(found, fmt.Sprintf("%s@%d read %s", string(line[d.Range.Start.Character:d.Range.End.Character]), d.Range.Start.Line+1, read))
	}
	return strings.Join(found, " | ")
}

func TestVariableNeverSet(t *testing.T) {
	// [spec diag.variable_never_set]
	for body, want := range map[string]string{
		// A read, and nothing that gives a value.
		`DoProc("Note", {sA});`:                  "sA@2 read 3",
		`:RETURN SA;`:                            "sA@2 read 3",
		`sA = "x";`:                              "sA@2 read 3",
		`oB := 1; :RETURN oB:sA + sA;`:           "sA@2 read 3",
		`SQLExecute("SELECT 1 WHERE A = ?sA?");`: "sA@2 read 3",
		`Eval({|x| x + sA}, 1);`:                 "sA@2 read 3",
		`Eval({|sA| sA := 1}, 1); :RETURN sA;`:   "sA@2 read 3",
		`:IF sA[1] == 2; :ENDIF;`:                "sA@2 read 3",
		`sA:Trim();`:                             "sA@2 read 3",
		`AAdd(sA, 1);`:                           "sA@2 read 3",
		`String:Format("{0}", {sA});`:            "sA@2 read 3",
		"\n:RETURN sA + sA;":                     "sA@2 read 4",
		// Nothing reads it.
		`:RETURN 1;`:     "",
		`:RETURN oB:sA;`: "",
		`:RETURN sA(1);`: "",
		`:DECLARE sA;`:   "",
		`/* sA is gone;`: "",
		// Something gives it a value.
		`:RETURN sA; sA := 1;`:                   "",
		`sA += 1; :RETURN sA;`:                   "",
		`sA++; :RETURN sA;`:                      "",
		`--sA; :RETURN sA;`:                      "",
		`:FOR sA := 1 :TO 2; Abs(sA); :NEXT;`:    "",
		`:DEFAULT sA, 1; :RETURN sA;`:            "",
		`sA[1][2] := 1; :RETURN sA;`:             "",
		`sA:b:c := 1; :RETURN sA;`:               "",
		`:IF (sA := 1) > 0; :RETURN sA; :ENDIF;`: "",
		`Eval({|x| sA := x}, 1); :RETURN sA;`:    "",
		// Something may, out of sight.
		`SetByName("s" + "A", 1); :RETURN sA;`: "",
		`ExecUdf(oB); :RETURN sA;`:             "",
		`Eval(oB, 1); :RETURN sA;`:             "",
		`AEval({1}, oB); :RETURN sA;`:          "",
		// The way to .NET's String.
		`:RETURN sA:Format("{0}", {1});`: "",
		`:RETURN sA:Empty;`:              "",
	} {
		text := ":PROCEDURE P;\n:DECLARE sA;\n" + body + "\n:ENDPROC;\n"
		if got := neverSet(text, nil); got != want {
			t.Errorf("%s: got %q, want %q", body, got, want)
		}
	}
}

func TestVariableNeverSet_AcrossTheFile(t *testing.T) {
	// [spec diag.variable_never_set]
	const reads = ":PROCEDURE P;\n:DECLARE sA;\n:RETURN sA;\n:ENDPROC;\n"
	for name, tc := range map[string]struct{ text, want string }{
		"set by another procedure":      {reads + ":PROCEDURE Q;\nsA := 1;\n:ENDPROC;\n", ""},
		"set at the top":                {"sA := 1;\n" + reads, ""},
		"another's own variable":        {reads + ":PROCEDURE Q;\n:DECLARE sA;\nsA := 1;\n:ENDPROC;\n", "sA@2 read 3"},
		"another's parameter":           {reads + ":PROCEDURE Q;\n:PARAMETERS sA;\nsA := 1;\n:ENDPROC;\n", "sA@2 read 3"},
		"text run in another procedure": {reads + ":PROCEDURE Q;\nExecUdf(sB);\n:ENDPROC;\n", "sA@2 read 3"},
		"declared twice":                {":PROCEDURE P;\n:DECLARE sA;\n:DECLARE sA;\n:RETURN sA;\n:ENDPROC;\n", "sA@2 read 4"},
		"an include":                    {":INCLUDE Shared.Names;\n" + reads, ""},
		"a parameter":                   {":PROCEDURE P;\n:PARAMETERS sA;\n:RETURN sA;\n:ENDPROC;\n", ""},
		"a public":                      {":PROCEDURE P;\n:PUBLIC sA;\n:RETURN sA;\n:ENDPROC;\n", ""},
		"outside every procedure":       {":DECLARE sA;\n:RETURN sA;\n", ""},
		"a class field":                 {":CLASS C;\n:DECLARE sA;\n:PROCEDURE P;\n:RETURN Me:sA;\n:ENDPROC;\n", ""},
		"a method":                      {":CLASS C;\n" + reads, "sA@3 read 4"},
		"suppressed":                    {strings.Replace(reads, ":DECLARE", "/* @ssl-disable-next-line variable_never_set;\n:DECLARE", 1), ""},
	} {
		if got := neverSet(tc.text, nil); got != tc.want {
			t.Errorf("%s: got %q, want %q", name, got, tc.want)
		}
	}
	if got := neverSet(reads, func(o *DiagnosticOptions) {
		o.CheckVariablesNeverSet = false
		o.CheckUndeclaredVars = true
		o.CheckUnusedVars = true
	}); got != "" {
		t.Errorf("turned off: %q", got)
	}
	if got := neverSet(reads, func(o *DiagnosticOptions) { o.IsDataSourceFile = true }); got != "" {
		t.Errorf("a data source: %q", got)
	}
}
