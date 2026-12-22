package providers

import "testing"

// The data source builder reads the first :PARAMETERS in an SSL data
// source as the data source's own, wherever it stands, and leaves every
// later :PARAMETERS as plain SSL. Each shape below was run through RunDS in
// the SSL runner.
func TestDataSource_FirstParametersIsTheDataSources(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	cases := []struct {
		name, text string
		want       map[string]int
	}{
		{
			// Runs: 9. A helper procedure defaults its parameter with
			// :DEFAULT, the only form plain SSL takes.
			"helper's :DEFAULT runs",
			":PARAMETERS nA := 1;\n:PROCEDURE W;\n:PARAMETERS n;\n:DEFAULT n, 4;\n:RETURN n * 2;\n:ENDPROC;\n:RETURN nA + DoProc(\"W\");\n",
			map[string]int{},
		},
		{
			// Refused: "Expected ;, found :=".
			"helper's inline default does not compile",
			":PARAMETERS nA := 1;\n:PROCEDURE W;\n:PARAMETERS n := 4;\n:RETURN n * 2;\n:ENDPROC;\n:RETURN nA + DoProc(\"W\");\n",
			map[string]int{CodeInlineDefaultOutsideDatasource: 1},
		},
		{
			// Refused: "No default value for one or more parameters." The
			// helper's :PARAMETERS comes first, so it is the data source's.
			"helper above the data source's parameters",
			":PROCEDURE W;\n:PARAMETERS n;\n:RETURN n * 2;\n:ENDPROC;\n:PARAMETERS nA := 1;\n:RETURN nA + DoProc(\"W\", {2});\n",
			map[string]int{CodeDatasourceDefaultRequired: 1, CodeInlineDefaultOutsideDatasource: 1},
		},
		{
			// Refused: "Expected ;, found :=".
			"two parameter statements with defaults",
			":PARAMETERS nA := 1;\n:PARAMETERS nB := 2;\n:RETURN nA + nB;\n",
			map[string]int{CodeInlineDefaultOutsideDatasource: 1},
		},
	}
	codes := []string{CodeDatasourceDefaultRequired, CodeInlineDefaultOutsideDatasource, CodeNoDefaultStatementsInDatasource}
	for _, c := range cases {
		t.Run(c.name, func(t *testing.T) {
			for _, code := range codes {
				if got := len(codesOf(t, c.text, opts, code)); got != c.want[code] {
					t.Errorf("%s: %d, want %d", code, got, c.want[code])
				}
			}
		})
	}
}
