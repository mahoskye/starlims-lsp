package providers

import (
	"strings"
	"testing"
)

func codesOf(t *testing.T, script string, opts DiagnosticOptions, code string) []Diagnostic {
	t.Helper()
	var out []Diagnostic
	for _, d := range GetDiagnostics(script, opts) {
		if d.Code == code {
			out = append(out, d)
		}
	}
	return out
}

// Issues #263/#269: defaults containing commas are one entry; identifiers
// inside them are not parameter names; SQL-mode headers are checked.
func TestDatasourceDefaultRequiredParsing(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true

	ssl := `:PARAMETERS aIds := {1, nOther}, sMode := Upper("a,b"), nLast;
:RETURN aIds;`
	got := codesOf(t, ssl, opts, CodeDatasourceDefaultRequired)
	if len(got) != 1 || !strings.Contains(got[0].Message, "'nLast'") {
		t.Fatalf("SSL mode: want only nLast, got %v", got)
	}

	sql := "/* banner */\n:PARAMETERS sStatus, nLimit := 5;\nSELECT * FROM orders WHERE status = @sStatus\n"
	got = codesOf(t, sql, opts, CodeDatasourceDefaultRequired)
	if len(got) != 1 || got[0].Range.Start.Line != 1 || !strings.Contains(got[0].Message, "'sStatus'") {
		t.Fatalf("SQL mode: want sStatus on line 2, got %v", got)
	}
}

// The builder cuts the first :PARAMETERS at the first ';', also one that
// closes a comment, and reads the comment as a parameter with no default;
// the SSL runner's RunDS fails each flagged form. A comment after the
// statement's ';', and the same list in a script, are fine.
func TestDatasourceDefaultRequired_CommentWithASemicolonInTheList(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	for _, text := range []string{
		":PARAMETERS nLab := 1, /* the lab;\n\tnB := 2;\n:RETURN nLab + nB;\n",
		":PARAMETERS /* lab; nLab := 1;\n:RETURN nLab;\n",
		":PARAMETERS nLab := 1, /* the lab;\n\tnB := 2;\nSELECT @nLab + @nB AS x\n",
	} {
		got := codesOf(t, text, opts, CodeDatasourceDefaultRequired)
		if len(got) != 1 || !strings.Contains(got[0].Message, "this comment") || got[0].Range.Start.Line != 0 {
			t.Errorf("%q: want one finding on the comment, got %v", text, got)
		}
	}
	for _, text := range []string{
		":PARAMETERS nLab := 1, nB := 2; /* the lab;\n:RETURN nLab + nB;\n",
		":PARAMETERS nLab := 1,\n\tnB := 2;\n:RETURN nLab + nB;\n",
	} {
		if got := codesOf(t, text, opts, CodeDatasourceDefaultRequired); len(got) != 0 {
			t.Errorf("%q: want none, got %v", text, got)
		}
	}
	script := ":PROCEDURE Main;\n:PARAMETERS nLab, /* the lab;\n\tnB;\n:RETURN nLab;\n:ENDPROC;\n"
	if got := codesOf(t, script, DefaultDiagnosticOptions(), CodeDatasourceDefaultRequired); len(got) != 0 {
		t.Errorf("a script: want none, got %v", got)
	}
}

// :DEFAULT is the data source's mistake only in the scope its own
// :PARAMETERS stands in. With those in a helper above, the script level is
// plain SSL: the SSL runner's RunDS runs this data source (10, or 6 with
// 3), and an inline default there would not compile.
func TestNoDefaultStatements_OnlyInTheDataSourceParametersScope(t *testing.T) {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	helperFirst := ":PROCEDURE Helper;\n:PARAMETERS nX := 1;\n:RETURN nX;\n:ENDPROC;\n:PARAMETERS nLab;\n:DEFAULT nLab, 5;\n:RETURN nLab * 2;\n"
	if got := codesOf(t, helperFirst, opts, CodeNoDefaultStatementsInDatasource); len(got) != 0 {
		t.Errorf("script-level :DEFAULT after a helper's :PARAMETERS: %v", got)
	}
	topFirst := ":PARAMETERS nLab := 1;\n:DEFAULT nLab, 5;\n:RETURN nLab;\n"
	if got := codesOf(t, topFirst, opts, CodeNoDefaultStatementsInDatasource); len(got) != 1 {
		t.Errorf("script-level :DEFAULT beside the data source's :PARAMETERS: %v", got)
	}
	none := ":DEFAULT nLab, 5;\n:RETURN 1;\n"
	if got := codesOf(t, none, opts, CodeNoDefaultStatementsInDatasource); len(got) != 1 {
		t.Errorf("script-level :DEFAULT with no :PARAMETERS: %v", got)
	}
}

// Issue #264: inline defaults outside a data source are compile errors;
// the range covers the name through the :=.
func TestInlineDefaultOutsideDatasource(t *testing.T) {
	script := `:PARAMETERS sName := "a", nCount;
:PROCEDURE Lookup;
:PARAMETERS sKey, nLimit := Max(1, 2);
:DEFAULT sKey, "";
:RETURN sKey;
:ENDPROC;`
	got := codesOf(t, script, DefaultDiagnosticOptions(), CodeInlineDefaultOutsideDatasource)
	if len(got) != 2 {
		t.Fatalf("want sName and nLimit, got %v", got)
	}
	if r := got[0].Range; r.Start.Line != 0 || r.Start.Character != 12 || r.End.Character != 20 {
		t.Errorf("sName range = %+v, want name through :=", r)
	}
	if !strings.Contains(got[1].Message, "'nLimit'") || got[1].Severity != SeverityError {
		t.Errorf("second finding = %+v", got[1])
	}

	ds := DefaultDiagnosticOptions()
	ds.IsDataSourceFile = true
	if got := codesOf(t, `:PARAMETERS sName := "a";`, ds, CodeInlineDefaultOutsideDatasource); len(got) != 0 {
		t.Errorf("data sources must not be checked, got %v", got)
	}
}
