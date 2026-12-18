package providers

import (
	"reflect"
	"sort"
	"strings"
	"testing"
)

// dsFindings returns "code line:column" for every finding of a data
// source, hints and infos included.
func dsFindings(text string) []string {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	opts.IncludeInfoDiagnostics = true
	var out []string
	for _, d := range GetDiagnostics(text, opts) {
		out = append(out, d.Code+" "+itoa(d.Range.Start.Line)+":"+itoa(d.Range.Start.Character))
	}
	sort.Strings(out)
	return out
}

func itoa(n int) string {
	if n == 0 {
		return "0"
	}
	var b []byte
	for ; n > 0; n /= 10 {
		b = append([]byte{byte('0' + n%10)}, b...)
	}
	return string(b)
}

// The SQL may start on the line the header ends on. The data source
// builder takes the parameters and leaves the rest as the SQL wherever
// the `;` stands; the file was read as SSL, with an error on every `@`.
// [spec feature.diagnostics_pipeline/A42]
func TestDataSourceHeader_SQLOnTheHeadersLine(t *testing.T) {
	for _, text := range []string{
		":PARAMETERS sDay := \"\"; SELECT A FROM T WHERE D = @sDay\n",
		":PARAMETERS sDay := \"\"; /* c */ SELECT A FROM T WHERE D = @sDay\n",
		":DSN := LIMS; :PARAMETERS sDay := \"\"; /* c */ /* d */ SELECT A\nFROM T WHERE D = @sDay",
		":PARAMETERS sDay := \"\";\rSELECT A FROM T\rWHERE D = @sDay\r",
	} {
		if !IsSQLModeDataSource(text) {
			t.Errorf("%q is not read as a SQL data source", text)
		}
		if got := dsFindings(text); len(got) != 0 {
			t.Errorf("%q: findings %v, want none", text, got)
		}
		if names, _, _ := DataSourceEntryParameters(text); !reflect.DeepEqual(names, []string{"sDay"}) {
			t.Errorf("%q: parameters %v, want [sDay]", text, names)
		}
	}
	// What follows a symbol reads the line once: the header, then the
	// names of the placeholders where they stand.
	if view, ok := DataSourceSymbolText(":PARAMETERS sDay := \"\"; SELECT A FROM T WHERE D = @sDay\n"); !ok ||
		view != ":PARAMETERS sDay := \"\"; "+strings.Repeat(" ", 27)+"sDay\n" {
		t.Errorf("the symbol view of a header with its SQL on the line is %q", view)
	}
	// A placeholder on that line is found where it stands.
	text := ":PARAMETERS sDay := \"\"; /* ü */ SELECT A FROM T WHERE D = @sDay AND L = @nNope\n"
	if got, want := dsFindings(text), []string{"datasource_undeclared_placeholder 0:72"}; !reflect.DeepEqual(got, want) {
		t.Errorf("%q: findings %v, want %v", text, got, want)
	}
	// The header is cut in front of the SQL. The body starts with the
	// place of the header on that line, so a column in it is the file's.
	header, body := SplitDataSourceHeader(text)
	if text[len(header):] != "SELECT A FROM T WHERE D = @sDay AND L = @nNope\n" || strings.Contains(header, "\n") ||
		body != strings.Repeat(" ", 32)+text[len(header):] {
		t.Errorf("header %q and body %q do not cut the text in front of its SQL", header, body)
	}
}

// A `:PARAMETERS` list with no `;` makes the data source fail to build,
// and that is the one thing to say of it. The SQL below it was read as
// part of the list and then as SSL: an error on each `@`, on `AND`, and a
// hint that the parameters were declared twice.
// [spec feature.diagnostics_pipeline/A43]
func TestDataSourceHeader_ListWithNoSemicolon(t *testing.T) {
	text := ":PARAMETERS sDay := \"\", nLab := 1\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n"
	if !IsSQLModeDataSource(text) {
		t.Errorf("%q is not read as a SQL data source", text)
	}
	if got, want := dsFindings(text), []string{"missing_semicolon 0:32"}; !reflect.DeepEqual(got, want) {
		t.Errorf("%q: findings %v, want %v", text, got, want)
	}
	// The next line may be another header statement: the data source
	// builder of the sibling project refuses `:PARAMETERS nLab := 1` above
	// `:DSN := LIMS;` ("Incorrect syntax in :PARAMETERS"), and a directive
	// with no `;` above another is not taken.
	for text, want := range map[string]string{
		":PARAMETERS nLab := 1\n:DSN := LIMS;\nSELECT A FROM T WHERE L = @nLab\n":             "missing_semicolon 0:20",
		":PARAMETERS nLab := 1\n/* c */\n:TABLENAME := T;\nSELECT A FROM T WHERE L = @nLab\n": "missing_semicolon 0:20",
		":DSN := LIMS\n:PARAMETERS nLab := 1;\nSELECT A FROM T WHERE L = @nLab\n":             "missing_semicolon 0:8",
		":TABLENAME := T\n:DSN := LIMS;\nSELECT A FROM T\n":                                   "missing_semicolon 0:14",
	} {
		if got := dsFindings(text); !reflect.DeepEqual(got, []string{want}) {
			t.Errorf("%q: findings %v, want [%s]", text, got, want)
		}
	}
	// A list over lines is one list: after a comma, before one, in an
	// open bracket, and with the keyword on a line of its own.
	for _, whole := range []string{
		":PARAMETERS sDay := \"\",\n\tnLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
		":PARAMETERS sDay := \"\"\n\t, nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
		":PARAMETERS\n\tsDay := \"\",\n\tnLab := {1,\n\t\t2};\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
		":PARAMETERS sDay := \"a\" +\n\t\"b\", nLab := Len(\n\t\"abc\");\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
	} {
		if got := dsFindings(whole); len(got) != 0 {
			t.Errorf("%q: findings %v, want none", whole, got)
		}
		if names, _, _ := DataSourceEntryParameters(whole); !reflect.DeepEqual(names, []string{"sDay", "nLab"}) {
			t.Errorf("%q: parameters %v, want [sDay nLab]", whole, names)
		}
	}
}

// A `/* ... */` comment in the parameter list is taken out before the
// list is read, a `;` in it and a line break in it included: the builder
// gives the same parameters with it as without.
// [spec feature.diagnostics_pipeline/A44]
func TestDataSourceHeader_CommentWithASemicolonInTheList(t *testing.T) {
	for _, text := range []string{
		":PARAMETERS sDay := \"\", /* old; kept\n for now */ nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
		":PARAMETERS sDay := \"\", /* old; kept */ nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
		":PARAMETERS sDay := \"\", /* a; b;\n c;\n d */\n\tnLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n",
	} {
		if !IsSQLModeDataSource(text) {
			t.Errorf("%q is not read as a SQL data source", text)
		}
		if got := dsFindings(text); len(got) != 0 {
			t.Errorf("%q: findings %v, want none", text, got)
		}
		if names, _, _ := DataSourceEntryParameters(text); !reflect.DeepEqual(names, []string{"sDay", "nLab"}) {
			t.Errorf("%q: parameters %v, want [sDay nLab]", text, names)
		}
	}
}

// Of two `:PARAMETERS` statements the builder reads the first; the second
// stays in the text it sends to the database. It declares nothing, and it
// is an error where it stands.
// [spec diag.datasource_repeated_parameters]
func TestDataSourceHeader_SecondParametersStatement(t *testing.T) {
	text := ":PARAMETERS sDay := \"\";\n:PARAMETERS nLab := 1;\nSELECT A FROM T WHERE D = @sDay AND L = @nLab\n"
	if !IsSQLModeDataSource(text) {
		t.Errorf("%q is not read as a SQL data source", text)
	}
	want := []string{"datasource_repeated_parameters 1:0", "datasource_undeclared_placeholder 2:40"}
	if got := dsFindings(text); !reflect.DeepEqual(got, want) {
		t.Errorf("%q: findings %v, want %v", text, got, want)
	}
	if names, _, _ := DataSourceEntryParameters(text); !reflect.DeepEqual(names, []string{"sDay"}) {
		t.Errorf("%q: parameters %v, want [sDay]", text, names)
	}
	// What follows a symbol reads the second statement as no declaration.
	if view, ok := DataSourceSymbolText(text); !ok || view != ":PARAMETERS sDay := \"\";\n"+strings.Repeat(" ", 22)+"\n"+strings.Repeat(" ", 27)+"sDay"+strings.Repeat(" ", 10)+"nLab\n" {
		t.Errorf("the symbol view of %q is %q", text, view)
	}
	// One statement, however it is laid out, is one.
	for _, once := range []string{
		":DSN := LIMS;\n:PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n",
		"/* :PARAMETERS sOld := \"\"; */\n:PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n",
	} {
		if got := dsFindings(once); len(got) != 0 {
			t.Errorf("%q: findings %v, want none", once, got)
		}
	}
}

// A default may name a parameter declared before it: the builder writes
// `:DEFAULT nNext, nLab + 1;`. That name is a use, and was reported as a
// second declaration.
// [spec diag.redeclare_is_noop]
func TestDataSourceHeader_DefaultNamingAnEarlierParameter(t *testing.T) {
	for _, text := range []string{
		":PARAMETERS nLab := 1, nNext := nLab + 1;\nSELECT A FROM T WHERE L = @nLab AND N = @nNext\n",
		":PARAMETERS nLab := 1, aPair := {nLab, nLab}, sText := Str(nLab);\nSELECT A FROM T WHERE L = @nLab\n",
	} {
		if got := dsFindings(text); len(got) != 0 {
			t.Errorf("%q: findings %v, want none", text, got)
		}
	}
	// A name declared twice still is.
	text := ":PARAMETERS nLab := 1, nLab := 2;\nSELECT A FROM T WHERE L = @nLab\n"
	if got, want := dsFindings(text), []string{"redeclare_is_noop 0:23"}; !reflect.DeepEqual(got, want) {
		t.Errorf("%q: findings %v, want %v", text, got, want)
	}
}

// A byte-order mark after the first is no part of a data source's header
// or of its SQL: with one or two at its start a data source is read as
// without. (The first mark of a file is taken by whoever reads the file.)
// [spec feature.diagnostics_pipeline/A46]
func TestDataSourceClassification_MarksAtTheStart(t *testing.T) {
	for _, text := range []string{
		":PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n",
		"/* orders */\n:PARAMETERS sDay := \"\";\nSELECT A FROM T WHERE D = @sDay\n",
		"/* orders;\n:DSN := LIMS;\nSELECT A FROM T\n",
		"-- orders\n:DSN := LIMS;\nSELECT A FROM T\n",
		"/* a stub */\n",
		"SELECT A FROM T\n",
		"/* an SSL note;\n",
		"/* never ended\n",
		":PARAMETERS n;\n:RETURN n + 1;\n",
	} {
		for _, marks := range []string{"\uFEFF", "\uFEFF\uFEFF", "\u00a0", "\u00a0\uFEFF", " \uFEFF"} {
			if got, want := IsSQLModeDataSource(marks+text), IsSQLModeDataSource(text); got != want {
				t.Errorf("%q after %q: read as SQL %v, without the marks %v", text, marks, got, want)
			}
			names, _, _ := DataSourceEntryParameters(text)
			if got, _, _ := DataSourceEntryParameters(marks + text); !reflect.DeepEqual(got, names) {
				t.Errorf("%q after %q: parameters %v, without the marks %v", text, marks, got, names)
			}
			if got := dsFindings(marks + text); len(got) != len(dsFindings(text)) {
				t.Errorf("%q after %q: findings %v, without the marks %v", text, marks, got, dsFindings(text))
			}
		}
	}
}

// A `--` comment after SQL on its line is a comment: an `:=` or a colon
// word in it does not make the data source an SSL one. In SSL `--` is the
// decrement, and what follows it is the end of the expression.
// [spec feature.diagnostics_pipeline/A45]
func TestDataSourceClassification_DashCommentAfterSQL(t *testing.T) {
	sql := []string{
		":PARAMETERS nLab := 1;\nSELECT A FROM T -- was x := 1\nWHERE L = @nLab\n",
		"SELECT A FROM T -- was x := 1\nWHERE L = 1\n",
		"SELECT A, -- the old :RETURN value\n B FROM T\n",
		"SELECT A FROM T WHERE N = '--' -- x := 1\n",
		"SELECT A FROM T --:= was the default\n",
	}
	for _, text := range sql {
		if !IsSQLModeDataSource(text) {
			t.Errorf("%q is not read as a SQL data source", text)
		}
		if got := dsFindings(text); len(got) != 0 {
			t.Errorf("%q: findings %v, want none", text, got)
		}
	}
	ssl := []string{
		":PARAMETERS n;\nn--; :RETURN n;\n",
		":DECLARE n;\nn := 5;\nn--;\n:RETURN n;\n",
		":PARAMETERS n;\nx := Max(n--, 1); y := x;\n:RETURN y;\n",
		":PARAMETERS n;\n:RETURN n-- + 1;\n",
		":PARAMETERS s;\ns := \"a -- b\"; :RETURN s;\n",
	}
	for _, text := range ssl {
		if IsSQLModeDataSource(text) {
			t.Errorf("%q is read as a SQL data source, and it is SSL", text)
		}
	}
}
