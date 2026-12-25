package providers

import (
	"strings"
	"testing"
)

func dataSourceActions(text string, r Range, kind string) []CodeAction {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	return GetCodeActions(text, nil, nil, nil, GetDiagnostics(text, opts), r, CodeActionContext{Only: []string{kind}}, true)
}

func colonPlaceholders(text string) []Diagnostic {
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = true
	return diagsWithCode(GetDiagnostics(text, opts), CodeDatasourceSQLColonPlaceholder)
}

const colonHeader = ":PARAMETERS sA := \"\", nB := 0;\n"

// [spec diag.datasource_sql_colon_placeholder] The range is the marker, in
// a header's own line too, and the fix writes `@` with the name as it is.
// [spec feature.code_actions/A20]
func TestDatasourceColonPlaceholder_FindingAndFix(t *testing.T) {
	for _, c := range []struct{ text, marker, want string }{
		{colonHeader + "SELECT X FROM T WHERE Y = :sA\n", ":sA", colonHeader + "SELECT X FROM T WHERE Y = @sA\n"},
		{colonHeader + "\nSELECT X FROM T\nWHERE Y=:SA\n", ":SA", colonHeader + "\nSELECT X FROM T\nWHERE Y=@SA\n"},
		{colonHeader + "SELECT 'é😀', X FROM T WHERE Y IN (:sA)\n", ":sA", colonHeader + "SELECT 'é😀', X FROM T WHERE Y IN (@sA)\n"},
		{colonHeader + "SELECT X FROM T WHERE Y =\n  :nB\n", ":nB", colonHeader + "SELECT X FROM T WHERE Y =\n  @nB\n"},
		{colonHeader + "SELECT 'it`s', $1, name$ FROM T /* ` */ WHERE Y = :sA -- `\n", ":sA", colonHeader + "SELECT 'it`s', $1, name$ FROM T /* ` */ WHERE Y = @sA -- `\n"},
		{colonHeader + "SELECT `a\nb`, $$\n$$ FROM T WHERE Y = :sA\n", ":sA", colonHeader + "SELECT `a\nb`, $$\n$$ FROM T WHERE Y = @sA\n"},
		{colonHeader + "SELECT X FROM T WHERE Y LIKE:sA\n", ":sA", colonHeader + "SELECT X FROM T WHERE Y LIKE @sA\n"},
		{colonHeader + "SELECT X FROM T WHERE Y LIKE/* c */:sA\n", ":sA", colonHeader + "SELECT X FROM T WHERE Y LIKE/* c */@sA\n"},
		{colonHeader + "SELECT X FROM T WHERE Y = 1^:nB\n", ":nB", colonHeader + "SELECT X FROM T WHERE Y = 1^@nB\n"},
		{":PARAMETERS sA := \"\"; SELECT X FROM T WHERE Y = :sA", ":sA", ":PARAMETERS sA := \"\"; SELECT X FROM T WHERE Y = @sA"},
	} {
		found := colonPlaceholders(c.text)
		if len(found) != 1 || found[0].Severity != SeverityError {
			t.Errorf("%q: want one error, got %+v", c.text, found)
			continue
		}
		r := found[0].Range
		line := []rune(strings.Split(c.text, "\n")[r.Start.Line])
		if got := string(line[r.Start.Character:r.End.Character]); got != c.marker {
			t.Errorf("%q: range covers %q", c.text, got)
		}
		quick := dataSourceActions(c.text, r, CodeActionKindQuickFix)
		if len(quick) != 1 || !quick[0].IsPreferred || quick[0].Title != "Replace '"+c.marker+"' with '@"+c.marker[1:]+"'" {
			t.Errorf("%q: want the one preferred fix, got %+v", c.text, quick)
			continue
		}
		if got := applyProviderEdits(t, c.text, quick[0].Edits); got != c.want {
			t.Errorf("%q: got %q", c.text, got)
		}
		opts := DefaultDiagnosticOptions()
		opts.IsDataSourceFile = true
		if left := codeList(GetDiagnostics(c.want, opts)); left != "" {
			t.Errorf("%q: the fixed text has %s", c.want, left)
		}
	}
}

// [spec diag.datasource_sql_colon_placeholder] Each keyword a value follows.
func TestDatasourceColonPlaceholder_GluedToAKeyword(t *testing.T) {
	body := "SELECT:sA, CASE WHEN:nB = 1 THEN:sA ELSE:sA END FROM T JOIN U ON:sA = Y WHERE:sA = X AND:sA = Y OR:sA = Z AND NOT:sA = W AND V BETWEEN:nB AND:nB AND Y IN:sA GROUP BY:sA HAVING:sA = X\n"
	if got := colonPlaceholders(colonHeader + body); len(got) != strings.Count(body, ":") {
		t.Errorf("got %d of %d: %+v", len(got), strings.Count(body, ":"), got)
	}
}

// [spec feature.code_actions/A20] Fix All mends the header and the SQL.
func TestDatasourceColonPlaceholder_FixAll(t *testing.T) {
	text := ":parameters sA := \"\", nB := 0;\nSELECT X FROM T WHERE Y = :sA AND Z = :nB\n"
	want := ":PARAMETERS sA := \"\", nB := 0;\nSELECT X FROM T WHERE Y = @sA AND Z = @nB\n"
	all := dataSourceActions(text, Range{}, CodeActionKindSourceFixAll)
	if len(all) != 1 || len(all[0].Diagnostics) != 3 {
		t.Fatalf("got %+v", all)
	}
	if got := applyProviderEdits(t, text, all[0].Edits); got != want {
		t.Errorf("got %q", got)
	}
	if got := dataSourceActions(text, Range{Start: Position{Line: 1}, End: Position{Line: 1, Character: 6}}, CodeActionKindQuickFix); len(got) != 0 {
		t.Errorf("outside the range: got %+v", got)
	}
}

// [spec diag.datasource_sql_colon_placeholder] What only looks like one.
func TestDatasourceColonPlaceholder_Silent(t *testing.T) {
	for _, body := range []string{
		"SELECT X FROM T WHERE Y = @sA\n",
		"SELECT X FROM T WHERE Y = :sOther\n",
		"SELECT X::sA, 12:sA, doc:sA, (X)::sA FROM T\n",
		"SELECT ':sA', \":sA\", [:sA] FROM T -- :sA\n/* :sA */\n",
		"SELECT X FROM T WHERE Y = :sA.id\n",
		"SELECT X FROM T WHERE Y = : sA\n",
		"SELECT X FROM T WHERE Y = :sA$x OR Y = :sA#\n",
		"SELECT JSON_OBJECT('k' :sA, KEY(X) :nB) FROM T\n",
		"SELECT JSON_OBJECT('k'/* c */:sA) FROM T\n",
		// A path into a column whose name is a keyword of some database.
		"SELECT DATE:sA, TOP:sA, LEVEL:sA, D.like:sA, D:in:sA, NULL:sA FROM T\n",
		"SELECT `a like:sA` FROM T\n",
		"SELECT `a :sA`, $$ :sA $$, $q$ :sA $$ :nB $q$, E'it\\' :sA' FROM T\n",
		"SELECT X FROM T\n:DSN := :sA;\n",
	} {
		if got := colonPlaceholders(colonHeader + body); len(got) != 0 {
			t.Errorf("%q: got %+v", body, got)
		}
	}
	for _, text := range []string{
		"SELECT X FROM T WHERE Y = :sA\n",
		":PARAMETERS sA := \"\";\n:DECLARE aR;\naR := SQLExecute(\"SELECT X FROM T WHERE Y = :sA\");\n:RETURN aR;\n",
	} {
		if got := colonPlaceholders(text); len(got) != 0 {
			t.Errorf("%q: got %+v", text, got)
		}
	}
}
