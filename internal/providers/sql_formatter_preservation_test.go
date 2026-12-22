package providers

import (
	"strings"
	"testing"

	"starlims-lsp/internal/lexer"
)

// sqlDetecting is the default options with ssl.format.sql.detectSQLStrings
// on: a string is read for SQL wherever it stands, not only where a SQL
// function takes it. A test of the SQL engine or of the guard that tells a
// message from a query asks for it by name, since by default a string in a
// variable is never read and such a test would pass without testing.
func sqlDetecting() FormattingOptions {
	opts := DefaultFormattingOptions()
	opts.SQL.DetectSQLStrings = true
	return opts
}

// formatOnce formats an SSL document and fails when a second pass changes
// the result.
func formatOnce(t *testing.T, input string, opts FormattingOptions) string {
	t.Helper()
	run := func(text string) string {
		if edits := FormatDocument(text, opts); len(edits) > 0 {
			return edits[0].NewText
		}
		return text
	}
	out := run(input)
	if again := run(out); again != out {
		t.Errorf("not idempotent for %q:\nfirst:\n%s\nsecond:\n%s", input, out, again)
	}
	return out
}

func stringTexts(text string) []string {
	var out []string
	for _, tok := range lexer.NewLexer(text).Tokenize() {
		if tok.Type == lexer.TokenString {
			out = append(out, tok.Text[1:len(tok.Text)-1])
		}
	}
	return out
}

// Layout moves line breaks and spaces between tokens; it never joins or
// splits a name, a literal or an operator (fmt.sql_in_strings).
func TestSQLFormatting_PreservesTokens(t *testing.T) {
	statements := map[string]string{
		"temp tables":         "SELECT x.a FROM t x INNER JOIN #tmp y ON y.a = x.a INNER JOIN ##all z ON z.a = x.a",
		"variables":           "SELECT @x, @@ROWCOUNT FROM t WHERE a = @y",
		"exec arguments":      "EXEC p @a = 1, @b = 2",
		"names with # and $":  "SELECT emp# e, v$x, $to_char(a), a $+ b FROM t",
		"template markers":    "SELECT a FROM ($inner$) d WHERE d.n >= $from$ AND d.n <= $to$",
		"bracketed names":     "SELECT a FROM [dbo].[Order Lines] WHERE [Order-Date] = 1 AND [first  name] = 2 AND [a]]b] = 3",
		"named arguments":     "SELECT f(a => 1, b=>2) FROM t",
		"json operators":      "SELECT j->'a', j->>'b' FROM t",
		"compound operators":  "UPDATE t SET z = 0, a += 1, b -= 2, c *= 3 WHERE d !< 4 AND e !> 5 AND f ** 2 = 4",
		"assignment":          "SELECT @n:=1, ?:=2, a:=b, c^=2 FROM t",
		"legacy outer join":   "SELECT a.x FROM a, b WHERE a.x *= b.x",
		"number forms":        "SELECT 0x1F, 1.5f, 10d, 1.5e10, .5, a.b FROM t WHERE c = 1AND d = 2",
		"prefixed literals":   "SELECT X'1F', B'01', N'x', E'a' FROM t",
		"nested comment":      "SELECT a /* p /* q */ r */ FROM t",
		"database link":       "SELECT a FROM orders@remote WHERE b = 1",
		"unspaced arithmetic": "SELECT a-1, b*-1, c/2 FROM t",
		"array subscript":     "SELECT a[1], b[2] FROM t",
	}
	for name, sql := range statements {
		t.Run(name, func(t *testing.T) {
			// A line break makes every one a candidate for reflow.
			input := "sSQL := \"" + strings.Replace(sql, " ", "\n", 1) + "\";\n"
			out := formatOnce(t, input, sqlDetecting())
			before, after := stringTexts(input), stringTexts(out)
			if len(after) != 1 {
				t.Fatalf("string count changed:\n%s", out)
			}
			if after[0] == before[0] {
				t.Fatalf("the SQL was not formatted, so nothing was tested:\n%s", out)
			}
			if change := sqlReadingChange(before[0], after[0]); change != "" {
				t.Errorf("%s\n%s", change, out)
			}
		})
	}
}

// The check above must be able to fail.
func TestSQLReadingChange(t *testing.T) {
	for _, c := range []struct {
		before, after string
		same          bool
	}{
		{"select a,b from t", "SELECT a, b\nFROM t", true},
		{"a = 1AND b", "a = 1 AND b", true},
		{"JOIN #tmp", "JOIN#tmp", false},
		{"f(a=>1)", "f(a = > 1)", false},
		{"0x1F", "0 x1F", false},
		{"[a-b]", "[a - b]", false},
		{"'a b'", "'a  b'", false},
		{"a", "a b", false},
	} {
		if got := sqlReadingChange(c.before, c.after) == ""; got != c.same {
			t.Errorf("sqlReadingChange(%q, %q): same = %v, want %v", c.before, c.after, got, c.same)
		}
	}
}

// Keyword casing applies to keywords, not to names spelled like one.
func TestSQLFormatting_NamesKeepCasing(t *testing.T) {
	out := formatOnce(t, "sSQL := \"select a as Level, t.Key, doc.modify('x'), cast(b as date), s.nextval\nfrom t\";\n", sqlDetecting())
	for _, want := range []string{"AS Level,", "t.Key,", "doc.modify('x')", "CAST(b AS DATE)", "s.NEXTVAL"} {
		if !strings.Contains(out, want) {
			t.Errorf("want %q in:\n%s", want, out)
		}
	}
}

// Text joined onto a string at run time continues its last word, so the
// closing quote stays on it.
func TestSQLFormatting_ConcatenatedFragmentEnds(t *testing.T) {
	for name, c := range map[string]struct{ input, want string }{
		"name":            {"s := \"SELECT a\nFROM log_\" + sYear + \"_old\";\n", "FROM log_\" + sYear + \"_old\";"},
		"placeholder":     {"s := \"SELECT a\nFROM t WHERE b IN (?\" + sVar + \"?)\";\n", "IN (?\" + sVar + \"?)\";"},
		"trimming minus":  {"s := \"SELECT a\nFROM log_  \" - sYear;\n", "FROM log_\" - sYear;"},
		"next line":       {"s := \"SELECT a\nFROM log_\"\n\t+ sYear;\n", "FROM log_\""},
		"later statement": {"s := \"SELECT a\nFROM log_\";\ns += sYear;\n", "FROM log_\";"},
		"author's space":  {"s := \"SELECT a\nFROM t \" + sWhere;\n", "FROM t\n\" + sWhere;"},
		// A `--` comment hides what is joined after it; a line break
		// would end it and run that text (the SSL runner: 4, then 0).
		"line comment":    {"s := \"SELECT a\nFROM t -- all \" + sWhere;\n", "-- all \" + sWhere;"},
		"whole statement": {"s := \"SELECT a\nFROM t\";\n", "FROM t\n\";"},
	} {
		t.Run(name, func(t *testing.T) {
			if out := formatOnce(t, c.input, sqlDetecting()); !strings.Contains(out, c.want) {
				t.Errorf("want %q in:\n%s", c.want, out)
			}
		})
	}
}

func TestSQLFormatting_ProseIsNotSQL(t *testing.T) {
	for _, text := range []string{
		"Delete from cart?\n  Yes   or   no",
		"Select item.\n  - first   thing",
		"SELECT ?v\nWHERE {?v   <",
	} {
		input := "s := \"" + text + "\";\n"
		if out := formatOnce(t, input, sqlDetecting()); out != input {
			t.Errorf("changed %q to %q", input, out)
		}
	}
}

func TestCodeBlock_SignsStayApart(t *testing.T) {
	opts := DefaultFormattingOptions()
	opts.OperatorSpacing = false
	for _, input := range []string{"f := {|a, b| a - -b};\n", "f := {|a, b| a + +b};\n", "f := {|a| - -a};\n"} {
		out := formatOnce(t, input, opts)
		if strings.Contains(out, "--") || strings.Contains(out, "++") {
			t.Errorf("%q became %q", input, out)
		}
	}
}

// [spec feature.sql_in_strings] — a like-named method of an object is the
// object's own (D10): its string argument is text, and formatting leaves
// it as written (the SSL runner: Len of it 83 before, 107 once laid out).
// Detection, asked for, lays out a statement wherever it is passed.
func TestSQLFormatting_AMethodNamedLikeASQLFunction(t *testing.T) {
	const sql = `"select name, type from sqlite_master where type = 'table' and name = 'x' order by 1"`
	for _, call := range []string{"oLog:SQLExecute(", "Me:SQLExecute(", "o:LSearch(", "Me:RunSQL(", "o:a:GetDataSet(", "oLog : SQLExecute("} {
		input := ":DECLARE n;\nn := " + call + sql + ");\n"
		if out := formatOnce(t, input, DefaultFormattingOptions()); !strings.Contains(out, sql) {
			t.Errorf("%s: the string changed:\n%s", call, out)
		}
	}
	if out := formatOnce(t, ":DECLARE n;\nn := SQLExecute("+sql+");\n", DefaultFormattingOptions()); strings.Contains(out, sql) {
		t.Errorf("the built-in's query was not laid out:\n%s", out)
	}
}

// [spec feature.sql_in_strings] — A21 keeps a variable's string when a name
// built from pieces may be the variable's (the SSL runner: GetByName gives
// the text as written before, laid out after).
func TestSQLFormatting_AVariableNamedByPieces(t *testing.T) {
	const sql = `"select name, type from sqlite_master where type = 'table' and name = 'x' order by 1"`
	for _, read := range []string{`GetByName("s" + "SQL")`, `ExecUdf("s" + "SQL")`, `GetByName("sS" + "QL")`} {
		input := ":PROCEDURE Main;\n:DECLARE sSQL;\nsSQL := " + sql + ";\nSQLExecute(sSQL);\n:RETURN " + read + ";\n:ENDPROC;\n"
		if out := formatOnce(t, input, DefaultFormattingOptions()); !strings.Contains(out, sql) {
			t.Errorf("%s: the string changed:\n%s", read, out)
		}
	}
	input := ":PROCEDURE Main;\n:DECLARE sSQL;\nsSQL := " + sql + ";\n:RETURN SQLExecute(sSQL);\n:ENDPROC;\n"
	if out := formatOnce(t, input, DefaultFormattingOptions()); strings.Contains(out, sql) {
		t.Errorf("a variable only queried was not laid out:\n%s", out)
	}
}
