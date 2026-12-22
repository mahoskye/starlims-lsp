package server

import (
	"fmt"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// Completion at particular places: the start of a file, the colon of a
// receiver, the SQL of a data source (QA round before v0.36).

// completeAtMark opens marked as the document uri, without its `§`, and
// requests completion where the `§` stood: as the typed `:` (trigger
// true) or as an explicit invocation.
func completeAtMark(t *testing.T, uri, marked string, trigger bool) []protocol.CompletionItem {
	t.Helper()
	at := strings.Index(marked, "§")
	if at < 0 {
		t.Fatalf("no cursor mark in %q", marked)
	}
	text := strings.Replace(marked, "§", "", 1)
	s := NewSSLServer()
	openClientDoc(t, s, uri, text)
	params := &protocol.CompletionParams{
		TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: uri},
			Position:     positionAt(text, at),
		},
	}
	if trigger {
		colon := ":"
		params.Context = &protocol.CompletionContext{
			TriggerKind:      protocol.CompletionTriggerKindTriggerCharacter,
			TriggerCharacter: &colon,
		}
	}
	result, err := s.handleCompletion(nopContext, params)
	if err != nil {
		t.Fatalf("%q: %v", marked, err)
	}
	items, ok := result.([]protocol.CompletionItem)
	if !ok {
		t.Fatalf("%q: expected completion items, got %T", marked, result)
	}
	return items
}

// isGeneralList reports whether items are the full set: keywords,
// functions and the snippets of a script.
func isGeneralList(items []protocol.CompletionItem) bool {
	return containsCompletionLabel(items, ":DECLARE") && containsCompletionLabel(items, "SubStr") && len(items) > 300
}

// isKeywordList reports whether items are the keywords alone, each
// written over the typed colon.
func isKeywordList(items []protocol.CompletionItem) bool {
	if len(items) == 0 || !containsCompletionLabel(items, ":DECLARE") {
		return false
	}
	for _, item := range items {
		if !strings.HasPrefix(item.Label, ":") || item.TextEdit == nil {
			return false
		}
	}
	return true
}

// [spec feature.completion/A22] — the very start of a file is in front of
// its first token. A file that starts with a comment or a string answered
// nothing there: the place was taken for the inside of that token, where
// the start of the same comment on any other line is not.
func TestHandleCompletion_StartOfAFileThatStartsWithAComment(t *testing.T) {
	const script = "file:///ws/Lab/Calc.ssl"
	for _, text := range []string{
		"/* Totals per day;\nnTotal := 1;\n",
		"/* Totals per day;",
		"/* Totals 😀\r\nper day;\r\nnTotal := 1;\r\n",
		"\"abc\":Trim();\n",
		":CLASS Counter;\n:DECLARE nCount;\n",
	} {
		atStart := completeAtMark(t, script, "§"+text, false)
		if !isGeneralList(atStart) {
			t.Errorf("%q at 0:0: want the general list, got %d items", text, len(atStart))
		}
		// The same text one line down: the start of that line.
		below := completeAtMark(t, script, "\n§"+text, false)
		if got, want := sortedLabels(atStart), sortedLabels(below); strings.Join(got, ",") != strings.Join(want, ",") {
			t.Errorf("%q: 0:0 lists %d items, the start of the same text on the next line %d", text, len(got), len(want))
		}
	}
	// One place further is inside the comment, or the string.
	for _, marked := range []string{"/§* Totals per day;\nnTotal := 1;\n", "/* Totals§ per day;\n", "\"§abc\":Trim();\n"} {
		if items := completeAtMark(t, script, marked, false); len(items) != 0 {
			t.Errorf("%q: want no items inside the comment or string, got %d", marked, len(items))
		}
	}
	// The typed colon at the start of such a file: the keywords.
	if items := completeAtMark(t, script, ":§\n/* Totals per day;\n", true); !isKeywordList(items) {
		t.Errorf("a colon typed above the comment: want the keywords, got %d items", len(items))
	}
}

// [spec feature.completion/A23] — a statement runs to its `;`, so `oRow:`
// typed above `sText := "a";` reads as `oRow:sText := "a";`. Completion
// after that colon offered `sText` as a property of the object.
func TestHandleCompletion_ReceiverColonAboveAnAssignment(t *testing.T) {
	const script = "file:///ws/Lab/Calc.ssl"
	for _, trigger := range []bool{true, false} {
		for name, tc := range map[string]struct {
			marked string
			want   []string
		}{
			"nothing known of the receiver": {":DECLARE oRow, sText;\noRow:§\nsText := \"a\";\n", nil},
			"in a procedure":                {":PROCEDURE Fill;\n:DECLARE oRow, sText;\n\toRow:§\n\tsText := \"a\";\n:ENDPROC;\n", nil},
			"with CR LF":                    {":DECLARE oRow, sText;\r\noRow:§\r\nsText := \"a\";\r\n", nil},
			"a comment between":             {":DECLARE oRow, sText;\noRow:§\n/* then the text;\nsText := \"a\";\n", nil},
			"a shape from CreateUdObject":   {"oRow := CreateUdObject({{\"sName\", \"x\"}});\noRow:§\nsText := \"a\";\n", []string{"sName"}},
			"a property assigned elsewhere": {"oRow:nCount := 1;\noRow:§\nsText := \"a\";\n", []string{"nCount"}},
			"the same name assigned before": {"oRow:sText := \"b\";\noRow:§\nsText := \"a\";\n", []string{"sText"}},
			"the line finished":             {"oRow:sText := \"a\";\noRow:§", []string{"sText"}},
			"the colon of the assignment":   {"oRow:§sText := \"a\";\n", []string{"sText"}},
		} {
			items := completeAtMark(t, script, tc.marked, trigger)
			wantLabels(t, fmt.Sprintf("%s (trigger %v)", name, trigger), items, tc.want...)
		}
		// A built-in class instance keeps its members and gets no `sText`.
		items := completeAtMark(t, script, "oMail := Email{};\noMail:§\nsText := \"a\";\n", trigger)
		if !containsCompletionLabel(items, "Subject") || containsCompletionLabel(items, "sText") {
			t.Errorf("oMail: above an assignment (trigger %v): want the Email members without sText, got %v", trigger, sortedLabels(items))
		}
	}
	// The line below is a line of its own: at its start, and in the name
	// it starts with, the full set.
	for _, marked := range []string{":DECLARE oRow, sText;\noRow:\n§sText := \"a\";\n", ":DECLARE oRow, sText;\noRow:\nsTe§xt := \"a\";\n"} {
		if items := completeAtMark(t, script, marked, false); !isGeneralList(items) {
			t.Errorf("%q: want the full set, got %v", marked, len(items))
		}
	}
}

// [spec feature.completion/A24] — asked for directly after the colon of a
// receiver nothing is known of, completion answered the full set, with
// `Me:Bump(...)` items in a class method. Nothing in the full set can
// follow that colon, and one letter later the answer was no items (A21).
func TestHandleCompletion_ExplicitAfterTheColonOfAnUnknownReceiver(t *testing.T) {
	const script = "file:///ws/Lab/Calc.ssl"
	inScript := func(line string) string {
		return ":PROCEDURE Send;\n:PARAMETERS oOther, aRows;\n:DECLARE sText;\n" + line + "\n:ENDPROC;\n"
	}
	inClass := func(line string) string {
		return ":CLASS Counter;\n:DECLARE nCount;\n:PROCEDURE Bump;\n:PARAMETERS oOther, aRows;\n:DECLARE sText;\n" + line + "\n:ENDPROC;\n"
	}
	for _, wrap := range []func(string) string{inScript, inClass} {
		for _, line := range []string{
			"oOther:§",
			"\tsText := oOther:§",
			"sText := aRows[1]:§",
			"sText := Trim(sText):§",
			"sText := \"abc\":§",
			"sText := Email{}:§",
			"sText := Upper(oOther:§);",
			"sText := \"😀\" + oOther:§",
			"oOther: §",
		} {
			for _, trigger := range []bool{true, false} {
				if items := completeAtMark(t, script, wrap(line), trigger); len(items) != 0 {
					t.Errorf("%q (trigger %v): want no items, got %d (%s ...)", line, trigger, len(items), items[0].Label)
				}
			}
		}
		// A colon with a space or a line start before it can begin a
		// keyword: the keywords when typed, the full set when asked for.
		for _, line := range []string{":§", "sText := oOther\n:§", "sText := oOther :§"} {
			if items := completeAtMark(t, script, wrap(line), true); !isKeywordList(items) {
				t.Errorf("%q typed: want the keywords, got %d items", line, len(items))
			}
			if items := completeAtMark(t, script, wrap(line), false); !isGeneralList(items) {
				t.Errorf("%q asked for: want the full set, got %d items", line, len(items))
			}
		}
		// One place to the left, and on the next line, the full set.
		for _, line := range []string{"sText := oOther§:", "oOther:\n§"} {
			if items := completeAtMark(t, script, wrap(line), false); !isGeneralList(items) {
				t.Errorf("%q asked for: want the full set, got %d items", line, len(items))
			}
		}
	}
	// `Me:` and `Base:` with no member known are such receivers.
	for _, marked := range []string{
		":CLASS Empty;\nMe:§\n",
		":CLASS Child;\n:INHERIT Lab.Missing;\n:PROCEDURE Bump;\n\tBase:§\n:ENDPROC;\n",
		"Me:§\n",
	} {
		for _, trigger := range []bool{true, false} {
			if items := completeAtMark(t, script, marked, trigger); len(items) != 0 {
				t.Errorf("%q (trigger %v): want no items, got %d", marked, trigger, len(items))
			}
		}
	}
}

// [spec feature.completion/A25] [spec feature.completion/A26] — the SQL
// of a data source is not SSL. Completion there offered the keywords,
// functions and snippets of SSL, and after `@` none of the parameters the
// file declares.
func TestHandleCompletion_SQLOfADataSource(t *testing.T) {
	const ds = "file:///ws/Lab/Orders.ds"
	const header = ":DSN := LIMS;\n:PARAMETERS nLab := 1, sDay := \"\";\n"

	// In the SQL: nothing, typed or asked for.
	for _, marked := range []string{
		header + "SELECT ORDNO FROM ORDERS WHERE LAB = §",
		header + "§SELECT ORDNO FROM ORDERS",
		header + "SELECT §ORDNO FROM ORDERS",
		header + "SELECT ORDNO FROM ORDERS\nWHERE LAB = 1§\n",
		header + "SELECT ORDNO FROM ORDERS\n§\n",
		header + "SELECT ORDNO FROM ORDERS -- see §\n",
		header + "SELECT ORDNO FROM ORDERS /* see § */\n",
		header + "SELECT ORDNO FROM ORDERS WHERE DAY = 'a §'\n",
		header + "SELECT ORDNO FROM ORDERS WHERE DAY = ?§\n",
		header + "SELECT ORDNO FROM ORDERS WHERE DAY = ?sD§\n",
		header + "SELECT ORDNO FROM ORDERS WHERE DAY = Su§\n",
		header + "SELECT ORDNO FROM ORDERS O WHERE O:§\n",
		// `@` that starts no placeholder.
		header + "SELECT @@§ROWCOUNT FROM ORDERS\n",
		header + "SELECT @§@ROWCOUNT FROM ORDERS\n",
		header + "SELECT @@ROW§COUNT FROM ORDERS\n",
		header + "SELECT ORDNO FROM ORDERS WHERE DAY = '@§'\n",
		header + "SELECT ORDNO FROM ORDERS -- @§\n",
		header + "SELECT ORDNO FROM ORDERS /* @§ */\n",
		header + "SELECT ORDNO FROM ORDERS WHERE LAB = @nLab §\n",
		header + "SELECT ORDNO FROM ORDERS WHERE LAB = §@nLab\n",
		// A data source with no header declares no parameter.
		"SELECT ORDNO FROM ORDERS WHERE LAB = @§\n",
		"§SELECT ORDNO FROM ORDERS\n",
		"/* Orders of a lab */\nSELECT §ORDNO FROM ORDERS\n",
	} {
		for _, trigger := range []bool{true, false} {
			if items := completeAtMark(t, ds, marked, trigger); len(items) != 0 {
				t.Errorf("%q (trigger %v): want no items, got %d (%s ...)", marked, trigger, len(items), items[0].Label)
			}
		}
	}

	// After `@`: the parameters, written over the name that stands there.
	for _, tc := range []struct {
		marked      string
		typed, rest string // the name's text before and after the cursor
	}{
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @§", "", ""},
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @§ AND DAY = @sDay\n", "", ""},
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @nL§\n", "nL", ""},
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @nL§ab AND DAY = @sDay\n", "nL", "ab"},
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @§nLab\n", "", "nLab"},
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @nLab§\n", "nLab", ""},
		{header + "SELECT ORDNO FROM ORDERS\nWHERE LAB = (@s§)\n", "s", ""},
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB=@§", "", ""},
		// A name spelled like a SQL word is still the placeholder's name.
		{header + "SELECT ORDNO FROM ORDERS WHERE LAB = @count§\n", "count", ""},
		// CR LF, and a character outside the Basic Multilingual Plane
		// before the placeholder: the range is in UTF-16 units.
		{strings.ReplaceAll(header, "\n", "\r\n") + "SELECT ORDNO FROM ORDERS\r\nWHERE NOTE = '😀' AND LAB = @nL§\r\n", "nL", ""},
		// A comment above the header, written the SSL way and the SQL
		// way, and one inside the SQL.
		{"/* Orders of a lab;\n" + header + "SELECT ORDNO FROM ORDERS WHERE LAB = @nL§\n", "nL", ""},
		{"/* Orders of a lab */\n" + header + "SELECT ORDNO /* all */ FROM ORDERS WHERE LAB = @nL§\n", "nL", ""},
		// The SQL's own variables: the parameters are still offered.
		{header + "DECLARE @nTop INT\nSELECT ORDNO FROM ORDERS WHERE LAB = @n§\n", "n", ""},
		// The mark kept by the client.
		{"\uFEFF" + header + "SELECT ORDNO FROM ORDERS WHERE LAB = @nL§\n", "nL", ""},
	} {
		items := completeAtMark(t, ds, tc.marked, false)
		wantLabels(t, tc.marked, items, "nLab", "sDay")
		text := strings.Replace(tc.marked, "§", "", 1)
		for _, item := range items {
			edit, ok := item.TextEdit.(protocol.TextEdit)
			if !ok {
				t.Errorf("%q: %s has no text edit", tc.marked, item.Label)
				continue
			}
			want := strings.Replace(tc.marked, "@"+tc.typed+"§"+tc.rest, "@"+item.Label, 1)
			if got := applyProtocolEdits(text, []protocol.TextEdit{edit}); got != want {
				t.Errorf("%q: accepting %s gives %q, want %q", tc.marked, item.Label, got, want)
			}
			if item.Kind == nil || *item.Kind != protocol.CompletionItemKindVariable {
				t.Errorf("%q: %s must be a variable item", tc.marked, item.Label)
			}
		}
	}

	// One item per name, however it is declared twice.
	items := completeAtMark(t, ds, ":PARAMETERS nLab := 1, NLAB := 2;\nSELECT 1 FROM ORDERS WHERE LAB = @§", false)
	wantLabels(t, "a name declared twice", items, "nLab")
}

// [spec feature.completion/A26] — what is not the SQL of a SQL data
// source completes as it did: the header, the lines where a header
// statement can still be typed, a data source written in SSL, and a
// script that holds the same text.
func TestHandleCompletion_DataSourceOutsideItsSQL(t *testing.T) {
	const ds = "file:///ws/Lab/Orders.ds"
	const header = ":DSN := LIMS;\n:PARAMETERS nLab := 1, sDay := \"\";\n"
	const sql = "SELECT ORDNO FROM ORDERS WHERE LAB = @nLab\n"

	general := func(what, marked string) {
		t.Helper()
		items := completeAtMark(t, ds, marked, false)
		if !containsCompletionLabel(items, ":PARAMETERS") || !containsCompletionLabel(items, ":DSN") || !containsCompletionLabel(items, "sqlds") {
			t.Errorf("%s, asked for: want the data source's full set, got %d items", what, len(items))
		}
	}
	keywords := func(what, marked string) {
		t.Helper()
		if items := completeAtMark(t, ds, marked, true); !isKeywordList(items) {
			t.Errorf("%s, typed: want the keywords, got %d items", what, len(items))
		}
	}

	general("an empty data source", "§")
	keywords("a colon in an empty data source", ":§")
	general("a default in the header", ":DSN := LIMS;\n:PARAMETERS nLab := §1, sDay := \"\";\n"+sql)
	general("the start of the header", "§"+header+sql)
	general("a blank line between the header and the SQL", header+"§\n"+sql)
	keywords("a colon on that line", header+":§\n"+sql)
	general("a header statement being typed there", header+":TABLEN§\n"+sql)
	keywords("a colon above SQL that has no header", ":§\n"+sql)
	keywords("a colon below a comment of the SQL", header+"-- orders of a lab\n:§\n"+sql)
	general("a header with no SQL below it yet", header+"§")
	general("a header with no SQL below it yet, on a new line", header+"\n§")

	// A data source written in SSL, and the same SQL text in a script.
	ssl := ":PARAMETERS nLab := 1;\n:DECLARE aRows;\naRows := SQLExecute(\"select ORDNO from ORDERS\");\n§\n:RETURN aRows;\n"
	general("a data source written in SSL", ssl)
	if items := completeAtMark(t, "file:///ws/Lab/Orders.ssl", header+"SELECT ORDNO FROM ORDERS WHERE LAB = @§", false); !isGeneralList(items) {
		t.Errorf("the same text in a script: want the general list, got %d items", len(items))
	}
}
