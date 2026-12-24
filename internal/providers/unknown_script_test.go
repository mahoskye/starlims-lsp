package providers

import "testing"

// [spec diag.unknown_script] Off by default; the message names the part
// that is not there, each call is reported at its target.
func TestUnknownScript_MessagesAndTheSwitch(t *testing.T) {
	text := ":DECLARE n;\nn := ExecFunction(\"Orderz.Helpers.Total\");\nn := DoProc(\"orders.Helperz\");\nn := ExecFunction(\"Orders.Helpers.Total\");\n"
	opts := DefaultDiagnosticOptions()
	opts.WorkspaceCalls.MissingScripts = []MissingScript{
		{Target: "Orderz.Helpers.Total", Category: "Orderz"},
		{Target: "orders.Helperz", Category: "orders", Script: "Helperz"},
	}
	for _, d := range GetDiagnostics(text, opts) {
		if d.Code == CodeUnknownScript {
			t.Errorf("off by default, got %+v", d)
		}
	}
	opts.CheckUnknownScripts = true
	var got []Diagnostic
	for _, d := range GetDiagnostics(text, opts) {
		if d.Code == CodeUnknownScript {
			got = append(got, d)
		}
	}
	if len(got) != 2 || got[0].Severity != SeverityWarning ||
		got[0].Range != (Range{Start: Position{Line: 1, Character: 19}, End: Position{Line: 1, Character: 39}}) || got[1].Range.Start.Line != 2 {
		t.Fatalf("got %+v", got)
	}
	for i, want := range []string{
		"No category 'Orderz' in this workspace - 'Orderz.Helpers.Total' names no script there",
		"No script 'Helperz' in the category 'orders' of this workspace - 'orders.Helperz' names nothing there",
	} {
		if got[i].Message != want {
			t.Errorf("got %q, want %q", got[i].Message, want)
		}
	}
}
