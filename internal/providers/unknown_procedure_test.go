package providers

import (
	"reflect"
	"strings"
	"testing"
)

func placesOf(text, code string, opts DiagnosticOptions) []string {
	var out []string
	for _, d := range GetDiagnostics(text, opts) {
		if d.Code == code {
			out = append(out, itoa(d.Range.Start.Line)+":"+itoa(d.Range.Start.Character)+"-"+itoa(d.Range.End.Character))
		}
	}
	return out
}

// `Me:Name()` names a method of the class; where a class that inherits and
// includes nothing has none of the name, it does not compile (the SSL
// runner built from the compiler's source: "Invalid method"). A class
// that reaches other files is not this rule's: what a workspace holds of
// them is a warning (diag.unknown_procedure).
// [spec diag.unknown_method] [spec diag.unknown_procedure]
func TestUnknownMethod_MeAndBase(t *testing.T) {
	const class = ":CLASS DueRule;\n:DECLARE nDays;\n\n:PROCEDURE Check;\n:PARAMETERS nA;\n:RETURN Me:Double(nA) + Me:Tripel(nA);\n:ENDPROC;\n\n:PROCEDURE Double;\n:PARAMETERS nA;\n:RETURN nA * 2;\n:ENDPROC;\n"
	if got, want := placesOf(class, CodeUnknownMethod, DiagnosticOptions{}), []string{"5:27-33"}; !reflect.DeepEqual(got, want) {
		t.Errorf("a class that is whole by itself: %v, want %v", got, want)
	}
	found := GetDiagnostics(class, DiagnosticOptions{})
	for _, d := range found {
		if d.Code == CodeUnknownMethod && (d.Severity != SeverityError || d.Message != "No method 'Tripel' in this class - a class that calls 'Me:Tripel()' does not compile") {
			t.Errorf("finding: %+v", d)
		}
	}

	// White space at the colon is the same call (feature.call_graph A24).
	for _, call := range []string{"Me: Tripel(nA)", "Me :Tripel(nA)", "Me:\n\tTripel(nA)", "Me\n\t:Tripel(nA)"} {
		text := strings.Replace(class, "Me:Tripel(nA)", call, 1)
		if got := placesOf(text, CodeUnknownMethod, DiagnosticOptions{}); len(got) != 1 {
			t.Errorf("%q: %v, want one finding", call, got)
		}
	}

	silent := map[string]string{
		"a method of the class in another case": ":CLASS A;\n:PROCEDURE Go;\n:RETURN Me:DOUBLE(1);\n:ENDPROC;\n:PROCEDURE Double;\n:PARAMETERS n;\n:RETURN n;\n:ENDPROC;\n",
		"a method every object has":             ":CLASS A;\n:PROCEDURE Go;\n\tMe:AddProperty(\"nLate\");\n:RETURN Me:IsMethod(\"Go\") .AND. Me:IsProperty(\"nLate\");\n:ENDPROC;\n",
		"the constructor":                       ":CLASS A;\n:PROCEDURE Go;\n\tMe:Constructor();\n:ENDPROC;\n",
		"a field read and written":              ":CLASS A;\n:DECLARE nDays;\n:PROCEDURE Go;\n\tMe:nDays := 1;\n\tMe:nNew := 2;\n:RETURN Me:nDays + Me:nNew;\n:ENDPROC;\n",
		"a class that inherits, read alone":     ":CLASS A;\n:INHERIT Rules.Base;\n:PROCEDURE Go;\n:RETURN Me:Days(1) + Base:Days(1);\n:ENDPROC;\n",
		"a class that includes, read alone":     ":CLASS A;\n:INCLUDE Rules.Shared;\n:PROCEDURE Go;\n:RETURN Me:Days(1);\n:ENDPROC;\n",
		"Base in a class with no parent":        ":CLASS A;\n:PROCEDURE Go;\n:RETURN Base:Days(1);\n:ENDPROC;\n",
		"a script, where Me is no class":        ":PROCEDURE Go;\n:RETURN Me:Days(1);\n:ENDPROC;\n",
		"a method of another object":            ":CLASS A;\n:PROCEDURE Go;\n:PARAMETERS oOther;\n:RETURN oOther:Days(1) + Me:oPart:Days(1);\n:ENDPROC;\n",
		"a call inside a code block":            ":CLASS A;\n:PROCEDURE Go;\n:PARAMETERS a;\n:RETURN AEval(a, {|x| Me:Nope(x)});\n:ENDPROC;\n",
		"a half-typed call":                     ":CLASS A;\n:PROCEDURE Go;\n\tMe:Nop\n:ENDPROC;\n",
	}
	for name, text := range silent {
		if got := placesOf(text, CodeUnknownMethod, DiagnosticOptions{}); len(got) != 0 {
			t.Errorf("%s: %v, want none", name, got)
		}
	}

	// With what the workspace read of the parents and the includes, the
	// same calls are the workspace rule's, and a warning.
	const child = ":CLASS A;\n:INHERIT Rules.Base;\n:INCLUDE Rules.Shared;\n:PROCEDURE Go;\n:RETURN Me:Days(1) + Base:Days(1) + Me:Helper() + Base:Helper() + Me:Nope() + Base:Go();\n:ENDPROC;\n"
	reached := &ReachedProcedures{Inherited: []string{"days"}, Included: []string{"Helper"}, Complete: true}
	opts := DiagnosticOptions{ReachedProcedures: reached}
	if got := placesOf(child, CodeUnknownMethod, opts); len(got) != 0 {
		t.Errorf("a class with parents, as an error: %v, want none", got)
	}
	if got, want := placesOf(child, CodeUnknownProcedure, opts), []string{"4:55-61", "4:69-73", "4:83-85"}; !reflect.DeepEqual(got, want) {
		t.Errorf("with the parents read: %v, want %v", got, want)
	}
	for _, d := range GetDiagnostics(child, opts) {
		if d.Code == CodeUnknownProcedure && d.Severity != SeverityWarning {
			t.Errorf("severity of %+v, want a warning", d)
		}
	}
	reached.Complete = false
	if got := placesOf(child, CodeUnknownProcedure, opts); len(got) != 0 {
		t.Errorf("with a parent that was not read: %v, want none", got)
	}
}

// What only a workspace shows: a one-part DoProc in a script nothing
// includes, a dotted target whose script has no such procedure, and a
// method an object's class does not have. Without a workspace the rule
// says nothing.
// [spec diag.unknown_procedure]
func TestUnknownProcedure_FromTheWorkspace(t *testing.T) {
	const script = ":DECLARE n, oRule;\nn := DoProc(\"AddUp\", {1}) + DoProc(\"Addup\", {1}) + DoProc(\"AddUpp\", {1});\nn := ExecFunction(\"Orders.Helpers.Total\", {1}) + ExecFunction(\"Orders.Helpers.Totl\", {1}) + DoProc(\"Orders.Helpers.Totl\", {1});\noRule := CreateUdObject(\"Rules.DueRule\");\nn := oRule:Check(1) + oRule:Chek(1) + oRule:IsMethod(\"Chek\");\n:RETURN n;\n\n:PROCEDURE AddUp;\n:PARAMETERS nA;\n:RETURN nA + 1;\n:ENDPROC;\n"
	if got := placesOf(script, CodeUnknownProcedure, DiagnosticOptions{}); len(got) != 0 {
		t.Errorf("without a workspace: %v, want none", got)
	}
	calls := WorkspaceCalls{Standalone: true, MissingProcedures: []string{"Orders.Helpers.Totl"}, MissingMethods: []string{"Rules.DueRule:Chek"}}
	want := []string{"1:59-65", "2:63-82", "2:100-119", "4:28-32"}
	if got := placesOf(script, CodeUnknownProcedure, DiagnosticOptions{WorkspaceCalls: calls}); !reflect.DeepEqual(got, want) {
		t.Errorf("with the workspace: %v, want %v", got, want)
	}
	for _, d := range GetDiagnostics(script, DiagnosticOptions{WorkspaceCalls: calls}) {
		if d.Code == CodeUnknownProcedure && d.Severity != SeverityWarning {
			t.Errorf("severity of %+v, want a warning", d)
		}
	}

	// A script that another one includes may call that script's procedures.
	calls.Standalone = false
	if got, want := placesOf(script, CodeUnknownProcedure, DiagnosticOptions{WorkspaceCalls: calls}), want[1:]; !reflect.DeepEqual(got, want) {
		t.Errorf("a script named by an include: %v, want %v", got, want)
	}

	// A script that includes: its one-part calls are judged only with
	// what the includes bring, all of it read.
	const includer = ":INCLUDE Orders.Shared;\n:RETURN DoProc(\"Shared\", {}) + DoProc(\"Nope\", {});\n"
	standalone := WorkspaceCalls{Standalone: true}
	if got := placesOf(includer, CodeUnknownProcedure, DiagnosticOptions{WorkspaceCalls: standalone}); len(got) != 0 {
		t.Errorf("includes not read: %v, want none", got)
	}
	opts := DiagnosticOptions{WorkspaceCalls: standalone, ReachedProcedures: &ReachedProcedures{Included: []string{"shared"}, Complete: true}}
	if got, want := placesOf(includer, CodeUnknownProcedure, opts), []string{"1:39-43"}; !reflect.DeepEqual(got, want) {
		t.Errorf("includes read: %v, want %v", got, want)
	}

	// In a class a one-part DoProc is doproc_in_class's alone.
	const class = ":CLASS A;\n:PROCEDURE Go;\n:RETURN DoProc(\"Nope\", {});\n:ENDPROC;\n"
	if got := placesOf(class, CodeUnknownProcedure, DiagnosticOptions{WorkspaceCalls: standalone}); len(got) != 0 {
		t.Errorf("a one-part DoProc in a class: %v, want none", got)
	}
	// A one-part ExecFunction and a target that is not one literal are not judged.
	const other = ":DECLARE s;\ns := \"Nope\";\n:RETURN ExecFunction(\"Nope\", {}) + DoProc(s, {}) + DoProc(\"No\" + \"pe\", {});\n"
	if got := placesOf(other, CodeUnknownProcedure, DiagnosticOptions{WorkspaceCalls: standalone}); len(got) != 0 {
		t.Errorf("targets that are not judged: %v, want none", got)
	}
}
