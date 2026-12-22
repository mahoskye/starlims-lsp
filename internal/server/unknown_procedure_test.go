package server

import (
	"os"
	"path/filepath"
	"strings"
	"testing"
	"time"
)

// The workspace's part of the two rules that report a call to something
// that is not there: what a class inherits and a script includes is read
// from the other files, a script that is included is left alone, and the
// reports follow the other files as they change.
// [spec diag.unknown_method] [spec diag.unknown_procedure]
// [spec feature.diagnostics_pipeline/A49]
func TestUnknownCalls_AcrossTheWorkspace(t *testing.T) {
	old := refreshDelay
	refreshDelay = 10 * time.Millisecond
	t.Cleanup(func() { refreshDelay = old })

	root := t.TempDir()
	rules := filepath.Join(root, "Server Scripts", "Rules")
	if err := os.MkdirAll(rules, 0o755); err != nil {
		t.Fatal(err)
	}
	write := func(name, text string) string {
		writeTestFile(t, rules, name, text)
		return pathToURI(filepath.Join(rules, name))
	}
	base := write("BaseRule.srvscr", ":CLASS BaseRule;\n:INCLUDE Rules.Shared;\n:PROCEDURE Days;\n:PARAMETERS nExtra;\n:RETURN nExtra;\n:ENDPROC;\n")
	write("Shared.srvscr", ":PROCEDURE Rounded;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;\n")
	write("Helpers.srvscr", ":PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;\n")
	write("Library.srvscr", ":PROCEDURE FromLibrary;\n:RETURN DoProc(\"OfTheIncluder\", {});\n:ENDPROC;\n")
	write("UsesLibrary.srvscr", ":INCLUDE Rules.Library;\n:RETURN DoProc(\"FromLibrary\", {});\n\n:PROCEDURE OfTheIncluder;\n:RETURN 1;\n:ENDPROC;\n")
	due := write("DueRule.srvscr", ":CLASS DueRule;\n:INHERIT Rules.BaseRule;\n\n:PROCEDURE Check;\n:RETURN Me:Days(1) + Base:Days(1) + Me:Rounded(2) + Me:Nope(3) + Base:Check();\n:ENDPROC;\n")
	use := write("Use.srvscr", ":DECLARE oRule, n;\noRule := CreateUdObject(\"Rules.DueRule\");\nn := oRule:Check() + oRule:Days(1) + oRule:Chek() + oRule:IsMethod(\"x\");\nn := ExecFunction(\"Rules.Helpers.Total\", {1}) + ExecFunction(\"Rules.Helpers.Totl\", {1}) + ExecFunction(\"Rules.Gone.Total\", {1}) + ExecFunction(\"Helpers.Totl\", {1});\nn := DoProc(\"Local\", {}) + DoProc(\"Lokal\", {});\n:RETURN n;\n\n:PROCEDURE Local;\n:RETURN 1;\n:ENDPROC;\n")
	library := pathToURI(filepath.Join(rules, "Library.srvscr"))
	includer := pathToURI(filepath.Join(rules, "UsesLibrary.srvscr"))

	c := newTestClient(t)
	c.start(root, nil)
	open := func(uri string) {
		text, _ := readSource(uriToPath(uri))
		c.open(uri, text)
	}
	codes := func(uri string) string {
		var out []string
		for _, code := range strings.Split(c.lastCodes(uri), ",") {
			if strings.HasPrefix(code, "unknown_") {
				out = append(out, code)
			}
		}
		return strings.Join(out, " ")
	}

	// A class: the methods of its parent and of the script the parent
	// includes are there, Nope and Base:Check are not. What is read from
	// other files is a warning, not the error of a class that is whole
	// by itself.
	open(due)
	c.eventually("the class's two missing methods", func() bool { return codes(due) == "unknown_procedure unknown_procedure" })

	// A script: a method the class lacks, a procedure its script lacks,
	// and a one-part name with no procedure. The script that is not in
	// the workspace and the two-part target are not judged.
	open(use)
	c.eventually("the script's three calls", func() bool {
		return codes(use) == "unknown_procedure unknown_procedure unknown_procedure"
	})

	// A script that another includes may call the includer's procedure;
	// the includer has what its include brings.
	open(library)
	open(includer)
	if got := codes(library) + codes(includer); got != "" {
		t.Errorf("an included script and its includer: %q, want none", got)
	}

	// The parent gains the method on disk: the reports follow the
	// workspace (feature.diagnostics_pipeline A35).
	write("BaseRule.srvscr", ":CLASS BaseRule;\n:INCLUDE Rules.Shared;\n:PROCEDURE Days;\n:PARAMETERS nExtra;\n:RETURN nExtra;\n:ENDPROC;\n:PROCEDURE Nope;\n:ENDPROC;\n:PROCEDURE Chek;\n:ENDPROC;\n")
	c.fileEvent(base, 2)
	c.eventually("one missing method left in the class", func() bool { return codes(due) == "unknown_procedure" })
	c.eventually("the method call in the script to be withdrawn", func() bool {
		return codes(use) == "unknown_procedure unknown_procedure"
	})

	// A file changed in the editor and not saved: the open documents
	// follow the buffer, as definition does (feature.diagnostics_pipeline
	// A49). The helpers gain Totl, then lose it again.
	helpers := pathToURI(filepath.Join(rules, "Helpers.srvscr"))
	open(helpers)
	edit := func(version int, text string) {
		c.send("textDocument/didChange", map[string]any{
			"textDocument":   map[string]any{"uri": helpers, "version": version},
			"contentChanges": []any{map[string]any{"text": text}},
		})
	}
	edit(2, ":PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;\n:PROCEDURE Totl;\n:ENDPROC;\n")
	c.eventually("the call to the procedure typed in to be withdrawn", func() bool { return codes(use) == "unknown_procedure" })
	edit(3, ":PROCEDURE Total;\n:PARAMETERS nA;\n:RETURN nA;\n:ENDPROC;\n")
	c.eventually("the call to be reported again", func() bool { return codes(use) == "unknown_procedure unknown_procedure" })

	// A parent that cannot be read makes the class's answer unknown.
	write("BaseRule.srvscr", ":CLASS BaseRule;\n:INHERIT Rules.NotHere;\n:PROCEDURE Days;\n:ENDPROC;\n")
	c.fileEvent(base, 2)
	c.eventually("nothing said of a class whose ancestors are not all there", func() bool { return codes(due) == "" })
	c.eventually("nothing said of a method of that class", func() bool { return codes(use) == "unknown_procedure unknown_procedure" })
}

// A class or an include that the workspace holds only under another
// category is not the one the target names: the index finds it by its
// name alone, for navigation, and the rule must not take its word for
// what the real one has.
// [spec diag.unknown_procedure]
func TestUnknownCalls_AFileOfTheNameElsewhereIsNotTheTarget(t *testing.T) {
	root := t.TempDir()
	write := func(category, name, text string) string {
		dir := filepath.Join(root, "Server Scripts", category)
		if err := os.MkdirAll(dir, 0o755); err != nil {
			t.Fatal(err)
		}
		writeTestFile(t, dir, name, text)
		return pathToURI(filepath.Join(dir, name))
	}
	write("Other", "BaseRule.srvscr", ":CLASS BaseRule;\n:PROCEDURE Days;\n:ENDPROC;\n")
	write("Other", "Shared.srvscr", ":PROCEDURE Rounded;\n:ENDPROC;\n")
	write("Other", "Maker.srvscr", ":CLASS Maker;\n:PROCEDURE Make;\n:ENDPROC;\n")
	// Rules.BaseRule, Rules.Shared and Rules.Maker are not in the workspace.
	due := write("Rules", "DueRule.srvscr", ":CLASS DueRule;\n:INHERIT Rules.BaseRule;\n:PROCEDURE Check;\n:RETURN Me:Nope(1) + Base:Nope(1);\n:ENDPROC;\n")
	inc := write("Rules", "Includer.srvscr", ":INCLUDE Rules.Shared;\n:RETURN DoProc(\"Nope\", {});\n")
	use := write("Rules", "Use.srvscr", ":DECLARE o;\no := CreateUdObject(\"Rules.Maker\");\n:RETURN o:Nope();\n")
	// A bare name has no category to hold it to.
	bare := write("Rules", "Bare.srvscr", ":CLASS Bare;\n:INHERIT BaseRule;\n:PROCEDURE Check;\n:RETURN Me:Nope(1);\n:ENDPROC;\n")
	// The same shapes with the target where it says it is are reported.
	write("Here", "TopRule.srvscr", ":CLASS TopRule;\n:PROCEDURE Days;\n:ENDPROC;\n")
	here := write("Here", "LowRule.srvscr", ":CLASS LowRule;\n:INHERIT Here.TopRule;\n:PROCEDURE Check;\n:RETURN Me:Nope(1);\n:ENDPROC;\n")

	// A document outside the workspace folders is read by itself.
	outside := filepath.Join(t.TempDir(), "Server Scripts", "Here")
	if err := os.MkdirAll(outside, 0o755); err != nil {
		t.Fatal(err)
	}
	writeTestFile(t, outside, "FarRule.srvscr", ":CLASS FarRule;\n:INHERIT Here.TopRule;\n:PROCEDURE Check;\n:RETURN Me:Nope(1);\n:ENDPROC;\n")
	far := pathToURI(filepath.Join(outside, "FarRule.srvscr"))

	c := newTestClient(t)
	c.start(root, nil)
	for uri, want := range map[string]string{due: "", inc: "", use: "", bare: "", far: "", here: "unknown_procedure"} {
		text, _ := readSource(uriToPath(uri))
		c.open(uri, text)
		var got []string
		for _, code := range strings.Split(c.lastCodes(uri), ",") {
			if strings.HasPrefix(code, "unknown_") {
				got = append(got, code)
			}
		}
		if strings.Join(got, " ") != want {
			t.Errorf("%s: %q, want %q", filepath.Base(uriToPath(uri)), strings.Join(got, " "), want)
		}
	}
}

// [spec feature.diagnostics_pipeline/A49] — an editor may open a file
// with text that is not on disk (an unsaved buffer restored): the other
// open documents' problems follow that text from the open on, as after a
// change.
func TestUnknownCalls_FollowADocumentOpenedWithUnsavedText(t *testing.T) {
	old := refreshDelay
	refreshDelay = 10 * time.Millisecond
	t.Cleanup(func() { refreshDelay = old })

	root := t.TempDir()
	lab := filepath.Join(root, "Server Scripts", "Lab")
	if err := os.MkdirAll(lab, 0o755); err != nil {
		t.Fatal(err)
	}
	writeTestFile(t, lab, "Tool.srvscr", ":PROCEDURE Run;\n:RETURN 1;\n:ENDPROC;\n")
	writeTestFile(t, lab, "Use.srvscr", ":DECLARE n;\nn := ExecFunction(\"Lab.Tool.Go\", {});\n:RETURN n;\n")
	tool := pathToURI(filepath.Join(lab, "Tool.srvscr"))
	use := pathToURI(filepath.Join(lab, "Use.srvscr"))

	c := newTestClient(t)
	c.start(root, nil)
	text, _ := readSource(uriToPath(use))
	c.open(use, text)
	c.eventually("the call to a procedure the script on disk lacks", func() bool {
		return strings.Contains(c.lastCodes(use), "unknown_procedure")
	})
	// Let any pending startup onChange refresh timer settle before opening
	// tool so a missing scheduleRefresh() in handleDidOpen cannot be masked.
	time.Sleep(refreshDelay * 3)
	c.open(tool, ":PROCEDURE Go;\n:RETURN 1;\n:ENDPROC;\n")
	c.eventually("no report once the script is open with the procedure", func() bool {
		return !strings.Contains(c.lastCodes(use), "unknown_procedure")
	})
}
