package server

import (
	"fmt"
	"path/filepath"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// [spec feature.rename/A43] :INCLUDE joins scripts into one when they
// run. A variable another
// script declares or reads through it, and a procedure name an included
// script already has, are refused with the reason. The SSL runner fails
// each edit this used to make: "Variable [gCap] is undefined!",
// "Duplicate procedure quad".
func TestHandleRename_ScriptsJoinedByInclude(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const consts = ":PUBLIC gLimit;\ngLimit := 10;\n"
	const use = ":INCLUDE Core.Consts;\n:DECLARE nOut;\nnOut := gLimit + 1;\n:RETURN nOut;\n"
	const lib = ":PROCEDURE Twice;\n:PARAMETERS n;\n:RETURN n * 2;\n:ENDPROC;\n:PROCEDURE Quad;\n:PARAMETERS n;\n:RETURN n * 4;\n:ENDPROC;\n"
	const main = ":INCLUDE Core.Lib;\n:DECLARE n;\nn := ExecFunction(\"Core.Main.Triple\", {1});\n:RETURN n;\n:PROCEDURE Triple;\n:PARAMETERS n;\n:RETURN n * 3;\n:ENDPROC;\n"
	const alone = ":PUBLIC gOwn;\ngOwn := 1;\n:RETURN gOwn;\n"
	constsURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Consts.srvscr", consts)
	useURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Use.srvscr", use)
	libURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", lib)
	mainURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", main)
	aloneURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Alone.srvscr", alone)
	for uri, text := range map[string]string{constsURI: consts, useURI: use, libURI: lib, mainURI: main, aloneURI: alone} {
		openDocument(s, uri, text)
	}
	rename := func(uri, text, at, newName string) (*protocol.WorkspaceEdit, error) {
		return s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, at)+1), NewName: newName})
	}
	refused := func(what string, edit *protocol.WorkspaceEdit, err error, says string) {
		t.Helper()
		if err == nil || !strings.Contains(err.Error(), says) || edit != nil {
			t.Errorf("%s: want a refusal that says %q, got %v, %v", what, says, edit, err)
		}
	}

	edit, err := rename(useURI, use, "gLimit +", "gCap")
	refused("the include's variable, from the script that uses it", edit, err, "brings in with :INCLUDE")
	if _, err := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: placeOf(useURI, use, strings.Index(use, "gLimit +")+1)}); err == nil {
		t.Error("prepare rename on the include's variable: want the reason")
	}
	edit, err = rename(constsURI, consts, "gLimit;", "gCap")
	refused("a script-level variable of an included script", edit, err, "others bring in with :INCLUDE")
	edit, err = rename(mainURI, main, "Triple;", "Quad")
	refused("a procedure to a name the included script has", edit, err, "already has a procedure 'Quad'")
	edit, err = rename(mainURI, main, "Triple\"", "Quad")
	refused("the same from its dispatch target", edit, err, "already has a procedure 'Quad'")
	edit, err = rename(libURI, lib, "Quad;", "Triple")
	refused("a procedure to a name the including script has", edit, err, "already has a procedure 'Triple'")

	// What no other script shares still renames.
	if edit, err := rename(aloneURI, alone, "gOwn;", "gMine"); err != nil || edit == nil {
		t.Errorf("a script no one includes: want the rename, got %v, %v", edit, err)
	}
	if edit, err := rename(useURI, use, "nOut;", "nResult"); err != nil || edit == nil {
		t.Errorf("a variable of the including script: want the rename, got %v, %v", edit, err)
	}
	if edit, err := rename(mainURI, main, "Triple;", "Thrice"); err != nil || edit == nil {
		t.Errorf("a procedure to a free name: want the rename, got %v, %v", edit, err)
	}
}

// [spec feature.rename] — while the workspace is still being read, a
// rename whose subject other files may use (a procedure, a variable
// declared outside every procedure) is refused with the reason: the edit
// reached only the files read so far, 1 of 4,001 at first. So is a
// procedure's own variable: a script not read yet may run the procedure
// and read the name (an independent checker broke one so in the runner).
func TestHandleRename_WaitsForTheWorkspaceWhenOtherFilesMayUseIt(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	text := ":DECLARE gLimit;\ngLimit := 10;\n:PROCEDURE Total;\n:PARAMETERS nA;\n:DECLARE nTwice;\nnTwice := nA * 2;\n:RETURN nTwice + gLimit;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Helpers.srvscr", text)
	openDocument(s, uri, text)
	wi.indexing.Store(true)
	t.Cleanup(func() { wi.indexing.Store(false) })

	rename := func(line, char uint32) error {
		_, err := s.handleRename(nil, &protocol.RenameParams{
			TextDocumentPositionParams: protocol.TextDocumentPositionParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}, Position: protocol.Position{Line: line, Character: char}},
			NewName:                    "nNew",
		})
		return err
	}
	if err := rename(2, 12); err == nil || !strings.Contains(err.Error(), "still being read") {
		t.Errorf("the procedure Total while the workspace is read: %v, want the refusal", err)
	}
	if err := rename(0, 10); err == nil || !strings.Contains(err.Error(), "still being read") {
		t.Errorf("the script-level gLimit while the workspace is read: %v, want the refusal", err)
	}
	if err := rename(4, 10); err == nil || !strings.Contains(err.Error(), "still being read") {
		t.Errorf("the procedure's own nTwice while the workspace is read: %v, want the refusal", err)
	}
	wi.indexing.Store(false)
	if err := rename(2, 12); err != nil {
		t.Errorf("the procedure Total once the workspace is read: %v, want the rename", err)
	}
}

// [spec feature.rename/A43] — the names joined scripts and parent
// classes bring are taken: a variable is not renamed to a name an
// included script declares (the SSL runner: [1, 2] where it gave
// [1, 101]); a script-level variable an included script reads is not
// renamed in the includer alone ("Variable [gCfg] is undefined!"); a
// method is not renamed to a method of its parent, whose calls it would
// take. A rename from a dotted call to a name the target script has says
// why, as from the header.
func TestHandleRename_NamesTheJoinedScriptsAndParentsHave(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const lib = ":PUBLIC gRate;\ngRate := 100;\n:PROCEDURE AddRate;\n:PARAMETERS n;\n:RETURN n + gRate + gCfg;\n:ENDPROC;\n"
	const use = ":INCLUDE T.Lib;\n:PUBLIC gCfg;\n:DECLARE nX, nY;\ngCfg := 0;\nnX := 1;\nnY := DoProc(\"AddRate\", {nX});\n:RETURN {nX, nY};\n"
	const base = ":CLASS Base1;\n:PROCEDURE Grow;\n:PARAMETERS n;\n:RETURN n + 1;\n:ENDPROC;\n"
	const child = ":CLASS Child;\n:INHERIT T.Base1;\n:PROCEDURE Describe;\n:PARAMETERS s;\n:RETURN s + LimsString(Me:Grow(1));\n:ENDPROC;\n"
	const helpers = ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE Fmt;\n:RETURN 2;\n:ENDPROC;\n"
	const main = ":DECLARE n;\nn := DoProc(\"T.Helpers.Total\", {});\n:RETURN n;\n"
	files := map[string]string{"Lib": lib, "Use": use, "Base1": base, "Child": child, "Helpers": helpers, "Main": main}
	uris := map[string]string{}
	for name, text := range files {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/T/"+name+".srvscr", text)
		openDocument(s, uris[name], text)
	}
	rename := func(name, at, newName string) error {
		text := files[name]
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[name], text, strings.Index(text, at)+1), NewName: newName})
		return err
	}
	for _, c := range []struct{ what, file, at, newName, says string }{
		{"a variable to a name the included script declares", "Use", "nX,", "gRate", "brings in with :INCLUDE"},
		{"a script-level variable the included script reads", "Use", "gCfg;", "gConf", "brings in with :INCLUDE"},
		{"a method to its parent's method", "Child", "Describe;", "Grow", "a class this one inherits"},
		{"from a dotted call, to a name the script has", "Main", "Total\"", "Fmt", "already used"},
	} {
		if err := rename(c.file, c.at, c.newName); err == nil || !strings.Contains(err.Error(), c.says) {
			t.Errorf("%s: %v, want a refusal that says %q", c.what, err, c.says)
		}
	}
	if err := rename("Use", "nY,", "nResult"); err != nil {
		t.Errorf("a variable to a free name: %v, want the rename", err)
	}
	if err := rename("Child", "Describe;", "Tell"); err != nil {
		t.Errorf("a method to a free name: %v, want the rename", err)
	}
}

// [spec feature.rename/A43] — the scripts joined by :INCLUDE count
// through every level: a procedure is not renamed to the name of one in
// a script two includes up (the SSL runner: "Duplicate procedure pa").
// A variable may take the name of a parameter of an included procedure,
// which is that procedure's own: the runner gives the same result.
func TestHandleRename_IncludesThroughEveryLevel(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const c = ":PROCEDURE Fd;\n:RETURN 7;\n:ENDPROC;\n:PROCEDURE Fc;\n:PARAMETERS nV;\n:RETURN nV;\n:ENDPROC;\n"
	const b = ":INCLUDE U.C;\n:PROCEDURE Fb;\n:PARAMETERS nV;\n:RETURN nV + 1;\n:ENDPROC;\n"
	const a = ":INCLUDE U.B;\n:DECLARE nTop;\nnTop := DoProc(\"Pa\", {2});\n:RETURN nTop;\n:PROCEDURE Pa;\n:PARAMETERS n;\n:RETURN n + 1;\n:ENDPROC;\n"
	files := map[string]string{"C": c, "B": b, "A": a}
	uris := map[string]string{}
	for name, text := range files {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/U/"+name+".srvscr", text)
		openDocument(s, uris[name], text)
	}
	rename := func(name, at, newName string) error {
		text := files[name]
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[name], text, strings.Index(text, at)+1), NewName: newName})
		return err
	}
	if err := rename("C", "Fd;", "Pa"); err == nil || !strings.Contains(err.Error(), "Duplicate procedure") {
		t.Errorf("a procedure to a name two includes up: %v, want the refusal", err)
	}
	if err := rename("A", "nTop;", "nV"); err != nil {
		t.Errorf("a variable to an included procedure's parameter: %v, want the rename", err)
	}
}

// [spec feature.document_highlight] — highlight marks a dotted dispatch
// call that reaches the procedure, as references lists it: from the
// header, from the call itself, and in a file that only calls.
func TestDocumentHighlight_DottedDispatchCalls(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const calc = ":PROCEDURE Total;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE Sum;\n:RETURN ExecFunction(\"Rep.Calc.Total\") + DoProc(\"Total\");\n:ENDPROC;\n"
	const main = ":DECLARE n;\nn := ExecFunction(\"Rep.Calc.Total\");\n:RETURN n;\n"
	calcURI := writeAndIndex(t, wi, dir, "Server Scripts/Rep/Calc.srvscr", calc)
	mainURI := writeAndIndex(t, wi, dir, "Server Scripts/Rep/Main.srvscr", main)
	openDocument(s, calcURI, calc)
	openDocument(s, mainURI, main)
	count := func(uri, text, at string) int {
		marks, _ := s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, at)+1)})
		return len(marks)
	}
	if n := count(calcURI, calc, "Total;"); n != 3 {
		t.Errorf("from the header: %d marks, want 3", n)
	}
	if n := count(calcURI, calc, "Calc.Total"); n != 3 {
		t.Errorf("from the dotted call: %d marks, want 3", n)
	}
	if n := count(mainURI, main, "Calc.Total"); n != 1 {
		t.Errorf("in a file that calls: %d marks, want 1", n)
	}
}

// [spec feature.rename/A43] — the scripts that run together through
// :INCLUDE are one set for rename, a bare `:INCLUDE Base;` among them: a
// procedure is not renamed to a name one of them has ("Duplicate
// procedure four" in the SSL runner), and a variable they share is not
// renamed in one file, whether it is declared :PUBLIC inside a procedure
// or never declared ("Variable [gZ] is undefined!"). A name a joined
// script uses only as a procedure's parameter or local, or as a
// procedure's name, is no reason to refuse: the runner gives the same
// result after the rename.
func TestHandleRename_TheScriptsThatRunTogether(t *testing.T) {
	for _, allOpen := range []bool{true, false} {
		scriptsThatRunTogether(t, allOpen)
	}
}

// scriptsThatRunTogether is TestHandleRename_TheScriptsThatRunTogether
// with the included script open or read from the index.
func scriptsThatRunTogether(t *testing.T, allOpen bool) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const base = ":DECLARE gTop;\ngTop := 1;\n:PROCEDURE Two;\n:RETURN 2;\n:ENDPROC;\n:PROCEDURE SetPub;\n:PUBLIC gZ;\ngZ := 5;\n:RETURN gZ;\n:ENDPROC;\n:PROCEDURE ReadIt;\n:RETURN gImp + 1;\n:ENDPROC;\n:PROCEDURE Own;\n:PARAMETERS nTmp;\n:DECLARE nLoc;\nnLoc := nTmp;\n:RETURN nLoc;\n:ENDPROC;\n:PROCEDURE nName;\n:RETURN 1;\n:ENDPROC;\n"
	const user = ":INCLUDE Base;\n:DECLARE n, nTmp, nLoc2;\ngImp := 3;\nnTmp := 5;\nnLoc2 := 1;\ngFree := gTop;\nn := DoProc(\"SetPub\") + DoProc(\"ReadIt\") + DoProc(\"Four\");\n:RETURN n + gZ + nTmp + gFree;\n:PROCEDURE Four;\n:RETURN 4;\n:ENDPROC;\n"
	files := map[string]string{"Base": base, "User": user}
	uris := map[string]string{}
	for name, text := range files {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/Lib/"+name+".srvscr", text)
		if allOpen || name == "User" {
			openDocument(s, uris[name], text)
		}
	}
	rename := func(name, at, newName string) error {
		text := files[name]
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[name], text, strings.Index(text, at)+1), NewName: newName})
		return err
	}
	for _, c := range []struct{ what, file, at, newName string }{
		{"a procedure of the bare include to the includer's", "Base", "Two;", "Four"},
		{"a procedure of the includer to the bare include's", "User", "Four;", "Two"},
		{"a :PUBLIC declared in an included procedure", "Base", "gZ;", "gY"},
		{"a variable never declared, read by the included script", "User", "gImp :=", "gImp2"},
		{"a variable to a name the included script reads undeclared", "User", "nLoc2;", "gImp"},
		{"a variable the included script declares outside its procedures", "User", "gTop;", "gTop2"},
	} {
		if c.file == "Base" && !allOpen {
			continue
		}
		if err := rename(c.file, c.at, c.newName); err == nil {
			t.Errorf("%s (all open %v): accepted, want a refusal", c.what, allOpen)
		}
	}
	for _, c := range []struct{ what, at, newName string }{
		{"a variable the included script has only as a parameter", "nTmp;", "nTmp2"},
		{"a variable to an included procedure's local", "nLoc2;", "nLoc"},
		{"a variable to an included procedure's name", "nLoc2;", "nName"},
		{"a variable read undeclared that the included script never names", "gFree :=", "gFree2"},
	} {
		if err := rename("User", c.at, c.newName); err != nil {
			t.Errorf("%s (all open %v): %v, want the rename", c.what, allOpen, err)
		}
	}
}

// [spec feature.rename/A43] — a procedure of a script a class includes
// is a method of that class: it is not renamed to a method the class
// inherits, whose calls it would take (the SSL runner: "Area 99" where it
// gave "Area 0").
func TestHandleRename_AnIncludedProcedureAndTheParentOfItsClass(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const shape = ":CLASS Shape;\n:PROCEDURE Area;\n:RETURN 0;\n:ENDPROC;\n:PROCEDURE Describe;\n:RETURN \"Area \" + LimsString(Me:Area());\n:ENDPROC;\n"
	const rect = ":CLASS Rect;\n:INHERIT Shapes.Shape;\n:INCLUDE Util.Helpers;\n:PROCEDURE Grow;\n:RETURN Me:Twice(2);\n:ENDPROC;\n"
	const helpers = ":PROCEDURE Twice;\n:PARAMETERS nValue;\n:RETURN nValue * 2;\n:ENDPROC;\n:PROCEDURE Spare;\n:RETURN 99;\n:ENDPROC;\n"
	writeAndIndex(t, wi, dir, "Server Scripts/Shapes/Shape.srvscr", shape)
	writeAndIndex(t, wi, dir, "Server Scripts/Shapes/Rect.srvscr", rect)
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Util/Helpers.srvscr", helpers)
	openDocument(s, uri, helpers)
	rename := func(newName string) error {
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, helpers, strings.Index(helpers, "Spare;")+1), NewName: newName})
		return err
	}
	if err := rename("Area"); err == nil || !strings.Contains(err.Error(), "inherits") {
		t.Errorf("an included procedure to the including class's parent's method: %v, want the refusal", err)
	}
	if err := rename("Spare2"); err != nil {
		t.Errorf("to a free name: %v, want the rename", err)
	}
}

// [spec feature.rename/A43] — an :INCLUDE whose path stands on the next
// line, or after a comment, joins the scripts as one written on a line
// does (the SSL runner runs both); a procedure whose name stands below
// :PROCEDURE is renamed in its callers too ("Procedure 'Twice' was not
// found" when it was not).
func TestHandleRename_StatementsSplitOverLines(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const consts = ":PUBLIC gLimit;\ngLimit := 10;\n"
	const use = ":INCLUDE\nCore.Consts;\n:DECLARE nX;\nnX := 5;\n:RETURN nX + gLimit;\n"
	const use2 = ":INCLUDE /* the constants; Core.Consts;\n:RETURN gLimit;\n"
	const lib = ":PROCEDURE\nTwice;\n:PARAMETERS n;\n:RETURN n * 2;\n:ENDPROC;\n"
	const call = ":RETURN ExecFunction(\"Core.Lib.Twice\", {4});\n"
	uris := map[string]string{}
	for name, text := range map[string]string{"Consts": consts, "Use": use, "Use2": use2, "Lib": lib, "Call": call} {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/Core/"+name+".srvscr", text)
		openDocument(s, uris[name], text)
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Consts"], consts, strings.Index(consts, "gLimit;")+1), NewName: "gCap"}); err == nil {
		t.Error("a variable read through a split :INCLUDE: accepted, want a refusal")
	}
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Lib"], lib, strings.Index(lib, "Twice;")+1), NewName: "Double"})
	if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uris["Call"])]) != 1 {
		t.Errorf("a procedure named below :PROCEDURE: %v, %v, want the call renamed too", edit, err)
	}
}

// [spec feature.rename/A27] [spec feature.rename/A29] — a name on the line
// after :INCLUDE, :INHERIT or :REGION is the statement's, not a variable
// of the same spelling: renaming the variable leaves it ("Action not found"
// in the SSL runner when it did not), and it is not renamed itself. A
// procedure whose header comment holds its name is still found by its
// callers, and a word of a comment in an :INCLUDE line goes nowhere.
func TestRename_NamesOfStatementsOnTheNextLine(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const main = ":INCLUDE\n    Lib.Util;\n:REGION\nSql;\nhello\n:ENDREGION;\n:DECLARE Lib, Sql, n;\nLib := 4;\nSql := 1;\nn := DoProc(\"Twice\", {Lib});\n:RETURN n;\n"
	const util = ":PROCEDURE /* twice; Twice;\n:PARAMETERS nX;\n:RETURN nX * 2;\n:ENDPROC;\n"
	const call = ":INCLUDE /* the helpers; Lib.Util;\n:RETURN ExecFunction(\"Lib.Util.Twice\", {3});\n"
	uris := map[string]string{}
	for name, text := range map[string]string{"App/Main": main, "Lib/Util": util, "App/Call": call} {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/"+name+".srvscr", text)
		openDocument(s, uris[name], text)
	}
	for _, word := range []string{"Lib := 4", "Sql := 1"} {
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["App/Main"], main, strings.Index(main, word)), NewName: "nBase"})
		if err != nil || edit == nil {
			t.Fatalf("%s: %v, %v", word, edit, err)
		}
		for _, e := range edit.Changes[protocol.DocumentUri(uris["App/Main"])] {
			if e.Range.Start.Line < 4 {
				t.Errorf("%s: edits line %d, a statement's name", word, e.Range.Start.Line)
			}
		}
	}
	for _, word := range []string{"Lib.Util;", "Sql;"} {
		if edit, _ := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["App/Main"], main, strings.Index(main, word)), NewName: "nBase"}); edit != nil && len(edit.Changes) > 0 {
			t.Errorf("%s renamed: %v", word, edit)
		}
	}
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Lib/Util"], util, strings.Index(util, "Twice;")), NewName: "Dbl"})
	if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(uris["App/Call"])]) != 1 {
		t.Errorf("a procedure whose header comment holds its name: %v, %v, want its caller renamed", edit, err)
	}
	if got, _ := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: placeOf(uris["App/Call"], call, strings.Index(call, "helpers"))}); got != nil && !reflectNil(got) {
		t.Errorf("definition on a comment word: %v", got)
	}
}

func reflectNil(v any) bool {
	switch x := v.(type) {
	case []protocol.Location:
		return len(x) == 0
	case *protocol.Location:
		return x == nil
	}
	return false
}

// [spec feature.rename/A43] [spec feature.references] — a joined script
// reads a variable through a `?name?` placeholder and in a code block too,
// so those refuse a rename as a plain use does ("Variable [sKey] is
// undefined!" in the SSL runner when they did not). A :REGION placeholder
// outside a local's procedure may read it, so that rename is refused with a
// reason. A data source, which no :INCLUDE can name, keeps its parameters
// renameable when a script of its name is included.
func TestRename_PlaceholdersAndCodeBlocksOfJoinedScripts(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const lib = ":PROCEDURE Look;\n\t:RETURN SQLExecute(\"SELECT NAME FROM T WHERE ID = ?sKey?\");\n:ENDPROC;\n"
	const lib2 = ":PROCEDURE Add;\n\t:RETURN Eval({|x| sCode + x}, \"x\");\n:ENDPROC;\n"
	const main = ":INCLUDE Core.Lib;\n:INCLUDE Core.Lib2;\n:DECLARE sKey, sCode;\nsKey := \"a\";\nsCode := \"b\";\n:RETURN DoProc(\"Look\");\n"
	const q = ":REGION Q;\nSELECT NAME FROM T WHERE ID = ?sId?\n:ENDREGION;\n:DECLARE aRows;\naRows := DoProc(\"Find\", {\"b\"});\n:RETURN aRows;\n:PROCEDURE Find;\n\t:PARAMETERS sId;\n\t:RETURN SQLExecute(GetRegion(\"Q\"));\n:ENDPROC;\n"
	const ds = ":PARAMETERS nLab := 1;\nSELECT ORDNO FROM ORDERS WHERE LAB = @nLab\n"
	const orders = ":PUBLIC gX;\ngX := 1;\n"
	const use = ":INCLUDE Core.Orders;\n:RETURN gX;\n"
	uris := map[string]string{}
	for name, text := range map[string]string{"Server Scripts/Core/Lib.srvscr": lib, "Server Scripts/Core/Lib2.srvscr": lib2, "Server Scripts/Core/Main.srvscr": main, "Server Scripts/Core/Q.srvscr": q, "Data Sources/Core/Orders.ds": ds, "Server Scripts/Core/Orders.srvscr": orders, "Server Scripts/Core/Use.srvscr": use} {
		uris[name] = writeAndIndex(t, wi, dir, name, text)
		openDocument(s, uris[name], text)
	}
	for _, word := range []string{"sKey, ", "sCode;"} {
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Server Scripts/Core/Main.srvscr"], main, strings.Index(main, word)), NewName: "sZed"}); err == nil {
			t.Errorf("%s read by a joined script: accepted, want a refusal", word)
		}
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Server Scripts/Core/Q.srvscr"], q, strings.Index(q, "sId;")), NewName: "sKey"}); err == nil {
		t.Error("a parameter a :REGION outside its procedure reads: accepted, want a refusal")
	}
	q2 := strings.Replace(q, ":DECLARE aRows;", ":DECLARE aRows, sId;\nsId := \"a\";", 1)
	openDocument(s, uris["Server Scripts/Core/Q.srvscr"], q2)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Server Scripts/Core/Q.srvscr"], q2, strings.Index(q2, "sId;")), NewName: "sKey"}); err == nil {
		t.Error("a script-level variable whose :REGION placeholder a procedure's own reads: accepted, want a refusal")
	}
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Data Sources/Core/Orders.ds"], ds, strings.Index(ds, "nLab")), NewName: "nSite"})
	if err != nil || edit == nil {
		t.Errorf("a data source parameter: %v, %v, want the rename", edit, err)
	}
}

// [spec feature.rename] [spec diag.undeclared_variable] — a procedure
// that reads a name without declaring it takes it from its caller, so a
// caller's local or parameter of that name is refused a rename, in this
// file and in a script joined by :INCLUDE ("Variable [x] is undefined!" in
// the SSL runner after it). A callee with its own variable of the name
// does not stop it.
func TestRename_ALocalACalleeReads(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const d = ":DECLARE r;\nr := DoProc(\"P\");\n:RETURN r;\n:PROCEDURE P;\n\t:DECLARE x;\n\tx := 5;\n\t:RETURN DoProc(\"Q\");\n:ENDPROC;\n:PROCEDURE Q;\n\t:RETURN x + 1;\n:ENDPROC;\n"
	const own = ":PROCEDURE P;\n\t:DECLARE x;\n\tx := 5;\n\t:RETURN DoProc(\"Q\");\n:ENDPROC;\n:PROCEDURE Q;\n\t:DECLARE x;\n\tx := 1;\n\t:RETURN x;\n:ENDPROC;\n"
	const main = ":INCLUDE Lib.Q;\n:PROCEDURE P;\n\t:PARAMETERS nIn;\n\t:RETURN DoProc(\"Q\");\n:ENDPROC;\n:RETURN DoProc(\"P\", {1});\n"
	const lib = ":PROCEDURE Q;\n\t:RETURN nIn + 1;\n:ENDPROC;\n"
	uris := map[string]string{}
	for name, text := range map[string]string{"App/D": d, "App/Own": own, "App/Main": main, "Lib/Q": lib} {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/"+name+".srvscr", text)
		openDocument(s, uris[name], text)
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["App/D"], d, strings.Index(d, "x;")), NewName: "y"}); err == nil {
		t.Error("a local the callee reads: accepted, want a refusal")
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["App/Main"], main, strings.Index(main, "nIn;")), NewName: "nArg"}); err == nil {
		t.Error("a parameter a joined script's procedure reads: accepted, want a refusal")
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Lib/Q"], lib, strings.Index(lib, "nIn")), NewName: "nArg"}); err == nil {
		t.Error("the read in the included script of a parameter its includer declares: accepted, want a refusal")
	}
	if edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["App/Own"], own, strings.Index(own, "x;")), NewName: "y"}); err != nil || edit == nil {
		t.Errorf("a local whose callee has its own: %v, %v, want the rename", edit, err)
	}
}

// [spec feature.rename] [spec diag.undeclared_variable] — a procedure run
// in another script, through ExecFunction or a parent class's method, reads
// a name it does not declare from its caller here: the caller's own is
// refused a rename, and so is the read, which nothing in its file declares
// ("Variable [x] is undefined!" in the SSL runner after either).
func TestRename_ACallersVariableInAnotherScript(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const lib = ":PROCEDURE Reader;\n:RETURN x + 1;\n:ENDPROC;\n"
	const main = ":PROCEDURE Decl;\n:DECLARE x;\nx := 6;\n:RETURN ExecFunction(\"L.Lib.Reader\");\n:ENDPROC;\n"
	const parent = ":CLASS Par;\n:PROCEDURE Reader;\n:RETURN x + 1;\n:ENDPROC;\n"
	const child = ":CLASS Kid;\n:INHERIT C.Par;\n:PROCEDURE Go;\n:DECLARE x;\nx := 6;\n:RETURN Base:Reader();\n:ENDPROC;\n"
	files := map[string]string{"L/Lib": lib, "M/Main": main, "C/Par": parent, "C/Kid": child}
	uris := map[string]string{}
	for name, text := range files {
		uris[name] = writeAndIndex(t, wi, dir, "Server Scripts/"+name+".srvscr", text)
		openDocument(s, uris[name], text)
	}
	for _, c := range []struct{ what, file, at string }{
		{"the caller's own, through ExecFunction", "M/Main", "x;"},
		{"the caller's own, through Base:", "C/Kid", "x;"},
		{"the read in the called script", "L/Lib", "x +"},
	} {
		text := files[c.file]
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[c.file], text, strings.Index(text, c.at)), NewName: "y"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.what)
		}
	}
}

// [spec feature.rename] — every way a script runs another reaches a read
// there of the caller's variable: DoProc of another script, a script's own
// code through ExecFunction, RunDS of an SSL data source, a method a parent
// class holds, and a variable declared outside every procedure. And a read
// a file does not bind is refused when another script runs it. Each case
// was asked of the SSL runner, which fails after the rename ("Variable [nX]
// is undefined!").
func TestRename_EveryWayAScriptRunsAnother(t *testing.T) {
	outer := func(call string) string {
		return ":DECLARE nR;\nnR := DoProc(\"Outer\");\n:RETURN nR;\n:PROCEDURE Outer;\n:DECLARE nX, a;\nnX := 1;\n" + call + "\n:RETURN nX;\n:ENDPROC;\n"
	}
	for _, c := range []struct {
		what  string
		files map[string]string
		at    string // file and text to rename at
		text  string
	}{
		{"DoProc of another script", map[string]string{"Server Scripts/T/W.srvscr": outer(`DoProc("T.O.Inner");`), "Server Scripts/T/O.srvscr": ":PROCEDURE Inner;\nnX := nX + 41;\n:RETURN nX;\n:ENDPROC;\n"}, "Server Scripts/T/W.srvscr", "nX, a"},
		{"a script's own code", map[string]string{"Server Scripts/T/W.srvscr": outer(`ExecFunction("T.O");`), "Server Scripts/T/O.srvscr": "nX := nX + 41;\n:RETURN nX;\n"}, "Server Scripts/T/W.srvscr", "nX, a"},
		{"an SSL data source", map[string]string{"Server Scripts/T/W.srvscr": outer(`a := RunDS("T.Q", {1});`), "Data Sources/T/Q.ds": ":PARAMETERS nQ := 0;\nnX := nX + 41;\n:RETURN {nX};\n"}, "Server Scripts/T/W.srvscr", "nX, a"},
		{"the read in the data source", map[string]string{"Server Scripts/T/W.srvscr": outer(`a := RunDS("T.Q", {1});`), "Data Sources/T/Q.ds": ":PARAMETERS nQ := 0;\nnX := nX + 41;\n:RETURN {nX};\n"}, "Data Sources/T/Q.ds", "nX :="},
		{"a method a parent holds", map[string]string{"Server Scripts/T/W.srvscr": outer("a := CreateUdObject(\"T.K\");\na:M();"), "Server Scripts/T/K.srvscr": ":CLASS K;\n:INHERIT T.KP;\n", "Server Scripts/T/KP.srvscr": ":CLASS KP;\n:PROCEDURE M;\nnX := nX + 41;\n:RETURN nX;\n:ENDPROC;\n"}, "Server Scripts/T/W.srvscr", "nX, a"},
		{"the script's own variable", map[string]string{"Server Scripts/T/W.srvscr": ":DECLARE nR, nX;\nnX := 1;\nnR := ExecFunction(\"T.O.Inner\");\n:RETURN nR + nX;\n", "Server Scripts/T/O.srvscr": ":PROCEDURE Inner;\n:RETURN nX + 41;\n:ENDPROC;\n"}, "Server Scripts/T/W.srvscr", "nX;"},
		{"a free read another script runs", map[string]string{"Server Scripts/T/W.srvscr": ":PROCEDURE Other;\n:DECLARE nX;\nnX := 5;\n:RETURN nX;\n:ENDPROC;\n:PROCEDURE Inner;\nnX := nX + 41;\n:RETURN nX;\n:ENDPROC;\n", "Server Scripts/T/X.srvscr": ":PROCEDURE Outer2;\n:DECLARE nX;\nnX := 1;\nExecFunction(\"T.W.Inner\");\n:RETURN nX;\n:ENDPROC;\n"}, "Server Scripts/T/W.srvscr", "nX := nX"},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		uris := map[string]string{}
		for name, text := range c.files {
			uris[name] = writeAndIndex(t, wi, dir, name, text)
		}
		text := c.files[c.at]
		openDocument(s, uris[c.at], text)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[c.at], text, strings.Index(text, c.text)), NewName: "nY"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.what)
		}
	}
}

// [spec feature.rename] — a procedure's own variable is seen only by what
// that procedure runs: another procedure of the file running a script that
// reads the name leaves its rename alone.
func TestRename_AnotherProceduresRunsLeaveALocal(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const w = ":PROCEDURE A;\n:DECLARE nX;\nnX := 1;\n:RETURN nX;\n:ENDPROC;\n:PROCEDURE B;\n:DECLARE nX;\nnX := 2;\n:RETURN ExecFunction(\"T.O.Inner\");\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/T/W.srvscr", w)
	writeAndIndex(t, wi, dir, "Server Scripts/T/O.srvscr", ":PROCEDURE Inner;\n:RETURN nX + 41;\n:ENDPROC;\n")
	openDocument(s, uri, w)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, w, strings.Index(w, "nX")), NewName: "nY"}); err != nil {
		t.Errorf("A's own: %v, want the rename", err)
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, w, strings.Index(w, "nX := 2")), NewName: "nY"}); err == nil {
		t.Error("B's own: accepted, want a refusal")
	}
	// One procedure further down.
	const v = ":PROCEDURE C;\n:DECLARE nX;\nnX := 1;\n:RETURN DoProc(\"D\") + nX;\n:ENDPROC;\n:PROCEDURE D;\n:RETURN ExecFunction(\"T.O.Inner\");\n:ENDPROC;\n"
	vuri := writeAndIndex(t, wi, dir, "Server Scripts/T/V.srvscr", v)
	openDocument(s, vuri, v)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(vuri, v, strings.Index(v, "nX")), NewName: "nY"}); err == nil {
		t.Error("C's own, run below through D: accepted, want a refusal")
	}
}

// [spec feature.rename] — reads another script makes before its :DECLARE
// has run (one in a block, one after the read), a method called on an
// object passed in, and a parent whose file starts with a :REGION: each
// takes the caller's variable or method, and each rename was broken in the
// SSL runner.
func TestRename_WhatAnotherScriptHasNotDeclared(t *testing.T) {
	caller := func(call string) string {
		return ":DECLARE r;\nr := DoProc(\"A\");\n:RETURN r;\n:PROCEDURE A;\n:PARAMETERS oo;\n:DECLARE v;\nv := 41;\n:RETURN " + call + ";\n:ENDPROC;\n"
	}
	for _, c := range []struct {
		what  string
		files map[string]string
	}{
		{"a :DECLARE in a block", map[string]string{"Server Scripts/Core/Main.srvscr": caller(`ExecFunction("Core.Lib.B", {.F.})`), "Server Scripts/Core/Lib.srvscr": ":PROCEDURE B;\n:PARAMETERS bNew;\n:IF bNew;\n:DECLARE v;\nv := 1;\n:ENDIF;\n:RETURN v;\n:ENDPROC;\n"}},
		{"a :DECLARE after the read", map[string]string{"Server Scripts/Core/Main.srvscr": caller(`ExecFunction("Core.Lib.B")`), "Server Scripts/Core/Lib.srvscr": ":PROCEDURE B;\n:DECLARE w;\nw := v;\n:DECLARE v;\n:RETURN w;\n:ENDPROC;\n"}},
		{"a method of an object passed in", map[string]string{"Server Scripts/Core/Main.srvscr": caller("oo:Get()"), "Server Scripts/Core/K.srvscr": ":CLASS K;\n:PROCEDURE Get;\n:RETURN v + 1;\n:ENDPROC;\n"}},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		uris := map[string]string{}
		for name, text := range c.files {
			uris[name] = writeAndIndex(t, wi, dir, name, text)
		}
		main := c.files["Server Scripts/Core/Main.srvscr"]
		openDocument(s, uris["Server Scripts/Core/Main.srvscr"], main)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris["Server Scripts/Core/Main.srvscr"], main, strings.Index(main, "v;")), NewName: "zqNew"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.what)
		}
	}

	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Base.srvscr", ":REGION Doc;\nShapes for the lab.\n:ENDREGION;\n:CLASS Base;\n:PROCEDURE Area;\n:RETURN 1;\n:ENDPROC;\n:PROCEDURE Describe;\n:RETURN Me:Area();\n:ENDPROC;\n")
	const kid = ":CLASS Kid;\n:INHERIT Core.Base;\n:PROCEDURE Other;\n:RETURN 5;\n:ENDPROC;\n"
	k := writeAndIndex(t, wi, dir, "Server Scripts/Core/Kid.srvscr", kid)
	openDocument(s, k, kid)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(k, kid, strings.Index(kid, "Other")), NewName: "Area"}); err == nil {
		t.Error("a method renamed to its parent's, the parent's file starting with a region: accepted, want a refusal")
	}
}

// [spec feature.rename] — reads another script may run with this
// procedure's variable: this file's own procedure run back from another
// script, a joined script's `?name?` region outside its procedures, its
// top-level read after a :DECLARE that did not run, and a code block a
// script that runs this one passes in. The SSL runner broke each rename
// ("Variable [nX] is undefined!").
func TestRename_ReadsRunWithAProceduresOwn(t *testing.T) {
	const outer = ":PROCEDURE Outer;\n\t:DECLARE nX;\n\tnX := 5;\n\t:RETURN %s;\n:ENDPROC;\n%s"
	for _, c := range []struct {
		what  string
		main  string
		other map[string]string
	}{
		{"run back from another script", fmt.Sprintf(outer, `ExecFunction("B.Mid.Hop", {})`, ":PROCEDURE Reader;\n\t:RETURN nX * 2;\n:ENDPROC;\n:RETURN DoProc(\"Outer\");\n"),
			map[string]string{"Server Scripts/B/Mid.srvscr": ":PROCEDURE Hop;\n:RETURN ExecFunction(\"A.Main.Reader\", {});\n:ENDPROC;\n"}},
		{"a joined script's region", ":INCLUDE B.Lib;\n" + fmt.Sprintf(outer, `SQLExecute(GetRegion("Q"))`, ":RETURN DoProc(\"Outer\");\n"),
			map[string]string{"Server Scripts/B/Lib.srvscr": ":REGION Q;\nSELECT ?nX? AS V\n:ENDREGION;\n:PROCEDURE Noop;\n\t:RETURN 1;\n:ENDPROC;\n"}},
		{"a top-level read after a :DECLARE that did not run", fmt.Sprintf(outer, `ExecFunction("B.Mid", {})`, ":RETURN DoProc(\"Outer\");\n"),
			map[string]string{"Server Scripts/B/Mid.srvscr": ":IF .F.;\n\t:DECLARE nX;\n\tnX := 1;\n:ENDIF;\n:RETURN nX * 2;\n"}},
		{"a code block passed in", fmt.Sprintf(":PROCEDURE Outer;\n\t:PARAMETERS bBlk;\n\t:DECLARE nX;\n\tnX := 5;\n\t:RETURN Eval(bBlk, 2);\n:ENDPROC;\n%s", ""),
			map[string]string{"Server Scripts/B/Mid.srvscr": ":DECLARE bB;\nbB := {|a| nX * a};\n:RETURN ExecFunction(\"A.Main.Outer\", {bB});\n"}},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		for name, text := range c.other {
			writeAndIndex(t, wi, dir, name, text)
		}
		m := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", c.main)
		openDocument(s, m, c.main)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(m, c.main, strings.Index(c.main, "nX;")), NewName: "nY"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.what)
		}
	}
}

// [spec feature.rename/A43] — a :PUBLIC declared in a procedure is the
// variable a joined script declares outside its procedures: the SSL
// runner gives [5, 5] before the rename and [5, 1] after, so it is
// refused, though the joined script binds every read of its own.
func TestRename_APublicAJoinedScriptDeclares(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/B/LibP.srvscr", ":DECLARE gX;\ngX := 1;\n")
	const main = ":INCLUDE B.LibP;\n:PROCEDURE P;\n:PUBLIC gX;\ngX := 5;\n:ENDPROC;\nDoProc(\"P\");\n:RETURN {gX, gX};\n"
	m := writeAndIndex(t, wi, dir, "Server Scripts/A/MainP.srvscr", main)
	openDocument(s, m, main)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(m, main, strings.Index(main, "gX;\ngX := 5")), NewName: "gY"}); err == nil {
		t.Error("a :PUBLIC a joined script also declares: accepted, want a refusal")
	}
	// Read by a script the procedure runs, and nowhere else here: the
	// :PUBLIC is the procedure's no more than the script's (the SSL
	// runner: 5 before, "Variable [gX] is undefined!" after).
	writeAndIndex(t, wi, dir, "Server Scripts/B/LibR.srvscr", ":PROCEDURE R;\n:RETURN gX;\n:ENDPROC;\n")
	const run = ":PROCEDURE P;\n:PUBLIC gX;\ngX := 5;\n:ENDPROC;\nDoProc(\"P\");\n:RETURN ExecFunction(\"B.LibR.R\");\n"
	r := writeAndIndex(t, wi, dir, "Server Scripts/A/RunP.srvscr", run)
	openDocument(s, r, run)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(r, run, strings.Index(run, "gX;")), NewName: "gY"}); err == nil {
		t.Error("a :PUBLIC in a procedure a run script reads: accepted, want a refusal")
	}
}

// [spec diag.duplicate_procedure] — :INCLUDE compiles the included script
// into this one: a procedure both define, in any case, does not compile
// (the SSL runner: "Duplicate procedure shared", the include before or
// after). An include that may mean two scripts gives no finding.
func TestDuplicateProcedure_InAnIncludedScript(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/T/Inc.srvscr", ":PROCEDURE Shared;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/U/Two.srvscr", ":PROCEDURE Twice;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/V/Two.srvscr", ":PROCEDURE Other;\n:RETURN 1;\n:ENDPROC;\n")
	codes := func(text string) []string {
		uri := writeAndIndex(t, wi, dir, "Server Scripts/T/Main.srvscr", text)
		openDocument(s, uri, text)
		_, _, diags, _, _ := s.computeDiagnostics(uri)
		var out []string
		for _, d := range diags {
			if d.Code == "duplicate_procedure" {
				out = append(out, d.Message)
			}
		}
		return out
	}
	for _, text := range []string{":INCLUDE T.Inc;\n:PROCEDURE shared;\n:RETURN 2;\n:ENDPROC;\n:RETURN 0;\n", ":PROCEDURE shared;\n:RETURN 2;\n:ENDPROC;\n:INCLUDE T.Inc;\n:RETURN 0;\n"} {
		if got := codes(text); len(got) != 1 || !strings.Contains(got[0], "brings in with :INCLUDE") {
			t.Errorf("%q: %q, want one duplicate_procedure naming the include", text, got)
		}
	}
	for _, text := range []string{":INCLUDE T.Inc;\n:PROCEDURE Other;\n:RETURN 2;\n:ENDPROC;\n:RETURN 0;\n", ":INCLUDE Two;\n:PROCEDURE Twice;\n:RETURN 2;\n:ENDPROC;\n:RETURN 0;\n"} {
		if got := codes(text); len(got) != 0 {
			t.Errorf("%q: %q, want none", text, got)
		}
	}
}

// [spec feature.rename] — a script a procedure runs brings in another with
// :INCLUDE, whose procedure reads the name; or the script it runs brings
// this one in and calls a procedure here that reads it. Each takes the
// procedure's own variable (the SSL runner: 15, then "Variable [x] is
// undefined!" after the rename).
func TestRename_ThroughAnIncludeOfAScriptItRuns(t *testing.T) {
	for _, c := range []struct {
		what  string
		a     string
		files map[string]string
	}{
		{"the script it runs includes the reader", ":PROCEDURE P;\n:DECLARE x;\nx := 5;\n:RETURN ExecFunction(\"T.B.Q\");\n:ENDPROC;\n:RETURN DoProc(\"P\");\n",
			map[string]string{"Server Scripts/T/B.srvscr": ":INCLUDE T.L;\n:PROCEDURE Q;\n:RETURN DoProc(\"LP\");\n:ENDPROC;\n", "Server Scripts/T/L.srvscr": ":PROCEDURE LP;\n:RETURN x * 3;\n:ENDPROC;\n"}},
		{"the script it runs includes this one", ":PROCEDURE P;\n:DECLARE x;\nx := 5;\n:RETURN ExecFunction(\"T.B.Q\");\n:ENDPROC;\n:PROCEDURE R;\n:RETURN x * 3;\n:ENDPROC;\n:RETURN DoProc(\"P\");\n",
			map[string]string{"Server Scripts/T/B.srvscr": ":INCLUDE T.A;\n:PROCEDURE Q;\n:RETURN DoProc(\"R\");\n:ENDPROC;\n"}},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		for name, text := range c.files {
			writeAndIndex(t, wi, dir, name, text)
		}
		a := writeAndIndex(t, wi, dir, "Server Scripts/T/A.srvscr", c.a)
		openDocument(s, a, c.a)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(a, c.a, strings.Index(c.a, "x;")), NewName: "y"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.what)
		}
	}
}

// [spec feature.cross_file_resolution] [spec feature.rename] — a script
// runs the procedures of the scripts it brings in with :INCLUDE:
// `ExecFunction("T.B.LP")` with LP in a script B includes reaches LP (the
// SSL runner: 15), and renaming LP edits the call.
func TestDispatch_AProcedureAScriptIncludes(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/T/B.srvscr", ":INCLUDE T.L;\n:PROCEDURE Q;\n:RETURN 0;\n:ENDPROC;\n")
	const lib = ":PROCEDURE LP;\n:RETURN 3;\n:ENDPROC;\n"
	l := writeAndIndex(t, wi, dir, "Server Scripts/T/L.srvscr", lib)
	const a = ":RETURN ExecFunction(\"T.B.LP\");\n"
	au := writeAndIndex(t, wi, dir, "Server Scripts/T/A.srvscr", a)
	if res := wi.ResolveDispatchTarget("T.B.LP"); len(res) != 1 || res[0].URI != l {
		t.Fatalf("T.B.LP: %+v, want L's LP", res)
	}
	openDocument(s, l, lib)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(l, lib, strings.Index(lib, "LP")), NewName: "LQ"})
	if err != nil || edit == nil || len(edit.Changes[au]) != 1 {
		t.Errorf("renaming LP: %v, %+v, want the call in A edited", err, edit)
	}
}

// [spec diag.duplicate_procedure] [spec diag.execfunction_class_target] —
// a target whose category the workspace lacks is no script of that name in
// another category (the SSL runner runs a real Lab.Lib and Lab.Util), and
// a :PROCEDURE in an included script's inline-code body is text: neither
// gives an error.
func TestErrors_NotOnAGuess(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", ":PROCEDURE Shared;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Rules/Util.srvscr", ":CLASS Util;\n:PROCEDURE Spin;\n:RETURN 1;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/T/Inl.srvscr", ":BEGININLINECODE Tmpl;\n:PROCEDURE Twice;\n:RETURN 9;\n:ENDPROC;\n:ENDINLINECODE;\n:PROCEDURE Q;\n:RETURN 0;\n:ENDPROC;\n")
	for _, text := range []string{
		":INCLUDE Lab.Lib;\n:PROCEDURE Shared;\n:RETURN 2;\n:ENDPROC;\n:RETURN 0;\n",
		":INCLUDE T.Inl;\n:PROCEDURE Twice;\n:RETURN 2;\n:ENDPROC;\n:RETURN 0;\n",
		":RETURN ExecFunction(\"Lab.Util.Spin\");\n",
	} {
		uri := writeAndIndex(t, wi, dir, "Server Scripts/Main/M.srvscr", text)
		openDocument(s, uri, text)
		_, _, diags, _, _ := s.computeDiagnostics(uri)
		for _, d := range diags {
			if d.Code == "duplicate_procedure" || d.Code == "execfunction_class_target" {
				t.Errorf("%q: %s %s", text, d.Code, d.Message)
			}
		}
	}
}

// [spec feature.rename] — a script open and never saved, which this one
// may run, reads the name without declaring it: the rename is refused
// (with it saved, it broke in the SSL runner: "Variable [x] is
// undefined!").
func TestRename_AReaderOpenAndNotSaved(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const a = ":PROCEDURE P;\n:DECLARE x;\nx := 5;\n:RETURN ExecFunction(\"T.B.Q\");\n:ENDPROC;\n"
	au := writeAndIndex(t, wi, dir, "Server Scripts/T/A.srvscr", a)
	openDocument(s, au, a)
	rename := func() error {
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(au, a, strings.Index(a, "x;")), NewName: "y"})
		return err
	}
	if err := rename(); err != nil {
		t.Fatalf("with no reader: %v", err)
	}
	openDocument(s, pathToURI(filepath.Join(dir, "Server Scripts/T/B.srvscr")), ":PROCEDURE Q;\n:RETURN x * 3;\n:ENDPROC;\n")
	if err := rename(); err == nil || !strings.Contains(err.Error(), "not saved") {
		t.Errorf("with B open and not saved: %v, want the refusal", err)
	}
}

// [spec diag.duplicate_procedure] — an SSL data source brings scripts in
// as a script does (the SSL runner through RunDS: "Duplicate procedure
// helper"); an :INCLUDE in a procedure, a block or an inline-code body
// joins nothing (the runner: "Invalid method: Helper" through one), so a
// procedure it would bring in is no duplicate.
func TestDuplicateProcedure_WhereAnIncludeJoins(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Lib/Util.srvscr", ":PROCEDURE Helper;\n:RETURN \"lib\";\n:ENDPROC;\n")
	codes := func(name, text string) int {
		uri := writeAndIndex(t, wi, dir, name, text)
		openDocument(s, uri, text)
		_, _, diags, _, _ := s.computeDiagnostics(uri)
		n := 0
		for _, d := range diags {
			if d.Code == "duplicate_procedure" {
				n++
			}
		}
		return n
	}
	const own = ":PROCEDURE Helper;\n:RETURN \"own\";\n:ENDPROC;\n"
	if n := codes("Data Sources/App/Rows.ds", ":INCLUDE Lib.Util;\n:PARAMETERS nA := 1;\n"+own+":RETURN DoProc(\"Helper\");\n"); n != 1 {
		t.Errorf("an SSL data source: %d findings, want 1", n)
	}
	for _, head := range []string{
		":BEGININLINECODE \"Later\";\n:INCLUDE Lib.Util;\n:ENDINLINECODE;\n",
		":IF .T.;\n:INCLUDE Lib.Util;\n:ENDIF;\n",
		":PROCEDURE Setup;\n:INCLUDE Lib.Util;\n:RETURN 0;\n:ENDPROC;\n",
	} {
		if n := codes("Server Scripts/App/C.srvscr", head+own+":RETURN DoProc(\"Helper\");\n"); n != 0 {
			t.Errorf("%q: %d findings, want none", head, n)
		}
	}
}

// [spec feature.rename] — a parent's `Me:Area()` runs a child's override
// on a child object, and the override reads the parent method's own
// variable (the SSL runner: "5", then "Variable [sLabel] is
// undefined!"); so does one a child reaches through `Base:`.
func TestRename_AnOverrideMeRuns(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const shape = ":CLASS Shape;\n:PROCEDURE Area;\n:RETURN 0;\n:ENDPROC;\n:PROCEDURE Describe;\n:DECLARE sLabel;\nsLabel := \"shape\";\n:RETURN LimsString(Me:Area());\n:ENDPROC;\n"
	const poly = ":CLASS Poly;\n:INHERIT Core.Shape;\n:PROCEDURE Area;\n:RETURN Len(sLabel) + nScale;\n:ENDPROC;\n:PROCEDURE Run;\n:DECLARE nScale;\nnScale := 2;\n:RETURN Base:Describe();\n:ENDPROC;\n"
	su := writeAndIndex(t, wi, dir, "Server Scripts/Core/Shape.srvscr", shape)
	pu := writeAndIndex(t, wi, dir, "Server Scripts/Core/Poly.srvscr", poly)
	for _, c := range []struct{ uri, text, at string }{{su, shape, "sLabel;"}, {pu, poly, "nScale;"}} {
		openDocument(s, c.uri, c.text)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(c.uri, c.text, strings.Index(c.text, c.at)), NewName: "zNew"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.at)
		}
	} // A class that does not inherit Lone runs no Me: call of Lone's.
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Other.srvscr", ":CLASS Other;\n:PROCEDURE Area;\n:RETURN nZ;\n:ENDPROC;\n")
	const lone = ":CLASS Lone;\n:PROCEDURE Area;\n:RETURN 0;\n:ENDPROC;\n:PROCEDURE Describe;\n:DECLARE nZ;\nnZ := 1;\n:RETURN Me:Area() + nZ;\n:ENDPROC;\n"
	lu := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lone.srvscr", lone)
	openDocument(s, lu, lone)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(lu, lone, strings.Index(lone, "nZ;")), NewName: "zNew"}); err != nil {
		t.Errorf("nZ in Lone: %v, want the rename", err)
	}
}

// [spec feature.rename] — calls on Me reach an override wherever they
// are written: in a code block, through ExecInternal, in a script a class
// brings in with :INCLUDE (Base there is that class's parent), and to a
// method a child brings in with :INCLUDE. Each rename of `x` broke in the
// SSL runner ("Variable [x] is undefined!").
func TestRename_MeCallsWrittenElsewhere(t *testing.T) {
	const child = ":CLASS B;\n:INHERIT K.A;\n:PROCEDURE Step;\n:RETURN x + 100;\n:ENDPROC;\n"
	const parent = ":CLASS A;\n:PROCEDURE Run;\n:DECLARE x;\nx := 10;\n:RETURN %s;\n:ENDPROC;\n:PROCEDURE Step;\n:RETURN 1;\n:ENDPROC;\n"
	for _, c := range []struct {
		what   string
		files  map[string]string
		rename string // the file whose `x;` is renamed
	}{
		{"Me in a code block", map[string]string{"K/A": fmt.Sprintf(parent, "Eval({|z| Me:Step()}, 1)"), "K/B": child}, "K/A"},
		{"ExecInternal on Me", map[string]string{"K/A": fmt.Sprintf(parent, "ExecInternal(Me, \"step\")"), "K/B": child}, "K/A"},
		{"Me in an included script", map[string]string{
			"K/A":   ":CLASS A;\n:INCLUDE K.Lib;\n:PROCEDURE Step;\n:RETURN 1;\n:ENDPROC;\n",
			"K/Lib": ":PROCEDURE Run;\n:DECLARE x;\nx := 10;\n:RETURN Me:Step();\n:ENDPROC;\n",
			"K/B":   child}, "K/Lib"},
		{"Base in a script a child includes", map[string]string{
			"K/A":   ":CLASS A;\n:PROCEDURE Step;\n:RETURN x + 1;\n:ENDPROC;\n",
			"K/B":   ":CLASS B;\n:INHERIT K.A;\n:INCLUDE K.Lib;\n:PROCEDURE Other;\n:RETURN 0;\n:ENDPROC;\n",
			"K/Lib": ":PROCEDURE Run;\n:DECLARE x;\nx := 10;\n:RETURN Base:Step();\n:ENDPROC;\n"}, "K/Lib"},
		{"an override a child includes", map[string]string{
			"K/A":   ":CLASS A;\n:PROCEDURE Run;\n:DECLARE x;\nx := 10;\n:RETURN Me:LibProc();\n:ENDPROC;\n:PROCEDURE LibProc;\n:RETURN 0;\n:ENDPROC;\n",
			"K/B":   ":CLASS B;\n:INHERIT K.A;\n:INCLUDE K.Lib;\n",
			"K/Lib": ":PROCEDURE LibProc;\n:RETURN x + 1;\n:ENDPROC;\n"}, "K/A"},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		var uri, text string
		for name, body := range c.files {
			u := writeAndIndex(t, wi, dir, "Server Scripts/"+name+".srvscr", body)
			if name == c.rename {
				uri, text = u, body
			}
		}
		openDocument(s, uri, text)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "x;")), NewName: "yy"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.what)
		}
	}
}

// [spec feature.rename] — what a script may run through a call it cannot
// name with one string: a method on what is not a whole name, or a
// dispatch or RunDS whose strings make the target or its start. The SSL
// runner gave "Variable [nK] is undefined!" once the caller's was renamed.
func TestRename_ReachedThroughAnExpression(t *testing.T) {
	const caller = ":PROCEDURE Go;\n:PARAMETERS aObjs, oP;\n:DECLARE nK, sP;\nnK := 5;\n:RETURN %s;\n:ENDPROC;\n"
	const class = ":CLASS K;\n:DECLARE oSelf;\n:PROCEDURE Get;\n:RETURN nK * 2;\n:ENDPROC;\n"
	const lib = ":PROCEDURE Get;\n:RETURN nK * 2;\n:ENDPROC;\n"
	for _, c := range []struct {
		call    string
		refused bool
	}{
		{"aObjs[1]:Get()", true},
		{"oP:oSelf:Get()", true},
		{"IIf(.T., oP, NIL):Get()", true},
		{"ExecInternal(aObjs[1], \"Get\")", true},
		{"ExecInternal((oP), \"Get\")", true},
		{"ExecFunction(\"B.Lib.\" + \"Get\")", true},
		{"ExecFunction((\"B.Lib.Get\"))", true},
		{"ExecFunction(IIf(.T., \"B.Lib.Get\", \"B.Lib.Get\"))", true},
		{"DoProc(\"B.Lib.\" + \"Get\")", true},
		{"ExecFunction(\"B.Lib.\" + sP)", true},
		{"ExecUdf('ExecFunction(\"B.Lib.Get\")')", true},
		{"ExecFunction(\"B.Top\" + \"\")", true},
		// Nothing that may reach K or B: renamed.
		{"ExecFunction(\"C.Other.\" + sP)", false},
		{"ExecFunction(sP)", false},
		{"aObjs[1]:Other()", false},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/A/K.srvscr", class)
		writeAndIndex(t, wi, dir, "Server Scripts/B/Lib.srvscr", lib)
		writeAndIndex(t, wi, dir, "Server Scripts/B/Top.srvscr", ":RETURN nK;\n")
		writeAndIndex(t, wi, dir, "Server Scripts/C/Other.srvscr", ":PROCEDURE Other;\n:RETURN 1;\n:ENDPROC;\n")
		text := fmt.Sprintf(caller, c.call)
		uri := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", text)
		openDocument(s, uri, text)
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "nK :=")), NewName: "nZ"})
		if (err != nil) != c.refused {
			t.Errorf("%s: error %v, want refused %v", c.call, err, c.refused)
		}
	}
	// A script run by a target its strings make, read at its top level:
	// renaming its free read there is refused, as with one string.
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", ":DECLARE nK;\nnK := 5;\n:RETURN ExecFunction(\"B.\" + \"Lib\");\n")
	const top = ":DECLARE a;\na := nK * 2;\n:RETURN a;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/B/Lib.srvscr", top)
	openDocument(s, uri, top)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, top, strings.Index(top, "nK")), NewName: "nZ"}); err == nil {
		t.Error("a free read of a script run by a folded target: accepted, want a refusal")
	}
}

// [spec feature.rename] — a script that runs text it builds may read any
// word of its strings: a caller's variable named in one is refused, and
// so is one LCase's code reaches in another script.
func TestRename_BuiltTextInAScriptRun(t *testing.T) {
	for _, c := range []struct{ caller, lib string }{
		{"ExecFunction(\"B.Lib.Probe\")", ":PROCEDURE Probe;\n:DECLARE s;\ns := \"nK + 1\";\n:RETURN ExecUdf(s);\n:ENDPROC;\n"},
		{"LCase(.T., \"ExecFunction('B.Lib.Probe')\", \"0\")", ":PROCEDURE Probe;\n:RETURN nK + 1;\n:ENDPROC;\n"},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/B/Lib.srvscr", c.lib)
		text := ":PROCEDURE Go;\n:DECLARE nK;\nnK := 5;\n:RETURN " + c.caller + ";\n:ENDPROC;\n"
		uri := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", text)
		openDocument(s, uri, text)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "nK :=")), NewName: "nZ"}); err == nil {
			t.Errorf("%s: accepted, want a refusal", c.caller)
		}
	}
}

// [spec feature.rename] — a refusal names the same script on every
// request, and a name declared in a script this one includes is refused
// for that.
func TestRename_RefusalIsStableAndNamesTheInclude(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Consts.srvscr", ":PUBLIC gLimit;\ngLimit := 3;\n")
	const util = ":INCLUDE Core.Consts;\n:PROCEDURE Fmt;\n:RETURN gLimit;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Util.srvscr", util)
	// Eight scripts run it, so a refusal that named one by map order would
	// change between requests all but by chance.
	for _, f := range []string{"Reports/Main", "Reports/Bom", "Lab/Calc", "Lab/Mix", "Qc/Run", "Qc/Log", "Ops/Day", "Ops/Week"} {
		writeAndIndex(t, wi, dir, "Server Scripts/"+f+".srvscr", ":RETURN ExecFunction(\"Core.Util.Fmt\");\n")
	}
	openDocument(s, uri, util)
	var first string
	for range 6 {
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, util, strings.Index(util, "gLimit;")), NewName: "gCap"})
		if err == nil {
			t.Fatal("accepted, want a refusal")
		}
		if first == "" {
			first = err.Error()
		} else if err.Error() != first {
			t.Errorf("refusal changed: %q, then %q", first, err.Error())
		}
	}
	if !strings.Contains(first, "Core.Consts") || !strings.Contains(first, ":INCLUDE") {
		t.Errorf("refusal %q, want it to name Core.Consts and :INCLUDE", first)
	}
	// Read and declared nowhere: the script named that runs it is the same
	// on every request.
	const bare = ":PROCEDURE Fmt;\n:RETURN gLimit;\n:ENDPROC;\n"
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Util.srvscr", bare)
	openDocument(s, uri, bare)
	named := map[string]bool{}
	for range 40 {
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, bare, strings.Index(bare, "gLimit;")), NewName: "gCap"})
		if err == nil {
			t.Fatal("bare read: accepted, want a refusal")
		}
		named[err.Error()] = true
	}
	if len(named) != 1 {
		t.Errorf("the refusal changed between requests: %v", named)
	}
}

// [spec feature.rename] — a script this one runs that looks up or runs
// text it is given (GetByName(sN), ExecUdf(sN + " * 2")) reads the name a
// string here hands it: the SSL runner fails the renamed run ("Variable
// [nK] is undefined!"). And a variable declared :PUBLIC in a procedure, or
// never declared, is read by a script run from anywhere in the file.
func TestRename_WhatAScriptRunIsHandedOrFinds(t *testing.T) {
	for _, c := range []struct{ main, lib, at string }{
		{":DECLARE nK;\nnK := 3;\n:RETURN ExecFunction(\"Core.Lib.Get\", {\"nK\"});\n", ":PROCEDURE Get;\n:PARAMETERS sN;\n:RETURN GetByName(sN);\n:ENDPROC;\n", "nK :="},
		{":PROCEDURE P0;\n:DECLARE nK1;\nnK1 := 3;\n:RETURN DoProc(\"Core.Lib.Get\", {\"nK\" + \"1\"});\n:ENDPROC;\n:RETURN DoProc(\"P0\");\n", ":PROCEDURE Get;\n:PARAMETERS sN;\n:RETURN ExecUdf(sN + \" * 2\");\n:ENDPROC;\n", "nK1 :="},
		{":PROCEDURE P0;\n:PUBLIC nC;\nnC := 5;\n:RETURN ExecFunction(\"Core.Lib.Get\");\n:ENDPROC;\n:RETURN DoProc(\"P0\");\n", ":PROCEDURE Get;\n:RETURN nC + 1;\n:ENDPROC;\n", "nC :="},
		{"nC := 5;\n:RETURN ExecFunction(\"Core.Lib.Get\");\n", ":PROCEDURE Get;\n:RETURN nC + 1;\n:ENDPROC;\n", "nC :="},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", c.lib)
		uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", c.main)
		openDocument(s, uri, c.main)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, c.main, strings.Index(c.main, c.at)), NewName: "nZz"}); err == nil {
			t.Errorf("%q: accepted, want a refusal", c.main)
		}
	}
}

// [spec feature.rename] — a procedure's own variable renamed to a name a
// script it runs reads without declaring it: the read would find the
// renamed one (the SSL runner: 18 before, 16 after). Refused; a procedure
// that runs no such script is renamed.
func TestRename_AnOwnVariableOverARunScriptsRead(t *testing.T) {
	lib := ":DECLARE n;\nn := 3;\n\n:PROCEDURE Q;\n:PARAMETERS m;\n:RETURN m + n;\n:ENDPROC;\n"
	for main, refused := range map[string]bool{
		":DECLARE r, n;\nn := 8;\nr := DoProc(\"P1\", {1});\n:RETURN r;\n\n:PROCEDURE P1;\n:PARAMETERS b;\nb := b + ExecFunction(\"Core.Lib.Q\", {3});\n:RETURN b;\n:ENDPROC;\n":     true,
		":DECLARE r, n;\nn := 8;\nr := DoProc(\"P1\", {1}) + ExecFunction(\"Core.Lib.Q\", {3});\n:RETURN r;\n\n:PROCEDURE P1;\n:PARAMETERS b;\nb := b + 1;\n:RETURN b;\n:ENDPROC;\n": false,
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", lib)
		uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", main)
		openDocument(s, uri, main)
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, main, strings.Index(main, "b :=")), NewName: "n"})
		if (err != nil) != refused {
			t.Errorf("%q: error %v, want refused %v", main, err, refused)
		}
	}
}

// [spec feature.formatting] — the server formats a data source as one:
// a helper's `:parameters` the builder would take in capitals keeps its
// case.
func TestFormatting_DataSourceHelperParameters(t *testing.T) {
	s := NewSSLServer()
	text := ":PROCEDURE Helper;\n\t:parameters q;\n\t:RETURN q * 2;\n:ENDPROC;\n:PARAMETERS nA := 1;\n\n:RETURN DoProc(\"Helper\", {nA});\n"
	uri := "file:///w/Data%20Sources/T/H.ds"
	openDocument(s, uri, text)
	edits, err := s.handleFormatting(nopContext, &protocol.DocumentFormattingParams{TextDocument: protocol.TextDocumentIdentifier{URI: uri}})
	if err != nil {
		t.Fatal(err)
	}
	for _, e := range edits {
		if strings.Contains(e.NewText, ":PARAMETERS q") {
			t.Errorf("edit %q capitalises the helper's :parameters", e.NewText)
		}
	}
}

// [spec feature.diagnostics_pipeline/A48] — a closed file whose lines end
// with CR alone is read in the lines the client counts: rename edits it,
// and definition finds its procedure, on the line the procedure is on.
func TestClosedFile_LinesEndingInCRAlone(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	lib := writeAndIndex(t, wi, dir, "Server Scripts/B/LibCR.srvscr", "/* helpers;\r:PROCEDURE First;\r:RETURN 0;\r:ENDPROC;\r:PROCEDURE Total;\r:PARAMETERS nA;\r:RETURN nA;\r:ENDPROC;\r")
	main := ":DECLARE n;\nn := ExecFunction(\"B.LibCR.Total\", {1});\n:RETURN n;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main)
	openDocument(s, uri, main)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, main, strings.Index(main, "Total")), NewName: "Grand"})
	if err != nil || edit == nil {
		t.Fatalf("rename: %v %v", edit, err)
	}
	got := edit.Changes[lib]
	if len(got) != 1 || got[0].Range.Start.Line != 4 || got[0].Range.Start.Character != 11 {
		t.Errorf("edits in the CR file: %+v, want one at 4:11", got)
	}
}

// [spec feature.rename] — a script's own variable may not take a name a
// script it runs reads, writes or looks up without declaring it: the SSL
// runner gives 3105 before renaming nD to gE and 3131 after.
func TestRename_AScriptsVariableOverARunScriptsRead(t *testing.T) {
	for _, util := range []string{":PROCEDURE Pe;\n:RETURN gE;\n:ENDPROC;\n", ":PROCEDURE Pe;\n:RETURN IIf(IsDefined(\"gE\"), 1, 2);\n:ENDPROC;\n", ":PROCEDURE Pe;\ngE := 5;\n:RETURN 0;\n:ENDPROC;\n"} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/B/Util.srvscr", util)
		ent := ":DECLARE nD;\nnD := 31;\n:RETURN ExecFunction(\"B.Util.Pe\", {}) + nD * 100;\n"
		uri := writeAndIndex(t, wi, dir, "Server Scripts/B/Ent.srvscr", ent)
		openDocument(s, uri, ent)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, ent, strings.Index(ent, "nD :=")), NewName: "gE"}); err == nil {
			t.Errorf("%q: renaming nD to gE is accepted", util)
		}
		if edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, ent, strings.Index(ent, "nD :=")), NewName: "kZ"}); err != nil || edit == nil {
			t.Errorf("%q: renaming nD to kZ: %v", util, err)
		}
	}
}

// [spec feature.rename] — a code block or `?name?` string passed to a
// procedure of another script reads the name there, which finds that
// procedure's own variable first, whether or not the writer declares it
// (the SSL runner: 54 before, 30 after). Renaming the callee's variable,
// the writer's, or either to the other's name, is refused; a name
// neither has is free for the writer's.
func TestRename_ABlockPassedToAnotherScript(t *testing.T) {
	calc := ":PROCEDURE Pc;\n:PARAMETERS bF;\n:DECLARE nC, nX;\nnC := 53;\nnX := 1;\n:RETURN Eval(bF, nX);\n:ENDPROC;\n"
	for _, main := range []string{
		":DECLARE nC;\nnC := 29;\n:RETURN ExecFunction(\"B.Calc.Pc\", {{|z| nC + z}});\n",
		":DECLARE nC;\nnC := 29;\n:RETURN ExecFunction(\"B.Calc.Pc\", {\"select ?nC? + 1 as v\"});\n",
		":RETURN DoProc(\"Pm\", {});\n:PROCEDURE Pm;\n:DECLARE nC;\nnC := 29;\n:RETURN ExecFunction(\"B.Calc.Pc\", {{|z| nC + z}});\n:ENDPROC;\n",
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		cu := writeAndIndex(t, wi, dir, "Server Scripts/B/Calc.srvscr", calc)
		mu := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main)
		openDocument(s, mu, main)
		rename := func(uri, text, at, to string) error {
			_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, at)), NewName: to})
			return err
		}
		if rename(mu, main, "nC := 29", "zQ") == nil {
			t.Errorf("%q: the writer's nC renamed", main)
		}
		if rename(mu, main, "nC := 29", "nX") == nil {
			t.Errorf("%q: the writer's nC renamed to the callee's nX", main)
		}
		openDocument(s, cu, calc)
		if rename(cu, calc, "nC := 53", "zQ") == nil {
			t.Errorf("%q: the callee's nC renamed", main)
		}
		if rename(cu, calc, "nX := 1", "nC") == nil {
			t.Errorf("%q: the callee's nX renamed to nC", main)
		}
	}
	// The callee's own variable renamed to the name a block passed in
	// reads, which the callee did not have: the SSL runner gives 30
	// before and 2 after.
	{
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		calc := ":PROCEDURE Pc;\n:PARAMETERS bF;\n:DECLARE nX;\nnX := 1;\n:RETURN Eval(bF, nX);\n:ENDPROC;\n"
		cu := writeAndIndex(t, wi, dir, "Server Scripts/B/Calc.srvscr", calc)
		main := ":DECLARE nC;\nnC := 29;\n:RETURN ExecFunction(\"B.Calc.Pc\", {{|z| nC + z}});\n"
		writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main)
		openDocument(s, cu, calc)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(cu, calc, strings.Index(calc, "nX :=")), NewName: "nC"}); err == nil {
			t.Error("the callee's nX renamed to nC, which a block passed in reads")
		}
	}
	// A block that reads a name the callee does not have: the writer's
	// variable is free to take another such name.
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/B/Calc.srvscr", calc)
	main := ":DECLARE nK;\nnK := 29;\n:RETURN ExecFunction(\"B.Calc.Pc\", {{|z| nK + z}});\n"
	mu := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main)
	openDocument(s, mu, main)
	if edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(mu, main, strings.Index(main, "nK :=")), NewName: "zQ"}); err != nil || edit == nil {
		t.Errorf("nK to zQ: %v", err)
	}
}

// [spec feature.rename] — what a rename works out about the scripts this
// one runs lasts that request: a script written after it, while this one
// does not change, is found by the next.
func TestRename_ReadsWhatRunsAgainEachRequest(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	ent := ":DECLARE nD;\nnD := 31;\n:RETURN ExecFunction(\"B.Util.Pe\", {}) + nD * 100;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/B/Ent.srvscr", ent)
	openDocument(s, uri, ent)
	at := placeOf(uri, ent, strings.Index(ent, "nD :="))
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "gE"}); err != nil {
		t.Fatalf("before Util is written: %v", err)
	}
	writeAndIndex(t, wi, dir, "Server Scripts/B/Util.srvscr", ":PROCEDURE Pe;\n:RETURN gE;\n:ENDPROC;\n")
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "gE"}); err == nil {
		t.Error("after Util reads gE: accepted")
	}
}

// [spec feature.syntax_tree/A1] — a byte-order mark the client keeps is an
// encoding mark, no code: it lies before the first piece, as whitespace
// may, and the first statement starts after it.
func TestSyntaxTree_AKeptByteOrderMark(t *testing.T) {
	s := NewSSLServer()
	uri := "file:///w/Mark.srvscr"
	openDocument(s, uri, "\uFEFF:DECLARE a;\n")
	var tree SyntaxTreeResult
	callCustom(t, s, MethodSyntaxTree, SyntaxTreeParams{TextDocument: TextDocumentIdentifier{URI: uri}}, &tree)
	if len(tree.Nodes) != 1 || tree.Nodes[0].Range.Start.Character != 1 {
		t.Errorf("nodes %+v, want one statement after the mark", tree.Nodes)
	}
}

// [spec feature.rename] — a read before the script's or the procedure's
// :DECLARE of the name, or in a branch the :DECLARE is not in, takes it
// from what runs the code. Renaming it is refused when another script
// runs the script, or a procedure that calls the reader, directly or not
// (the SSL runner: 5 before, "Variable [zz] is undefined!" after).
func TestRename_AReadBeforeItsDeclareInARunScript(t *testing.T) {
	for _, c := range []struct{ main, run, rel, at string }{
		{":DECLARE a, res;\na := 5;\nres := ExecFunction(\"B.Run\");\n:RETURN res;\n", ":DECLARE res;\nres := a;\n:DECLARE a;\na := 23;\n:RETURN res;\n", "Server Scripts/B/Run.srvscr", "a :="},
		{":DECLARE a, res;\na := 5;\nres := ExecFunction(\"B.Run\");\n:RETURN res;\n", ":DECLARE res;\n:IF .F.;\n:DECLARE a;\na := 1;\n:ELSE;\nres := a;\n:ENDIF;\n:RETURN res;\n", "Server Scripts/B/Run.srvscr", "a :="},
		{":DECLARE d, res;\nd := 41;\nres := ExecFunction(\"B.Lib.Q1\");\n:RETURN res;\n", ":PROCEDURE Q1;\n:RETURN DoProc(\"Q2\");\n:ENDPROC;\n\n:PROCEDURE Q2;\n:DECLARE res;\nres := d;\n:DECLARE d;\nd := 7;\n:RETURN res;\n:ENDPROC;\n", "Server Scripts/B/Lib.srvscr", "d :="},
		{":DECLARE d, res;\nd := 41;\nres := ExecFunction(\"B.Lib\");\n:RETURN res;\n", ":RETURN DoProc(\"Q2\");\n\n:PROCEDURE Q2;\n:DECLARE res;\nres := d;\n:DECLARE d;\nd := 7;\n:RETURN res;\n:ENDPROC;\n", "Server Scripts/B/Lib.srvscr", "d :="},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", c.main)
		uri := writeAndIndex(t, wi, dir, c.rel, c.run)
		openDocument(s, uri, c.run)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, c.run, strings.Index(c.run, c.at)), NewName: "zz"}); err == nil {
			t.Errorf("%q: accepted", c.run)
		}
	}
	// Declared before every read: its own, and free to rename.
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", ":DECLARE a, res;\na := 5;\nres := ExecFunction(\"B.Run\");\n:RETURN res;\n")
	run := ":DECLARE res, a;\na := 23;\nres := a;\n:RETURN res;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/B/Run.srvscr", run)
	openDocument(s, uri, run)
	if edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, run, strings.Index(run, "a :=")), NewName: "zz"}); err != nil || edit == nil {
		t.Errorf("declared first: %v", err)
	}
}

// [spec feature.rename] — code that runs where it is run, not where it
// is written (a code block, a region or inline-code body ExecUdf runs, a
// string of code), makes its calls from the procedure that runs it: a
// procedure's own variable may not be renamed when such code calls a
// script that reads the name, nor take a name such a script reads (the
// SSL runner: 6 before, "Variable [nK] is undefined!" after; 106 before,
// 11 after).
func TestRename_CallsOfCodeWrittenElsewhere(t *testing.T) {
	lib := ":PROCEDURE Read;\n:PARAMETERS x;\n:RETURN x + nK;\n:ENDPROC;\n"
	use := func(run string) string {
		return "\n:PROCEDURE Use;\n:PARAMETERS b;\n:DECLARE nK;\nnK := 5;\n:RETURN " + run + ";\n:ENDPROC;\n"
	}
	call := `ExecFunction("Other.Lib.Read", {1})`
	for name, text := range map[string]string{
		"block in the script":  ":DECLARE gBlk, nOut;\ngBlk := {|x| ExecFunction(\"Other.Lib.Read\", {x})};\nnOut := DoProc(\"Use\", {NIL});\n:RETURN nOut;\n" + use("Eval(gBlk, 1)"),
		"block passed in":      ":DECLARE nOut;\nnOut := DoProc(\"Use\", {{|x| ExecFunction(\"Other.Lib.Read\", {x})}});\n:RETURN nOut;\n" + use("Eval(b, 1)"),
		"block made elsewhere": ":DECLARE nOut;\nnOut := DoProc(\"Use\", {DoProc(\"Make\")});\n:RETURN nOut;\n:PROCEDURE Make;\n:RETURN {|x| ExecFunction(\"Other.Lib.Read\", {x})};\n:ENDPROC;\n" + use("Eval(b, 1)"),
		"data source in block": ":DECLARE nOut;\nnOut := DoProc(\"Use\", {{|x| RunDS(\"Other.Q\", {x})}});\n:RETURN nOut;\n" + use("Eval(b, 1)"),
		"region":               ":REGION R1;\n" + call + "\n:ENDREGION;\n:RETURN DoProc(\"Use\", {NIL});\n" + use(`ExecUdf(GetRegion("R1"))`),
		"inline code":          ":BEGININLINECODE C1;\n" + call + "\n:ENDINLINECODE;\n:RETURN DoProc(\"Use\", {NIL});\n" + use(`ExecUdf(GetInlineCode("C1"))`),
		"string in a variable": ":DECLARE gCode;\ngCode := \"" + strings.ReplaceAll(call, `"`, "'") + "\";\n:RETURN DoProc(\"Use\", {gCode});\n" + use("ExecUdf(b)"),
		"call in SQL":          ":RETURN DoProc(\"Use\", {NIL});\n" + use("SQLExecute(\"select ?"+strings.ReplaceAll(call, `"`, "'")+"? as y\")"),
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/Other/Lib.srvscr", lib)
		writeAndIndex(t, wi, dir, "Data Sources/Other/Q.ds", ":PARAMETERS x := 0;\n:RETURN x + nK;\n")
		uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Blk.srvscr", text)
		openDocument(s, uri, text)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "nK := 5")), NewName: "nQ"}); err == nil {
			t.Errorf("%s: nK renamed", name)
		}
		// The other way: Use's own nZ may not take the name nK.
		other := ":DECLARE nK;\nnK := 100;\n" + strings.Replace(text, ":DECLARE nK;\nnK := 5;", ":DECLARE nZ;\nnZ := 5;", 1)
		openDocument(s, uri, other)
		if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, other, strings.Index(other, "nZ := 5")), NewName: "nK"}); err == nil {
			t.Errorf("%s: nZ renamed to nK", name)
		}
	}
}

// [spec feature.rename/A43] — a method of a class is not renamed to the
// name of a method a class inheriting it has, at any depth: on that
// class's objects its own method takes the calls, `Me:Moo()` in the
// parent among them ("walk!" where it gave "moo!").
func TestHandleRename_AParentMethodToAChildsName(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const animal = ":CLASS Animal;\n:PROCEDURE Moo;\n:RETURN \"moo\";\n:ENDPROC;\n:PROCEDURE Feed;\n:RETURN Me:Moo() + \"!\";\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Farm/Animal.srvscr", animal)
	writeAndIndex(t, wi, dir, "Server Scripts/Farm/Cow.srvscr", ":CLASS Cow;\n:INHERIT Farm.Animal;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/Farm/Calf.srvscr", ":CLASS Calf;\n:INHERIT Farm.Cow;\n:PROCEDURE Walk;\n:RETURN \"walk\";\n:ENDPROC;\n")
	openDocument(s, uri, animal)
	rename := func(newName string) error {
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, animal, strings.Index(animal, "Moo;")+1), NewName: newName})
		return err
	}
	if err := rename("Walk"); err == nil || !strings.Contains(err.Error(), "Calf") {
		t.Errorf("to a grandchild's method: %v, want the refusal", err)
	}
	if err := rename("Low"); err != nil {
		t.Errorf("to a free name: %v, want the rename", err)
	}
}

// [spec feature.rename] — a 3-part call naming a script that brings the
// procedure in with :INCLUDE from another category is the procedure's
// call: the SSL runner runs `Reports.Top.Limit` where `Reports/Top`
// includes `Core.Base`, so rename edits it.
func TestHandleRename_ACallThroughAnIncludeFromAnotherCategory(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const base = ":PROCEDURE Limit;\n:RETURN 7;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Base.srvscr", base)
	writeAndIndex(t, wi, dir, "Server Scripts/Reports/Top.srvscr", ":INCLUDE Core.Base;\n")
	use := writeAndIndex(t, wi, dir, "Server Scripts/Lab/Use.srvscr", ":RETURN ExecFunction(\"Reports.Top.Limit\");\n")
	openDocument(s, uri, base)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, base, strings.Index(base, "Limit")+1), NewName: "Cap"})
	if err != nil {
		t.Fatal(err)
	}
	if edit == nil || len(edit.Changes[protocol.DocumentUri(use)]) != 1 {
		t.Errorf("the call through the include: %+v, want one edit in Use", edit)
	}
}

// [spec feature.rename] — a procedure's parameter is its own: renamed to
// a variable of a script that includes it, the two stay apart (the SSL
// runner gives 15 before and after). A procedure it runs that reads the
// new name free would read the parameter (7 before, 3 after), so that
// stays refused.
func TestHandleRename_AParameterToANameOfAnIncluder(t *testing.T) {
	for _, c := range []struct {
		lib    string
		refuse bool
	}{
		{":PROCEDURE Twice;\n:PARAMETERS nV;\n:RETURN nV * 2;\n:ENDPROC;\n", false},
		{":PROCEDURE Twice;\n:PARAMETERS nV;\n:RETURN nV * 2 + DoProc(\"Peek\");\n:ENDPROC;\n:PROCEDURE Peek;\n:RETURN nTotal;\n:ENDPROC;\n", true},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", c.lib)
		writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", ":INCLUDE Core.Lib;\n:DECLARE nTotal;\nnTotal := 5;\n:RETURN DoProc(\"Twice\", {nTotal}) + nTotal;\n")
		openDocument(s, uri, c.lib)
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, c.lib, strings.Index(c.lib, "nV;")+1), NewName: "nTotal"})
		if (err != nil) != c.refuse {
			t.Errorf("%q: %v, want refused %v", c.lib, err, c.refuse)
		}
	}
}

// [spec feature.rename] — a code block's own parameter is read nowhere
// else: renamed to a parameter of the procedure the block is passed to,
// it stays the block's (the SSL runner gives "8x!" before and after). A
// free read in a passed block stays refused.
func TestHandleRename_ABlockParameterOfABlockPassedOn(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/H.srvscr", ":PROCEDURE Run;\n:PARAMETERS fnIn, sTag;\n:RETURN Eval(fnIn, 4);\n:ENDPROC;\n")
	const main = ":DECLARE fn, n;\nn := 2;\nfn := {|a| a * n};\n:RETURN ExecFunction(\"Core.H.Run\", {fn, 100});\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", main)
	openDocument(s, uri, main)
	rename := func(at int, newName string) error {
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, main, at), NewName: newName})
		return err
	}
	if err := rename(strings.Index(main, "|a|")+1, "sTag"); err != nil {
		t.Errorf("the block's parameter: %v, want the rename", err)
	}
	if err := rename(strings.Index(main, "* n}")+2, "sTag"); err == nil {
		t.Error("a free read in the passed block: renamed, want the refusal")
	}
}

// [spec feature.rename] — a new name that is no user name is refused with
// no edits and its own reason, also where a script run from here uses
// `Me:`: no other check gives its reason first.
func TestHandleRename_ToMeWhereARunScriptUsesMe(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/K.srvscr", ":CLASS K;\n:DECLARE n;\n:PROCEDURE Get;\n:RETURN Me:n;\n:ENDPROC;\n")
	const main = ":DECLARE nA, o;\nnA := 1;\no := CreateUdObject(\"Core.K\");\n:RETURN nA;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", main)
	openDocument(s, uri, main)
	for _, name := range []string{"Me", "base", "Constructor"} {
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, main, strings.Index(main, "nA")+1), NewName: name})
		if edit != nil || err == nil || !strings.Contains(err.Error(), "is not a name rename gives") {
			t.Errorf("%s: %+v, %v; want no edits and the reason", name, edit, err)
		}
	}
}

// [spec feature.rename] — a procedure's parameter renamed to a name that
// a script it includes reads without declaring, in a procedure this one
// calls, would be found there (the SSL runner: 47 before, 63 after): the
// rename is refused.
func TestHandleRename_AParameterToANameAnIncludedProcedureReads(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/F/Lib.srvscr", ":PROCEDURE Q;\n:PARAMETERS m;\n:RETURN m + k;\n:ENDPROC;\n")
	const main = ":INCLUDE F.Lib;\n:DECLARE r, k;\nk := 5;\nr := DoProc(\"P1\", {k});\n:RETURN r;\n:PROCEDURE P1;\n:PARAMETERS n;\nn := n + ExecFunction(\"F.Lib.Q\", {1});\n:RETURN n;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/F/M.srvscr", main)
	openDocument(s, uri, main)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, main, strings.Index(main, "n;")), NewName: "k"}); err == nil {
		t.Error("renamed, want the refusal")
	}
}

// [spec feature.rename] — a 1-part call in a script that includes the
// procedure's, at any level, is the procedure's call (the SSL runner: 3
// before, "Invalid method: Total" after a rename that left it): rename
// edits it. One in a script that defines the name itself is left, and
// said.
func TestHandleRename_AOnePartCallInAnIncluder(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const util = ":PROCEDURE Total;\n:PARAMETERS nA, nB;\n:RETURN nA + nB;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Util.srvscr", util)
	report := writeAndIndex(t, wi, dir, "Server Scripts/Rpt/Report.srvscr", ":INCLUDE Core.Util;\n:DECLARE n;\nn := DoProc(\"Total\", {1, 2});\n:RETURN n;\n")
	other := writeAndIndex(t, wi, dir, "Server Scripts/Rpt/Other.srvscr", ":INCLUDE Rpt.Report;\n:PROCEDURE Go;\n:RETURN DoProc(\"Total\", {4, 6});\n:ENDPROC;\n")
	const loneText = ":RETURN DoProc(\"Total\", {1, 1});\n"
	lone := writeAndIndex(t, wi, dir, "Server Scripts/Rpt/Lone.srvscr", loneText)
	openDocument(s, lone, loneText)
	openDocument(s, uri, util)
	changes, left := s.crossFileRename(uri, "Total", "Sum")
	for _, u := range []string{report, other} {
		if len(changes[u]) != 1 || changes[u][0].NewText != "Sum" {
			t.Errorf("%s: %+v, want the call renamed", u, changes[u])
		}
	}
	if len(changes[lone]) != 0 || len(left) != 0 {
		t.Errorf("a script that does not include it: %+v, left %v", changes[lone], left)
	}
}

// [spec feature.rename/A39] — a dotted target that names a script, not a
// procedure (`ExecFunction("Core.Lib")`), is no rename subject: prepare
// rename refuses, and rename says why.
func TestPrepareRename_ATargetThatNamesAScript(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", ":RETURN 4;\n")
	const main = ":DECLARE n;\nn := ExecFunction(\"Core.Lib\");\n:RETURN n;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/App/Main.srvscr", main)
	openDocument(s, uri, main)
	at := placeOf(uri, main, strings.Index(main, "Lib\"")+1)
	if got, err := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: at}); got != nil || err != nil {
		t.Errorf("prepare: %+v, %v; want a refusal", got, err)
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "Lab"}); err == nil || !strings.Contains(err.Error(), "names a script") {
		t.Errorf("rename: %v, want the reason", err)
	}
}

// [spec feature.rename] — a one-part ExecFunction name is a script's,
// never a procedure's: renaming the procedure `Total` leaves
// `ExecFunction("Total")` as written, in an includer and in its own file
// (the SSL runner: it runs the script `Total`, 99, beside DoProc's 3).
func TestHandleRename_AOnePartExecFunctionNamesAScript(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const lib = ":PROCEDURE Total;\n:RETURN 3;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", lib)
	writeAndIndex(t, wi, dir, "Server Scripts/App/Total.srvscr", ":RETURN 99;\n")
	const inc = ":INCLUDE Core.Lib;\n:RETURN {DoProc(\"Total\"), ExecFunction(\"Total\")};\n"
	includer := writeAndIndex(t, wi, dir, "Server Scripts/Core/I1x.srvscr", inc)
	openDocument(s, uri, lib)
	openDocument(s, includer, inc)
	changes, left := s.crossFileRename(uri, "Total", "Sum")
	if len(changes[includer]) != 1 || changes[includer][0].Range.Start.Character != strings.Index(inc[strings.Index(inc, "\n")+1:], "Total") || len(left) != 0 {
		t.Errorf("includer: %+v, left %v; want only the DoProc call renamed", changes[includer], left)
	}

	const own = ":PROCEDURE Total;\n:RETURN 3;\n:ENDPROC;\n:RETURN {DoProc(\"Total\"), ExecFunction(\"Total\")};\n"
	ownURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Own.srvscr", own)
	openDocument(s, ownURI, own)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(ownURI, own, strings.Index(own, "Total")), NewName: "Sum"})
	if err != nil || edit == nil {
		t.Fatalf("own file: %+v, %v", edit, err)
	}
	got := 0
	for _, e := range edit.Changes[protocol.DocumentUri(ownURI)] {
		got++
		if e.Range.Start.Line == 3 && e.Range.Start.Character > protocol.UInteger(strings.Index(own[strings.LastIndex(own[:len(own)-1], "\n")+1:], "Exec")) {
			t.Errorf("own file: the ExecFunction target was renamed: %+v", e)
		}
	}
	if got != 2 {
		t.Errorf("own file: %d edits, want the header and the DoProc call", got)
	}
}

// [spec feature.rename] — a script's own variable that a procedure of it
// reads, called by the script's code after the script declares the name,
// is the script's, though another script runs it: the SSL runner gives 4
// before and after the rename. A call before the :DECLARE reads the
// caller's (8 before, "Variable [Zq9] is undefined!" after): refused; so
// is one where only a procedure that has not run declares it :PUBLIC,
// one made from a code block before the :DECLARE, and one a Branch may
// jump over the :DECLARE to (18 and 8 before, undefined after).
func TestHandleRename_AScriptVariableItsProcedureReads(t *testing.T) {
	for _, c := range []struct {
		main   string
		accept bool
	}{
		{":PARAMETERS nIn;\n:RETURN DoProc(\"Local\");\n:PROCEDURE Local;\n:RETURN nIn + 1;\n:ENDPROC;\n", true},
		{":DECLARE nIn;\nnIn := 3;\n:RETURN DoProc(\"Local\");\n:PROCEDURE Local;\n:RETURN nIn + 1;\n:ENDPROC;\n", true},
		{":PUBLIC nIn;\nnIn := 1;\n:RETURN DoProc(\"Local\");\n:PROCEDURE Local;\n:RETURN nIn + 1;\n:ENDPROC;\n", true},
		{":PROCEDURE Local;\n:RETURN nIn + 1;\n:ENDPROC;\n:DECLARE x;\nx := DoProc(\"Local\");\n:DECLARE nIn;\nnIn := 3;\n:RETURN x;\n", false},
		{":PROCEDURE Init;\n:PUBLIC nIn;\nnIn := 1;\n:ENDPROC;\n:PROCEDURE Local;\n:RETURN nIn + 1;\n:ENDPROC;\n:RETURN DoProc(\"Local\");\n", false},
		{":PROCEDURE Local;\n:RETURN nIn * 2;\n:ENDPROC;\n:DECLARE r;\nr := Eval({|z| DoProc(\"Local\")}, 1);\n:DECLARE nIn;\nnIn := 5;\n:RETURN r + DoProc(\"Local\");\n", false},
		{":PROCEDURE Local;\n:RETURN nIn * 2;\n:ENDPROC;\n:DECLARE r;\nBranch(\"LABEL SKIP\");\n:DECLARE nIn;\nnIn := 5;\n:LABEL SKIP;\nr := DoProc(\"Local\");\n:RETURN r;\n", false},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/Rep/Caller.srvscr", ":RETURN ExecFunction(\"Rep.Main\", {3});\n")
		m := writeAndIndex(t, wi, dir, "Server Scripts/Rep/Main.srvscr", c.main)
		openDocument(s, m, c.main)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(m, c.main, strings.Index(c.main, "nIn")), NewName: "Zq9"})
		if c.accept && (err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(m)]) != strings.Count(c.main, "nIn")) {
			t.Errorf("%q: %+v, %v; want every nIn renamed", c.main, edit, err)
		}
		if !c.accept && err == nil {
			t.Errorf("%q: accepted, want a refusal", c.main)
		}
	}
}

// [spec feature.rename] — a procedure of a script a class includes is a
// method of the class: rename does not edit `o:Total()`, and names it as
// a call left (the SSL runner: [3, 3] before, "Method not found: Total"
// after).
func TestHandleRename_AMemberCallOfAClassThatIncludesIt(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const lib = ":PROCEDURE Total;\n:RETURN 3;\n:ENDPROC;\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lib.srvscr", lib)
	writeAndIndex(t, wi, dir, "Server Scripts/Core/ClsInc.srvscr", ":CLASS ClsInc;\n:INCLUDE Core.Lib;\n:PROCEDURE Get;\n:RETURN DoProc(\"Total\");\n:ENDPROC;\n")
	use := writeAndIndex(t, wi, dir, "Server Scripts/Core/UseCls.srvscr", ":DECLARE o;\no := CreateUdObject(\"Core.ClsInc\");\n:RETURN {o:Get(), o:Total()};\n")
	openDocument(s, uri, lib)
	changes, left := s.crossFileRename(uri, "Total", "Sum")
	if len(changes[use]) != 0 || left[use] != 1 {
		t.Errorf("the member call: edits %+v, left %v; want it left and named", changes[use], left)
	}
	if msg := s.callsLeftMessage("Total", left); !strings.Contains(msg, "a class that includes it") || !strings.Contains(msg, "UseCls") {
		t.Errorf("message: %s", msg)
	}
}

// [spec feature.rename/A44] — a dotted target that may name a script or a
// procedure says so: `ExecFunction("Core.Total")` beside a script
// Core.Total and a procedure Total of a script Core.
func TestHandleRename_ATargetThatMayBeAScriptOrAProcedure(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Core/Total.srvscr", ":RETURN 99;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/X/Core.srvscr", ":PROCEDURE Total;\n:RETURN 3;\n:ENDPROC;\n")
	const main = ":RETURN ExecFunction(\"Core.Total\");\n"
	m := writeAndIndex(t, wi, dir, "Server Scripts/App/Main.srvscr", main)
	openDocument(s, m, main)
	_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(m, main, strings.Index(main, "Total")), NewName: "Sum"})
	if err == nil || !strings.Contains(err.Error(), "1 script and 1 procedure") {
		t.Errorf("rename: %v, want the script and the procedure counted", err)
	}
}

// [spec feature.hover] [spec feature.call_graph] — a one-part
// ExecFunction name is a script's, never a procedure's (the SSL runner):
// hover shows nothing of the procedure, and the call graph draws the call
// unresolved; a one-part DoProc keeps both.
func TestHover_AOnePartExecFunction(t *testing.T) {
	s := NewSSLServer()
	const doc = ":PROCEDURE Calc;\n:RETURN 3;\n:ENDPROC;\nx := ExecFunction(\"Calc\");\ny := DoProc(\"Calc\");\n"
	openDocument(s, testURI, doc)
	if got := hoverText(t, s, positionOf(t, doc, "Calc\");\ny", 1)); strings.Contains(got, "Calc") {
		t.Errorf("ExecFunction: %q, want no procedure", got)
	}
	if got := hoverText(t, s, positionOf(t, doc, "Calc\");\n", 2)); !strings.Contains(got, "Calc") {
		t.Errorf("DoProc: %q, want the procedure", got)
	}
}

func TestCallGraph_AOnePartExecFunction(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	uri := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", ":PROCEDURE Calc;\n:RETURN 3;\n:ENDPROC;\n:PROCEDURE Go;\n:RETURN {ExecFunction(\"Calc\"), DoProc(\"Calc\")};\n:ENDPROC;\n")
	var g CallGraphResult
	callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
	seen := 0
	for _, e := range g.Edges {
		if e.Target != "Calc" {
			continue
		}
		seen++
		if e.Kind == "ExecFunction" && e.Resolved || e.Kind == "DoProc" && (!e.Resolved || e.To != procedureID(uri, "Calc")) {
			t.Errorf("edge %+v", e)
		}
	}
	if seen != 2 {
		t.Errorf("%d edges to Calc, want 2: %+v", seen, g.Edges)
	}
}

// [spec diag.duplicate_procedure] — a :PROCEDURE name keeps its dot:
// `Shared.X` in an included script clashes with `shared.x` here (the SSL
// runner: "Duplicate procedure shared.x"), and not with `shared` (it
// runs, 1).
func TestDuplicateProcedure_ADottedNameInAnIncludedScript(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/T/Lib2.srvscr", ":PROCEDURE Shared.X;\n:RETURN 1;\n:ENDPROC;\n")
	for text, want := range map[string]int{
		":INCLUDE T.Lib2;\n:PROCEDURE shared.x;\n:RETURN 2;\n:ENDPROC;\n:RETURN 1;\n": 1,
		":INCLUDE T.Lib2;\n:PROCEDURE shared;\n:RETURN 2;\n:ENDPROC;\n:RETURN 1;\n":   0,
	} {
		uri := writeAndIndex(t, wi, dir, "Server Scripts/T/Main.srvscr", text)
		openDocument(s, uri, text)
		_, _, diags, _, _ := s.computeDiagnostics(uri)
		got := 0
		for _, d := range diags {
			if d.Code == "duplicate_procedure" {
				got++
			}
			if d.Code == "dot_property_access" {
				t.Errorf("%q: %s", text, d.Message)
			}
		}
		if got != want {
			t.Errorf("%q: %d duplicate_procedure, want %d", text, got, want)
		}
	}
}

// [spec feature.rename] — a one-part ExecFunction name runs the script of
// that name, in any category: a rename of a variable it reads without
// declaring, from either side, is refused (the SSL runner: 6 before,
// "Variable [nRate] is undefined!" after renaming in Main alone).
func TestHandleRename_AScriptAOnePartExecFunctionRuns(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const main = ":DECLARE nRate;\nnRate := 3;\n:RETURN ExecFunction(\"Helper\", {2});\n"
	const helper = ":PARAMETERS nQ;\n:RETURN nQ * nRate;\n"
	m := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", main)
	h := writeAndIndex(t, wi, dir, "Server Scripts/Lab/Helper.srvscr", helper)
	openDocument(s, m, main)
	openDocument(s, h, helper)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(m, main, strings.Index(main, "nRate")), NewName: "nPace"}); err == nil {
		t.Error("from Main: accepted, want a refusal")
	}
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(h, helper, strings.Index(helper, "nRate")), NewName: "nPace"}); err == nil {
		t.Error("from Helper: accepted, want a refusal")
	}
}

// [spec feature.rename] — a code block or `?name?` string runs where it
// is evaluated and reads the variable of the name it finds there: one
// returned up to a script that runs this one, passed down into a script's
// own code, or crossing :INCLUDE refuses the rename on either side (the
// SSL runner: 200 before and "Variable [nZ] is undefined!" after renaming
// Helper; 6 before and 200 after renaming Lib). So does a script run by
// a one-part ExecFunction target of more than one string. A block that
// never leaves a lone script is renamed.
func TestHandleRename_BlocksThatCrossScripts(t *testing.T) {
	type file struct{ path, text string }
	for _, c := range []struct {
		what  string
		files []file
	}{
		{"returned up", []file{{"Lab/Helper", ":DECLARE nK;\nnK := 3;\n:RETURN {|v| nK * 2};\n"}, {"Core/Main", ":DECLARE nK, x;\nnK := 100;\nx := Eval(ExecFunction(\"Lab.Helper\"), 1);\n:RETURN x;\n"}}},
		{"returned up, one part", []file{{"Lab/Helper", ":DECLARE nK;\nnK := 3;\n:RETURN {|v| nK * 2};\n"}, {"Core/Main", ":DECLARE nK, x;\nnK := 100;\nx := Eval(ExecFunction(\"Helper\"), 1);\n:RETURN x;\n"}}},
		{"through :INCLUDE", []file{{"Core/Lib", ":PROCEDURE Run;\n:PARAMETERS b;\n:DECLARE nK;\nnK := 3;\n:RETURN Eval(b, 1);\n:ENDPROC;\n"}, {"Core/Main", ":INCLUDE Core.Lib;\n:DECLARE nK, x;\nnK := 100;\nx := DoProc(\"Run\", {{|v| nK * 2}});\n:RETURN x;\n"}}},
		{"passed down to a script's own", []file{{"Lab/Helper", ":PARAMETERS b;\n:DECLARE nK;\nnK := 3;\n:RETURN Eval(b, 1);\n"}, {"Core/Main", ":DECLARE nK, x;\nnK := 100;\nx := ExecFunction(\"Lab.Helper\", {{|v| nK * 2}});\n:RETURN x;\n"}}},
		{"a one-part target of two strings", []file{{"Lab/Helper", ":PARAMETERS n;\n:DEFAULT n, 2;\n:RETURN n * nK;\n"}, {"Core/Main", ":DECLARE nK, x;\nnK := 5;\nx := ExecFunction((\"Helper\"), {2});\n:RETURN x;\n"}}},
		{"a one-part target joined of pieces", []file{{"Lab/Helper", ":PARAMETERS n;\n:DEFAULT n, 2;\n:RETURN n * nK;\n"}, {"Core/Main", ":DECLARE nK, x;\nnK := 5;\nx := ExecFunction(\"Help\" + \"er\", {2});\n:RETURN x;\n"}}},
	} {
		// With every file open, and with the renamed one alone open and
		// the others known from the index.
		for _, alone := range []bool{false, true} {
			for _, f := range c.files {
				s := NewSSLServer()
				wi, dir := newResolverIndex(t)
				s.workspaceIndex = wi
				uris := map[string]string{}
				for _, g := range c.files {
					uris[g.path] = writeAndIndex(t, wi, dir, "Server Scripts/"+g.path+".srvscr", g.text)
					if !alone || g.path == f.path {
						openDocument(s, uris[g.path], g.text)
					}
				}
				if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[f.path], f.text, strings.Index(f.text, "nK")), NewName: "nZ"}); err == nil {
					t.Errorf("%s: renaming in %s (alone open %v) accepted, want a refusal", c.what, f.path, alone)
				}
			}
		}
	}
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const lone = ":DECLARE nK, a;\nnK := 1;\na := {1, 2};\nAEval(a, {|x| nK += x});\n:RETURN nK;\n"
	u := writeAndIndex(t, wi, dir, "Server Scripts/Core/Lone.srvscr", lone)
	openDocument(s, u, lone)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(u, lone, strings.Index(lone, "nK")), NewName: "nZ"})
	if err != nil || edit == nil || len(edit.Changes[protocol.DocumentUri(u)]) != strings.Count(lone, "nK") {
		t.Errorf("a lone script: %+v, %v; want every nK renamed", edit, err)
	}
}

// [spec feature.rename] — a one-part ExecFunction target of more than one
// string names a script, not the procedure: renaming the procedure counts
// it among no calls left (the SSL runner runs the script `Total`, 103,
// before and after).
func TestHandleRename_ALooseOnePartExecFunctionIsNoCallLeft(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/Lab/Total.srvscr", ":RETURN 103;\n")
	for _, call := range []string{`ExecFunction(("Total"), {1, 2})`, `ExecFunction("Tot" + "al", {1, 2})`, `ExecFunction(IIf(.T., "Total", "X"), {1, 2})`} {
		text := ":PROCEDURE Total;\n:PARAMETERS a, b;\n:RETURN a + b;\n:ENDPROC;\n:RETURN " + call + ";\n"
		uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", text)
		openDocument(s, uri, text)
		if _, left := s.crossFileRename(uri, "Total", "Sum"); len(left) != 0 {
			t.Errorf("%s: left %v, want none", call, left)
		}
	}
	text := ":PROCEDURE Total;\n:PARAMETERS a, b;\n:RETURN a + b;\n:ENDPROC;\n:RETURN DoProc((\"Total\"), {1, 2});\n"
	uri := writeAndIndex(t, wi, dir, "Server Scripts/Core/Main.srvscr", text)
	openDocument(s, uri, text)
	if _, left := s.crossFileRename(uri, "Total", "Sum"); left[uri] != 1 {
		t.Errorf("DoProc((\"Total\")): left %v, want it counted", left)
	}
}

// [spec feature.rename] — a variable after a unary plus is the variable:
// rename from `+nK` leaves a member `o:nK` alone, as rename from the
// parameter does (the SSL runner: 7 before, and after renaming nK alone).
func TestHandleRename_AVariableAfterAUnaryPlus(t *testing.T) {
	const text = ":PROCEDURE Calc;\n:PARAMETERS nK;\n:DECLARE r, o;\no := CreateUdObject(\"Zoo.Box\");\no:nK := 5;\nr := 1 + +nK;\n:RETURN o:Get() + r;\n:ENDPROC;\n"
	s := NewSSLServer()
	uri := "file:///w/Calc.srvscr"
	openDocument(s, uri, text)
	for _, at := range []int{strings.Index(text, "nK;"), strings.Index(text, "+nK") + 1} {
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, at), NewName: "nZ"})
		if err != nil || edit == nil {
			t.Fatalf("at %d: %v", at, err)
		}
		if got := len(edit.Changes[protocol.DocumentUri(uri)]); got != 2 {
			t.Errorf("at %d: %d edits, want the parameter and the read only", at, got)
		}
	}
}

// [spec feature.rename] — a variable may not take the name a code block
// or `?name?` string passed in from another file reads: the block would
// read it where it runs (the SSL runner: 7 before, 2 after). Passed in
// through :INCLUDE, a run of the script, a script between, or a method of
// a class; and a block here may not be handed to a block parameter of the
// new name in a script it runs. A script nothing runs, or a name no
// passed block reads, is renamed.
func TestHandleRename_ANewNameAPassedInBlockReads(t *testing.T) {
	const ap = ":PROCEDURE Ap;\n:PARAMETERS b;\n:DECLARE k;\nk := 1;\n:RETURN Eval(b, k);\n:ENDPROC;\n"
	type file struct{ path, text string }
	type rename struct{ path, from, to string }
	for _, c := range []struct {
		what  string
		files []file
		r     rename
		ok    bool
	}{
		{"through :INCLUDE", []file{{"A/Main", ":INCLUDE A.Inc;\n:DECLARE v1;\nv1 := 6;\n:RETURN DoProc(\"Ap\", {{|x| x + v1}});\n"}, {"A/Inc", ap}}, rename{"A/Inc", "k :=", "v1"}, false},
		{"a script's own", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Sc\", {{|x| x + v1}});\n"}, {"A/Sc", ":PARAMETERS b;\n:DECLARE k;\nk := 1;\n:RETURN Eval(b, k);\n"}}, rename{"A/Sc", "k :=", "v1"}, false},
		{"a procedure run through the file that includes it", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Main.Ap\", {{|x| x + v1}});\n"}, {"A/Main", ":INCLUDE A.Inc;\n:PROCEDURE Other;\n:RETURN 0;\n:ENDPROC;\n"}, {"A/Inc", ap}}, rename{"A/Inc", "k :=", "v1"}, false},
		{"passed on by a procedure of the file that includes it", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Main.Other\", {{|x| x + v1}});\n"}, {"A/Main", ":INCLUDE A.Inc;\n:PROCEDURE Other;\n:PARAMETERS b;\n:RETURN DoProc(\"Ap\", {b});\n:ENDPROC;\n"}, {"A/Inc", ap}}, rename{"A/Inc", "k :=", "v1"}, false},
		{"two scripts on", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Mid.Pass\", {{|x| x + v1}});\n"}, {"A/Mid", ":PROCEDURE Pass;\n:PARAMETERS bb;\n:RETURN ExecFunction(\"A.Inc.Ap\", {bb});\n:ENDPROC;\n"}, {"A/Inc", ap}}, rename{"A/Inc", "k :=", "v1"}, false},
		{"an inherited method", []file{{"B/Caller", ":DECLARE o, v1;\nv1 := 6;\no := CreateUdObject(\"L.P\");\n:RETURN o:Ap({|x| x + v1});\n"}, {"L/G", ":CLASS G;\n" + ap}, {"L/P", ":CLASS P;\n:INHERIT L.G;\n:PROCEDURE Other;\n:RETURN 1;\n:ENDPROC;\n"}}, rename{"L/G", "k :=", "v1"}, false},
		{"a block parameter there", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Inc.Ap\", {{|x| x + v1}});\n"}, {"A/Inc", ":PROCEDURE Ap;\n:PARAMETERS b;\n:RETURN Eval({|k| Eval(b, k)}, 1);\n:ENDPROC;\n"}}, rename{"B/Caller", "v1;", "k"}, false},
		{"a name no block reads", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Sc\", {{|x| x + v1}});\n"}, {"A/Sc", ":PARAMETERS b;\n:DECLARE k;\nk := 1;\n:RETURN Eval(b, k);\n"}}, rename{"A/Sc", "k :=", "nStep"}, true},
		{"a passer that runs another script", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN ExecFunction(\"A.Other\", {{|x| x + v1}});\n"}, {"A/Other", ":PARAMETERS b;\n:RETURN Eval(b, 1);\n"}, {"A/Sc", ":DECLARE k;\nk := 1;\n:RETURN k;\n"}}, rename{"A/Sc", "k :=", "v1"}, true},
		{"a script nothing runs", []file{{"B/Caller", ":DECLARE v1;\nv1 := 6;\n:RETURN AEval({1}, {|x| x + v1});\n"}, {"A/Sc", ":DECLARE k;\nk := 1;\n:RETURN k;\n"}}, rename{"A/Sc", "k :=", "v1"}, true},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		var uri, text string
		for _, f := range c.files {
			u := writeAndIndex(t, wi, dir, "Server Scripts/"+f.path+".srvscr", f.text)
			openDocument(s, u, f.text)
			if f.path == c.r.path {
				uri, text = u, f.text
			}
		}
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, c.r.from)), NewName: c.r.to})
		if (err == nil) != c.ok {
			t.Errorf("%s: err %v, want accepted %v", c.what, err, c.ok)
		}
	}
}

// [spec feature.rename] — a rename to a name this file already gives where
// the symbol is seen is refused with a message, not a silent null, and
// before the costlier look at other files.
func TestHandleRename_ANameTakenHereSaysSo(t *testing.T) {
	s := NewSSLServer()
	text := ":DECLARE a, b;\na := 1;\nb := 2;\n:RETURN a + b;\n"
	uri := "file:///Server%20Scripts/A/Here.srvscr"
	openDocument(s, uri, text)
	_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "a :=")), NewName: "b"})
	if err == nil || !strings.Contains(err.Error(), "'b' is already used where this symbol is") {
		t.Fatalf("got %v, want the name said to be taken", err)
	}
}

// [spec feature.rename] — prepare-rename offers a rename exactly where
// rename makes one: where a `?name?` placeholder or a code block would
// read the name where it runs, both refuse, at every place in the file.
func TestPrepareRename_RefusesWhatRenameRefuses(t *testing.T) {
	text := ":PROCEDURE Calc;\n:PARAMETERS nA, nB;\n:DECLARE sQ;\nsQ := SQLExecute(\"SELECT ?nA? FROM T WHERE B = ?nB?\");\nnA := Eval({|nB| nB + nA}, nA);\n:RETURN nA + nB;\n:ENDPROC;\n:REGION Q1;\nSELECT ?nA? FROM T\n:ENDREGION;\n"
	uri := "file:///Server%20Scripts/A/E.srvscr"
	s := NewSSLServer()
	openDocument(s, uri, text)
	refused := 0
	for i := range len(text) {
		at := placeOf(uri, text, i)
		prepared, _ := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: at})
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "zqq"})
		made := err == nil && edit != nil && len(edit.Changes)+len(edit.DocumentChanges) > 0
		if (prepared != nil) != made {
			t.Errorf("at %d (%q): prepare %v, rename made %v (%v)", i, text[max(0, i-6):i]+"|"+text[i:min(len(text), i+6)], prepared != nil, made, err)
		}
		if err != nil && strings.Contains(err.Error(), "placeholder or a code block") {
			refused++
		}
	}
	if refused == 0 {
		t.Fatal("no rename was refused for a placeholder: the file no longer tests what it is for")
	}
}

// [spec feature.rename] — text a script runs or looks up where it runs
// (ExecUdf, GetByName) may come from another file and read a variable
// there: a rename to a name such text may hold is refused on either side
// (the SSL runner: 107 before; 13 after `v1` becomes `w` in Au, "Variable
// [w] is undefined!" after `w` becomes `zz` in Main). Each case runs with
// every file open and with only the renamed one open.
func TestHandleRename_TextAnotherScriptRuns(t *testing.T) {
	type file struct{ path, text string }
	type rename struct{ path, from, to string }
	const au = ":PROCEDURE Au;\n:PARAMETERS s;\n:DECLARE v1;\nv1 := 6;\n:RETURN ExecUdf(s) + v1;\n:ENDPROC;\n"
	for _, c := range []struct {
		what  string
		files []file
		r     rename
		ok    bool
	}{
		{"handed in by a caller", []file{{"A/Main", ":DECLARE w, r;\nw := 100;\nr := ExecFunction(\"L.Inner.Au\", {\"w + 1\"});\n:RETURN r;\n"}, {"L/Inner", au}}, rename{"L/Inner", "v1 :=", "w"}, false},
		{"looked up by name", []file{{"A/Main", ":DECLARE w, r;\nw := 100;\nr := ExecFunction(\"L.Inner.Au\", {\"w\"});\n:RETURN r;\n"}, {"L/Inner", strings.ReplaceAll(au, "ExecUdf", "GetByName")}}, rename{"L/Inner", "v1 :=", "w"}, false},
		{"returned by a script run here", []file{{"L/Inner", ":PROCEDURE Au;\n:DECLARE v1, c;\nv1 := 6;\nc := ExecFunction(\"L.Lib.Mk\");\n:RETURN ExecUdf(c) + v1;\n:ENDPROC;\n"}, {"L/Lib", ":PROCEDURE Mk;\n:RETURN \"w + 1\";\n:ENDPROC;\n"}}, rename{"L/Inner", "v1 :=", "w"}, false},
		{"handed to an included procedure", []file{{"A/Main", ":INCLUDE L.Inner;\n:DECLARE w, r;\nw := 100;\nr := DoProc(\"Au\", {\"w + 1\"});\n:RETURN r;\n"}, {"L/Inner", au}}, rename{"A/Main", "w :=", "zz"}, false},
		{"made by the script run here", []file{{"A/Main", ":DECLARE w, r;\nw := 100;\nr := ExecFunction(\"L.Inner.Au\");\n:RETURN r;\n"}, {"L/Inner", ":PROCEDURE Au;\n:DECLARE c;\nc := \"w + 1\";\n:RETURN ExecUdf(c);\n:ENDPROC;\n"}}, rename{"A/Main", "w :=", "zz"}, false},
		{"a caller that hands no such text", []file{{"A/Main", ":DECLARE w, r;\nw := 100;\nr := ExecFunction(\"L.Inner.Au\", {\"1 + 1\"});\n:RETURN r;\n"}, {"L/Inner", au}}, rename{"L/Inner", "v1 :=", "w"}, true},
		{"text run in a procedure that cannot see it", []file{{"A/Main", ":DECLARE w, r;\nw := 100;\nr := ExecFunction(\"L.Inner.Au\", {\"w + 1\"});\n:RETURN r;\n"}, {"L/Inner", au + ":PROCEDURE Other;\n:DECLARE v2;\nv2 := 1;\n:RETURN v2;\n:ENDPROC;\n"}}, rename{"L/Inner", "v2 :=", "w"}, true},
	} {
		for _, all := range []bool{true, false} {
			s := NewSSLServer()
			wi, dir := newResolverIndex(t)
			s.workspaceIndex = wi
			var uri, text string
			for _, f := range c.files {
				u := writeAndIndex(t, wi, dir, "Server Scripts/"+f.path+".srvscr", f.text)
				if all || f.path == c.r.path {
					openDocument(s, u, f.text)
				}
				if f.path == c.r.path {
					uri, text = u, f.text
				}
			}
			_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, c.r.from)), NewName: c.r.to})
			if (err == nil) != c.ok {
				t.Errorf("%s (all open %v): err %v, want accepted %v", c.what, all, err, c.ok)
			}
		}
	}
}

// [spec feature.rename] — a block here passed to a local procedure may be
// returned to the script that runs this one; the refusal says so without
// claiming that script has a variable of the name (it has none here, and
// the SSL runner gives 101 before and after).
func TestHandleRename_ABlockThatMayGoUpSaysWhatIsTrue(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	main := ":RETURN ExecFunction(\"X.B.Go\");\n"
	b := ":PROCEDURE Ap;\n:PARAMETERS b;\n:RETURN Eval(b, 1);\n:ENDPROC;\n:PROCEDURE Go;\n:DECLARE w;\nw := 100;\n:RETURN DoProc(\"Ap\", {{|y| y + w}});\n:ENDPROC;\n"
	openDocument(s, writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main), main)
	uri := writeAndIndex(t, wi, dir, "Server Scripts/X/B.srvscr", b)
	openDocument(s, uri, b)
	_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, b, strings.Index(b, "w :=")), NewName: "zz"})
	if err == nil || strings.Contains(err.Error(), "that script's variable") || !strings.Contains(err.Error(), "may find") {
		t.Fatalf("got %v, want a refusal that claims no variable", err)
	}
}

// [spec feature.rename] — a :DECLARE after a read, or in a branch, binds
// no read before it, in a script joined by :INCLUDE as in this one; a
// :PUBLIC binds by its place as a :DECLARE does, and outlives the run of
// the script that declares it; a block reaches a script through one
// joined to a script that runs it; and a block here is no reason to
// refuse when no joined script has the name. The SSL runner: 11 before,
// "Variable [nC] is undefined!" after (late :DECLARE); 101 before, 2
// after (the joined runner); 6 before, "Variable [zQ] is undefined!"
// after (:PUBLIC in a procedure, and after the read); 2 before and
// after (no joined variable). A block or `?name?` string reaches a
// variable only where code that sees it runs what it is handed (101
// before and after renaming one where nothing does; 100, read there by
// SQLExecute).
func TestHandleRename_LateDeclarationsPublicsAndJoinedRunners(t *testing.T) {
	type file struct{ path, text string }
	type rename struct{ path, from, to string }
	const mainInc = ":INCLUDE C1.Inc;\n:DECLARE nC;\nnC := 3;\n:RETURN DoProc(\"Pb\", {});\n"
	const incIf = ":PROCEDURE Pb;\n:DECLARE nX;\nnX := nC + 8;\n:IF .F.;\n\t:DECLARE nC;\n:ENDIF;\n:RETURN nX;\n:ENDPROC;\n"
	const mainBlock = ":INCLUDE C1.Inc;\n:DECLARE nC, bK;\nnC := 1;\nbK := {|x| x + nC};\n:RETURN DoProc(\"Pb\", {});\n"
	const incRuns = ":PROCEDURE Pb;\n:RETURN ExecFunction(\"C1.Lib.Pd\", {bK});\n:ENDPROC;\n"
	const libPd = ":PROCEDURE Pd;\n:PARAMETERS bF;\n:DECLARE nC;\nnC := 100;\n:RETURN Eval(bF, 1);\n:ENDPROC;\n"
	const mainRun = ":DECLARE nC;\nnC := 5;\n:RETURN ExecFunction(\"C2.Run\", {});\n"
	const mainEval = ":INCLUDE C1.Lib;\n:DECLARE nK, b;\nnK := 1;\nb := {|x| x + nK};\n:RETURN Eval(b, 1);\n"
	const mainMk = "ExecFunction(\"C1.Lib.Mk\", {});\n:RETURN nG + 1;\n"
	const libMk = ":PROCEDURE Mk;\n:PUBLIC nG;\nnG := 5;\n:ENDPROC;\n"
	for _, c := range []struct {
		what  string
		files []file
		r     rename
		ok    bool
		says  string
	}{
		{"the includer's, read before a :DECLARE in a branch", []file{{"C1/Main", mainInc}, {"C1/Inc", incIf}}, rename{"C1/Main", "nC :=", "zQ"}, false, "C1.Inc"},
		{"the includer's, read before a later :DECLARE", []file{{"C1/Main", mainInc}, {"C1/Inc", strings.Replace(incIf, ":IF .F.;\n\t:DECLARE nC;\n:ENDIF;\n", ":DECLARE nC;\n", 1)}}, rename{"C1/Main", "nC :=", "zQ"}, false, "C1.Inc"},
		{"the included read before a :DECLARE in a branch", []file{{"C1/Main", mainInc}, {"C1/Inc", incIf}}, rename{"C1/Inc", "nC + 8", "zQ"}, false, "C1.Main"},
		{"the includer's, read after the :DECLARE", []file{{"C1/Main", mainInc}, {"C1/Inc", ":PROCEDURE Pb;\n:DECLARE nX, nC;\nnC := 1;\nnX := nC + 8;\n:RETURN nX;\n:ENDPROC;\n"}}, rename{"C1/Main", "nC :=", "zQ"}, true, ""},
		{"a block reaching through a joined runner", []file{{"C1/Main", mainBlock}, {"C1/Inc", incRuns}, {"C1/Lib", libPd}}, rename{"C1/Lib", "nC :=", "zQ"}, false, "C1.Main"},
		{"a block reaching through a joined runner, read free", []file{{"C1/Main", mainBlock}, {"C1/Inc", strings.Replace(incRuns, "{bK}", "{}", 1)}, {"C1/Lib", strings.Replace(strings.Replace(libPd, ":PARAMETERS bF;\n", "", 1), "Eval(bF, 1)", "Eval(bK, 1)", 1)}}, rename{"C1/Lib", "nC :=", "zQ"}, false, "C1.Main"},
		{"a block that reaches a procedure running nothing it is handed", []file{{"C1/Main", mainBlock}, {"C1/Inc", incRuns}, {"C1/Lib", ":PROCEDURE Pd;\n:PARAMETERS bF;\n:DECLARE nC;\nnC := 100;\n:RETURN nC + 1;\n:ENDPROC;\n"}}, rename{"C1/Lib", "nC :=", "zQ"}, true, ""},
		{"a block the procedure hands to a script that runs it", []file{{"C1/Main", mainBlock}, {"C1/Inc", incRuns}, {"C1/Lib", ":PROCEDURE Pd;\n:PARAMETERS bF;\n:DECLARE nC;\nnC := 100;\n:RETURN ExecFunction(\"C1.Ev.Go\", {bF});\n:ENDPROC;\n"}, {"C1/Ev", ":PROCEDURE Go;\n:PARAMETERS b;\n:RETURN Eval(b, 1);\n:ENDPROC;\n"}}, rename{"C1/Lib", "nC :=", "zQ"}, false, "C1.Main"},
		{"a `?name?` string the procedure runs as SQL", []file{{"C1/Main", strings.Replace(mainBlock, "{|x| x + nC}", "\"select ?nC? as v\"", 1)}, {"C1/Inc", incRuns}, {"C1/Lib", ":PROCEDURE Pd;\n:PARAMETERS bF;\n:DECLARE nC, a;\nnC := 100;\na := SQLExecute(bF);\n:RETURN a[1, 1];\n:ENDPROC;\n"}}, rename{"C1/Lib", "nC :=", "zQ"}, false, "C1.Main"},
		{"a new name a passed block reads, where nothing runs it", []file{{"C1/Main", ":DECLARE v1, b;\nv1 := 1;\nb := {|x| x + v1};\n:RETURN ExecFunction(\"C1.Lib.Pd\", {b});\n"}, {"C1/Lib", ":PROCEDURE Pd;\n:PARAMETERS bF;\n:DECLARE k;\nk := 100;\n:RETURN k + 1;\n:ENDPROC;\n"}}, rename{"C1/Lib", "k :=", "v1"}, true, ""},
		{"a new name a passed block reads, where it runs", []file{{"C1/Main", ":DECLARE v1, b;\nv1 := 1;\nb := {|x| x + v1};\n:RETURN ExecFunction(\"C1.Lib.Pd\", {b});\n"}, {"C1/Lib", ":PROCEDURE Pd;\n:PARAMETERS bF;\n:DECLARE k;\nk := 100;\n:RETURN Eval(bF, 1);\n:ENDPROC;\n"}}, rename{"C1/Lib", "k :=", "v1"}, false, "C1.Main"},
		{"a joined runner whose block reads another name", []file{{"C1/Main", strings.Replace(mainBlock, "x + nC", "x + 1", 1)}, {"C1/Inc", incRuns}, {"C1/Lib", libPd}}, rename{"C1/Lib", "nC :=", "zQ"}, true, ""},
		{"read before a :PUBLIC in a procedure", []file{{"C1/Main", mainRun}, {"C2/Run", ":RETURN nC + 1;\n:PROCEDURE Pg;\n:PUBLIC nC;\nnC := 2;\n:RETURN 1;\n:ENDPROC;\n"}}, rename{"C2/Run", "nC + 1", "zQ"}, false, "C1.Main"},
		{"read after a procedure's :PUBLIC", []file{{"C1/Main", mainRun}, {"C2/Run", ":PROCEDURE Pg;\n:PUBLIC nC;\nnC := 2;\n:RETURN 1;\n:ENDPROC;\n:RETURN nC + 1;\n"}}, rename{"C2/Run", "nC + 1", "zQ"}, false, "C1.Main"},
		{"read before a :PUBLIC, from the read", []file{{"C1/Main", mainRun}, {"C2/Run", ":DECLARE nX;\nnX := nC + 1;\n:PUBLIC nC;\n:RETURN nX;\n"}}, rename{"C2/Run", "nC + 1", "zQ"}, false, "C1.Main"},
		{"read before a :PUBLIC, from the runner", []file{{"C1/Main", mainRun}, {"C2/Run", ":DECLARE nX;\nnX := nC + 1;\n:PUBLIC nC;\n:RETURN nX;\n"}}, rename{"C1/Main", "nC :=", "zQ"}, false, "C2.Run"},
		{"a block where no joined script has the name", []file{{"C1/Main", mainEval}, {"C1/Lib", ":PROCEDURE Twice;\n:PARAMETERS n;\n:RETURN n * 2;\n:ENDPROC;\n"}}, rename{"C1/Main", "nK :=", "zQ"}, true, ""},
		{"a block where a joined script has the name", []file{{"C1/Main", mainEval}, {"C1/Lib", ":PROCEDURE Twice;\n:PARAMETERS n;\n:DECLARE nK;\nnK := 5;\n:RETURN n * 2;\n:ENDPROC;\n"}}, rename{"C1/Main", "nK :=", "zQ"}, false, "C1.Lib"},
		{"a block where a joined script has the new name", []file{{"C1/Main", mainEval}, {"C1/Lib", ":PROCEDURE Twice;\n:PARAMETERS n;\n:DECLARE zQ;\nzQ := 5;\n:RETURN n * 2;\n:ENDPROC;\n"}}, rename{"C1/Main", "nK :=", "zQ"}, false, "C1.Lib"},
		{"a :PUBLIC of a script run here, from the reader", []file{{"C1/Main", mainMk}, {"C1/Lib", libMk}}, rename{"C1/Main", "nG + 1", "zQ"}, false, ":PUBLIC"},
		{"a :PUBLIC of a script run here, from the script", []file{{"C1/Main", mainMk}, {"C1/Lib", libMk}}, rename{"C1/Lib", "nG :=", "zQ"}, false, ":PUBLIC"},
	} {
		for _, all := range []bool{true, false} {
			s := NewSSLServer()
			wi, dir := newResolverIndex(t)
			s.workspaceIndex = wi
			var uri, text string
			for _, f := range c.files {
				u := writeAndIndex(t, wi, dir, "Server Scripts/"+f.path+".srvscr", f.text)
				if all || f.path == c.r.path {
					openDocument(s, u, f.text)
				}
				if f.path == c.r.path {
					uri, text = u, f.text
				}
			}
			_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, c.r.from)), NewName: c.r.to})
			if (err == nil) != c.ok || err != nil && !strings.Contains(err.Error(), c.says) {
				t.Errorf("%s (all open %v): err %v, want accepted %v, naming %q", c.what, all, err, c.ok, c.says)
			}
		}
	}
}

// [spec feature.rename] — a variable read in a block that may run in a
// script joined by :INCLUDE may take the name of a procedure there: a
// procedure is no variable for the block to read (the SSL runner: 12
// before and after).
func TestRename_ABlockVariableTakesAJoinedProceduresName(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	writeAndIndex(t, wi, dir, "Server Scripts/B/Lib.srvscr", ":PROCEDURE Calc;\n:RETURN 10;\n:ENDPROC;\n")
	writeAndIndex(t, wi, dir, "Server Scripts/C/Run.srvscr", ":PROCEDURE R;\n:PARAMETERS bF;\n:RETURN Eval(bF, 1);\n:ENDPROC;\n")
	const main = ":INCLUDE B.Lib;\n:DECLARE n, b;\nn := 1;\nb := {|x| n + x};\n:RETURN ExecFunction(\"C.Run.R\", {b}) + DoProc(\"Calc\");\n"
	m := writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main)
	openDocument(s, m, main)
	if _, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(m, main, strings.Index(main, "n, b")), NewName: "Calc"}); err != nil {
		t.Errorf("renamed to a joined procedure's name: %v, want it accepted", err)
	}
}

// [spec feature.rename] — a block a script running this one passes in
// reads a variable here only where code that sees it runs the block: one
// handed in and handed back runs nothing here (the SSL runner: 2 before
// and after); one run here reads the procedure's own (101), and the
// rename is refused.
func TestRename_ABlockHandedInAndBack(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const main = ":DECLARE n, b;\nn := 1;\nb := {|x| n + x};\nb := ExecFunction(\"B.Lib.Keep\", {b});\n:RETURN Eval(b, 1) + ExecFunction(\"B.Run.Run\", {b});\n"
	writeAndIndex(t, wi, dir, "Server Scripts/A/Main.srvscr", main)
	for _, c := range []struct {
		name, text string
		accept     bool
	}{
		{"Lib", ":PROCEDURE Keep;\n:PARAMETERS bF;\n:DECLARE n;\nn := 100;\n:RETURN bF;\n:ENDPROC;\n", true},
		{"Run", ":PROCEDURE Run;\n:PARAMETERS bF;\n:DECLARE n;\nn := 100;\n:RETURN Eval(bF, 1);\n:ENDPROC;\n", false},
	} {
		u := writeAndIndex(t, wi, dir, "Server Scripts/B/"+c.name+".srvscr", c.text)
		openDocument(s, u, c.text)
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(u, c.text, strings.Index(c.text, "n;\nn := 100")), NewName: "m"})
		if (err == nil) != c.accept {
			t.Errorf("%s: %v, want accepted %v", c.name, err, c.accept)
		}
	}
}

// [spec feature.rename] — a :PUBLIC outlives the run of its script: one
// that runs it, directly or not, and names the variable shares it, so
// renaming the :PUBLIC alone is refused (the SSL runner: 7 before,
// "Variable [gP] is undefined!" after; 7 before, 3 after where the
// runner declares it). A runner that never names it refuses nothing.
func TestRename_APublicOfARunScript(t *testing.T) {
	const pub = ":PUBLIC gP;\ngP := 7;\n:RETURN 1;\n"
	for _, c := range []struct {
		name   string
		files  map[string]string
		at     string // the file renamed in
		accept bool
	}{
		{"read unbound", map[string]string{"Server Scripts/T/Main.srvscr": ":DECLARE nR;\nExecFunction(\"T.Pub\");\nnR := gP;\n:RETURN nR;\n", "Server Scripts/T/Pub.srvscr": pub}, "Server Scripts/T/Pub.srvscr", false},
		{"declared there", map[string]string{"Server Scripts/T/Main.srvscr": ":DECLARE gP;\ngP := 3;\nExecFunction(\"T.Pub\");\n:RETURN gP;\n", "Server Scripts/T/Pub.srvscr": pub}, "Server Scripts/T/Pub.srvscr", false},
		{"a script between", map[string]string{"Server Scripts/T/Main.srvscr": ":DECLARE nR;\nExecFunction(\"T.Mid\");\nnR := gP;\n:RETURN nR;\n", "Server Scripts/T/Mid.srvscr": "ExecFunction(\"T.Pub\");\n:RETURN 1;\n", "Server Scripts/T/Pub.srvscr": pub}, "Server Scripts/T/Pub.srvscr", false},
		{"an included procedure", map[string]string{"Server Scripts/T/Main.srvscr": ":INCLUDE T.Inc;\n:DECLARE nR;\nDoProc(\"Go\");\nnR := gP;\n:RETURN nR;\n", "Server Scripts/T/Inc.srvscr": ":PROCEDURE Go;\nExecFunction(\"T.Pub\");\n:ENDPROC;\n", "Server Scripts/T/Pub.srvscr": pub}, "Server Scripts/T/Pub.srvscr", false},
		{"read in a procedure", map[string]string{"Server Scripts/T/Main.srvscr": ":PROCEDURE R;\n:RETURN gP;\n:ENDPROC;\nExecFunction(\"T.Pub\");\n:RETURN DoProc(\"R\");\n", "Server Scripts/T/Pub.srvscr": pub}, "Server Scripts/T/Pub.srvscr", false},
		{"in a branch", map[string]string{"Server Scripts/T/Main.srvscr": ":DECLARE nR;\nExecFunction(\"T.Pub\");\nnR := gP;\n:RETURN nR;\n", "Server Scripts/T/Pub.srvscr": ":IF .T.;\n:PUBLIC gP;\n:ENDIF;\ngP := 7;\n:RETURN 1;\n"}, "Server Scripts/T/Pub.srvscr", false},
		{"an SSL data source", map[string]string{"Server Scripts/T/Main.srvscr": ":DECLARE nR;\nRunDS(\"T.Pub\");\nnR := gP;\n:RETURN nR;\n", "Data Sources/T/Pub.ds": ":PUBLIC gP;\ngP := 7;\n:RETURN {1};\n"}, "Data Sources/T/Pub.ds", false},
		// Read before its :PUBLIC, it takes the one a script run earlier
		// left (the SSL runner: 4, then "Variable [gQ] is undefined!").
		{"a sibling's :PUBLIC", map[string]string{"Server Scripts/T/Main.srvscr": "ExecFunction(\"T.A\");\n:RETURN ExecFunction(\"T.Pub\");\n", "Server Scripts/T/A.srvscr": ":PUBLIC gP;\ngP := 4;\n:RETURN 1;\n", "Server Scripts/T/Pub.srvscr": ":DECLARE nR;\nnR := gP;\n:PUBLIC gP;\ngP := 7;\n:RETURN nR;\n"}, "Server Scripts/T/Pub.srvscr", false},
		{"never named there", map[string]string{"Server Scripts/T/Main.srvscr": ":DECLARE nR;\nnR := ExecFunction(\"T.Pub\");\n:RETURN nR;\n", "Server Scripts/T/Pub.srvscr": pub}, "Server Scripts/T/Pub.srvscr", true},
	} {
		for _, allOpen := range []bool{true, false} {
			s := NewSSLServer()
			wi, dir := newResolverIndex(t)
			s.workspaceIndex = wi
			uris := map[string]string{}
			for rel, text := range c.files {
				uris[rel] = writeAndIndex(t, wi, dir, rel, text)
				if allOpen || rel == c.at {
					openDocument(s, uris[rel], text)
				}
			}
			text := c.files[c.at]
			_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[c.at], text, strings.Index(text, "gP")), NewName: "gQ"})
			if (err == nil) != c.accept {
				t.Errorf("%s (all open %v): %v, want accepted %v", c.name, allOpen, err, c.accept)
			}
		}
	}
}

// [spec feature.rename] — a block a joined script hands in reads a
// procedure's own variable only where that procedure runs it: handed
// back unrun, it runs where the script sees its own (the SSL runner: 1
// before and after); run there, it reads the procedure's (9), and the
// rename is refused.
func TestRename_ABlockHandedBackThroughAnInclude(t *testing.T) {
	for _, c := range []struct {
		main, lib string
		accept    bool
	}{
		{":INCLUDE T.Lib;\n:DECLARE nK;\nnK := 1;\n:RETURN Eval(DoProc(\"Run\", {{|x| nK}}), 0);\n", ":PROCEDURE Run;\n:PARAMETERS b;\n:DECLARE nK;\nnK := 9;\n:RETURN b;\n:ENDPROC;\n", true},
		{":INCLUDE T.Lib;\n:DECLARE nK;\nnK := 1;\n:RETURN DoProc(\"Run\", {{|x| nK}});\n", ":PROCEDURE Run;\n:PARAMETERS b;\n:DECLARE nK;\nnK := 9;\n:RETURN Eval(b, 0);\n:ENDPROC;\n", false},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		openDocument(s, writeAndIndex(t, wi, dir, "Server Scripts/T/Main.srvscr", c.main), c.main)
		l := writeAndIndex(t, wi, dir, "Server Scripts/T/Lib.srvscr", c.lib)
		openDocument(s, l, c.lib)
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(l, c.lib, strings.Index(c.lib, "nK;")), NewName: "nZ"})
		if (err == nil) != c.accept {
			t.Errorf("%q: %v, want accepted %v", c.lib, err, c.accept)
		}
	}
}

// [spec feature.rename] — what one run shares: a :PUBLIC lives on through
// the rest of the run of the script that runs its own, and a block or
// text kept in one goes with it; a block handed to an included procedure
// runs there. Each refused case breaks in the SSL runner when renamed by
// hand; each accepted one gives the same result before and after.
func TestRename_WhatOneRunShares(t *testing.T) {
	const (
		main = "Server Scripts/Core/Main.srvscr"
		lib  = "Server Scripts/Core/Lib.srvscr"
		pub  = ":PUBLIC gP;\ngP := 7;\n:RETURN 1;\n"
		sort = ":PROCEDURE Sort;\n:DECLARE nK;\nnK := 0;\n:RETURN Eval(gFn, 1);\n:ENDPROC;\n"
	)
	for _, c := range []struct {
		name         string
		files        map[string]string
		at, find, to string
		accept       bool
	}{
		// 8, then "Variable [gP] is undefined!".
		{"a script run after it", map[string]string{lib: pub, "Server Scripts/Core/Other.srvscr": ":RETURN gP + 1;\n", main: "ExecFunction(\"Core.Lib\");\n:RETURN ExecFunction(\"Core.Other\");\n"}, lib, "gP", "gQ", false},
		{"a data source run after it", map[string]string{lib: pub, "Data Sources/Core/Q.ds": ":PARAMETERS nA := 1;\n:RETURN gP + nA;\n", main: "ExecFunction(\"Core.Lib\");\n:RETURN RunDS(\"Core.Q\");\n"}, lib, "gP", "gQ", false},
		// 7, then undefined: a procedure's :PUBLIC, the script that
		// includes it run.
		{"run through an include", map[string]string{lib: ":PROCEDURE Init;\n:PUBLIC gP;\ngP := 7;\n:ENDPROC;\n", "Server Scripts/Core/Lib2.srvscr": ":INCLUDE Core.Lib;\nDoProc(\"Init\");\n:RETURN 1;\n", main: "ExecFunction(\"Core.Lib2\");\n:RETURN gP;\n"}, lib, "gP", "gQ", false},
		// 7, then undefined.
		{"a name built from pieces", map[string]string{lib: ":PUBLIC gRate1;\ngRate1 := 7;\n:RETURN 1;\n", main: ":DECLARE n;\nn := 1;\nExecFunction(\"Core.Lib\");\n:RETURN GetByName(\"gRate\" + LTrim(Str(n)));\n"}, lib, "gRate1", "gRate2", false},
		// 3, then 7, from either side.
		{"to the runner's own", map[string]string{lib: ":PUBLIC gX;\ngX := 7;\n:RETURN 1;\n", main: ":DECLARE gP;\ngP := 3;\nExecFunction(\"Core.Lib\");\n:RETURN gP;\n"}, lib, "gX", "gP", false},
		{"the runner's to it", map[string]string{lib: ":PUBLIC gX;\ngX := 7;\n:RETURN 1;\n", main: ":DECLARE gP;\ngP := 3;\nExecFunction(\"Core.Lib\");\n:RETURN gP;\n"}, main, "gP", "gX", false},
		// 1, then "Variable [nK] is undefined!".
		{"a block kept in a :PUBLIC", map[string]string{lib: sort, "Server Scripts/Core/Mk.srvscr": ":PUBLIC gFn;\ngFn := {|v| v + nK};\n:RETURN 0;\n", main: "ExecFunction(\"Core.Mk\");\n:RETURN ExecFunction(\"Core.Lib.Sort\");\n"}, lib, "nK", "nZ", false},
		{"text kept in a :PUBLIC", map[string]string{lib: ":PROCEDURE Sort;\n:DECLARE nK;\nnK := 0;\n:RETURN LCase(.T., gTxt, \"0\");\n:ENDPROC;\n", "Server Scripts/Core/Mk.srvscr": ":PUBLIC gTxt;\ngTxt := \"nK + 1\";\n:RETURN 0;\n", main: "ExecFunction(\"Core.Mk\");\n:RETURN ExecFunction(\"Core.Lib.Sort\");\n"}, lib, "nK", "nZ", false},
		{"SortArray's block", map[string]string{lib: ":PROCEDURE Sort;\n:PARAMETERS aIn, fnCmp;\n:DECLARE nK;\nnK := 0;\nSortArray(aIn, fnCmp);\n:RETURN aIn[1];\n:ENDPROC;\n", main: ":RETURN ExecFunction(\"Core.Lib.Sort\", {{3, 1, 2}, {|a, b| a - b + nK}});\n"}, lib, "nK", "nZ", false},
		{"a block an included procedure runs", map[string]string{"Server Scripts/Core/Util.srvscr": ":PROCEDURE Apply;\n:PARAMETERS f;\n:RETURN Eval(f, 1);\n:ENDPROC;\n", lib: ":INCLUDE Core.Util;\n:PROCEDURE Sort;\n:PARAMETERS fn;\n:DECLARE nK;\nnK := 0;\n:RETURN DoProc(\"Apply\", {fn});\n:ENDPROC;\n", main: ":RETURN ExecFunction(\"Core.Lib.Sort\", {{|v| v + nK}});\n"}, lib, "nK", "nZ", false},
		// 51, then 1.
		{"to a name an included procedure's block reads", map[string]string{"Server Scripts/Core/Util.srvscr": ":PROCEDURE Apply;\n:PARAMETERS f;\n:RETURN Eval(f, 1);\n:ENDPROC;\n", lib: ":INCLUDE Core.Util;\n:PROCEDURE Sort;\n:PARAMETERS fn;\n:DECLARE nQ;\nnQ := 0;\n:RETURN DoProc(\"Apply\", {fn});\n:ENDPROC;\n", main: ":DECLARE nK;\nnK := 50;\n:RETURN ExecFunction(\"Core.Lib.Sort\", {{|v| v + nK}});\n"}, lib, "nQ", "nK", false},
		// 1, then undefined.
		{"text handed in and run", map[string]string{lib: ":PROCEDURE Sort;\n:PARAMETERS fn, o;\n:DECLARE nK;\nnK := 0;\n:RETURN ExecUdf(fn);\n:ENDPROC;\n", main: ":RETURN ExecFunction(\"Core.Lib.Sort\", {\"nK + 1\", NIL});\n"}, lib, "nK", "nZ", false},
		// 2 before and after: literals run no block from elsewhere.
		{"NIL given to AScan", map[string]string{lib: ":PROCEDURE Find;\n:PARAMETERS aIn, fnUnused;\n:DECLARE nK, x;\nnK := 0;\nx := AScan(aIn, NIL);\n:RETURN Len(aIn) + x;\n:ENDPROC;\n", main: ":RETURN ExecFunction(\"Core.Lib.Find\", {{\"b\", \"a\"}, {|z| nK}});\n"}, lib, "nK", "nZ", true},
		{"a joined string given to AScan", map[string]string{lib: ":PROCEDURE Find;\n:PARAMETERS aIn, fnUnused;\n:DECLARE nK, x;\nnK := 0;\nx := AScan(aIn, (\"a\") + \"\");\n:RETURN Len(aIn) + x;\n:ENDPROC;\n", main: ":RETURN ExecFunction(\"Core.Lib.Find\", {{\"b\", \"a\"}, {|z| nK}});\n"}, lib, "nK", "nZ", true},
		{"an array given to ArrayCalc", map[string]string{lib: ":PROCEDURE Find;\n:PARAMETERS aIn, fnUnused;\n:DECLARE nK, x;\nnK := 0;\nx := ArrayCalc(aIn, \"SORT\", {1});\n:RETURN Len(aIn);\n:ENDPROC;\n", main: ":RETURN ExecFunction(\"Core.Lib.Find\", {{\"b\", \"a\"}, {|z| nK}});\n"}, lib, "nK", "nZ", true},
		// Run by nothing, it shares nothing.
		{"a script nothing runs", map[string]string{lib: ":PUBLIC gX;\ngX := 7;\n:RETURN 1;\n", "Server Scripts/Core/Other.srvscr": ":DECLARE gP;\ngP := 3;\n:RETURN gP;\n"}, lib, "gX", "gP", true},
	} {
		for _, allOpen := range []bool{true, false} {
			s := NewSSLServer()
			wi, dir := newResolverIndex(t)
			s.workspaceIndex = wi
			uris := map[string]string{}
			for rel, text := range c.files {
				uris[rel] = writeAndIndex(t, wi, dir, rel, text)
				if allOpen || rel == c.at {
					openDocument(s, uris[rel], text)
				}
			}
			text := c.files[c.at]
			_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[c.at], text, strings.Index(text, c.find)), NewName: c.to})
			if (err == nil) != c.accept {
				t.Errorf("%s (all open %v): %v, want accepted %v", c.name, allOpen, err, c.accept)
			}
		}
	}
}

// [spec feature.rename] — a word of a :BEGININLINECODE body is renamed
// only where every GetInlineCode fetch of the body fills it in from its
// list or runs it: one that returns it as text keeps it as written (the
// SSL runner: "x nA y" before, "x nB y" after), from this script or one
// that brings it in with :INCLUDE.
func TestRename_AnInlineCodeBody(t *testing.T) {
	const (
		main = "Server Scripts/T/Main.srvscr"
		lib  = "Server Scripts/T/Lib.srvscr"
	)
	one := func(fetch string) map[string]string {
		return map[string]string{main: ":DECLARE nA, s;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\ns := " + fetch + ";\n:RETURN LimsString(s);\n"}
	}
	proc := ":PROCEDURE P;\n:DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN 1;\n:ENDPROC;\n"
	for _, c := range []struct {
		name   string
		files  map[string]string
		at     string
		accept bool
	}{
		{"fetched plain", one(`GetInlineCode("I1")`), main, false},
		{"fetched by a name it builds", one(`GetInlineCode(IIf(.T., "I1", "I2"))`), main, false},
		{"fetched with another name listed", one(`GetInlineCode("I1", {"s"})`), main, false},
		{"fetched with the name listed", one(`GetInlineCode("I1", {"nA"})`), main, true},
		{"another block fetched", one(`GetInlineCode("I2")`), main, true},
		{"never fetched", one(`"none"`), main, true},
		{"fetched plain by the includer", map[string]string{lib: proc, main: ":INCLUDE T.Lib;\nDoProc(\"P\");\n:RETURN GetInlineCode(\"I1\");\n"}, lib, false},
		{"run by the includer", map[string]string{lib: proc, main: ":INCLUDE T.Lib;\n:RETURN DoProc(\"P\");\n"}, lib, true},
		// Another script reads the body with its own variables.
		{"run by the includer with ExecUdf", map[string]string{lib: proc, main: ":INCLUDE T.Lib;\n:RETURN ExecUdf(GetInlineCode(\"I1\"));\n"}, lib, false},
		// Inline code is kept for the whole request: a script ExecFunction
		// runs fetches the caller's body (the SSL runner: "x nA y" before,
		// "x nB y" after), and a caller fetches the body of a script it ran.
		{"fetched by a script it runs", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN ExecFunction(\"T.Lib.Run\");\n", lib: ":PROCEDURE Run;\n:RETURN GetInlineCode(\"I1\", {});\n:ENDPROC;\n"}, main, false},
		{"fetched by its caller", map[string]string{lib: proc, main: "DoProc(\"T.Lib.P\");\n:RETURN GetInlineCode(\"I1\");\n"}, lib, false},
		{"another block fetched elsewhere", map[string]string{lib: proc, main: ":RETURN GetInlineCode(\"I9\");\n"}, lib, true},
		// GetInlineCode fills in a word spelled as its list writes it,
		// case and all (the SSL runner: `{"NA"}` leaves `nA`).
		{"listed in another case", one(`GetInlineCode("I1", {"NA"})`), main, false},
		{"listed in another case by the includer", map[string]string{lib: proc, main: ":INCLUDE T.Lib;\nDoProc(\"P\");\n:RETURN GetInlineCode(\"I1\", {\"NA\"});\n"}, lib, false},
		// A script that registers its own body of the name before it
		// fetches it gets its own (the SSL runner: each of two scripts
		// that do gets its own body), and fetches nothing of another's.
		{"its own body fetched elsewhere", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I1\", {\"nA\"});\n", lib: ":BEGININLINECODE I1;\nz\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I1\");\n"}, main, true},
		{"fetched before it registers its own", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I1\", {\"nA\"});\n", lib: ":DECLARE s;\ns := GetInlineCode(\"I1\");\n:BEGININLINECODE I1;\nz\n:ENDINLINECODE;\n:RETURN s;\n"}, main, false},
		{"registered in a branch elsewhere", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I1\", {\"nA\"});\n", lib: ":IF .F.;\n:BEGININLINECODE I1;\nz\n:ENDINLINECODE;\n:ENDIF;\n:RETURN GetInlineCode(\"I1\");\n"}, main, false},
		{"a script run between its own body and the fetch", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN 0;\n", lib: ":BEGININLINECODE I1;\nz\n:ENDINLINECODE;\nExecFunction(\"T.Main\");\n:RETURN GetInlineCode(\"I1\");\n"}, main, false},
		{"a procedure run between its own body and the fetch", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN 0;\n", lib: ":BEGININLINECODE I1;\nz\n:ENDINLINECODE;\nDoProc(\"Q\");\n:RETURN GetInlineCode(\"I1\");\n:PROCEDURE Q;\n:RETURN ExecFunction(\"T.Main\");\n:ENDPROC;\n"}, main, false},
		{"fetched in a procedure elsewhere", map[string]string{main: ":DECLARE nA;\nnA := 1;\n:BEGININLINECODE I1;\nx nA y\n:ENDINLINECODE;\n:RETURN GetInlineCode(\"I1\", {\"nA\"});\n", lib: ":BEGININLINECODE I1;\nz\n:ENDINLINECODE;\n:PROCEDURE P;\n:RETURN GetInlineCode(\"I1\");\n:ENDPROC;\n"}, main, false},
	} {
		for _, allOpen := range []bool{true, false} {
			s := NewSSLServer()
			wi, dir := newResolverIndex(t)
			s.workspaceIndex = wi
			uris := map[string]string{}
			for rel, text := range c.files {
				uris[rel] = writeAndIndex(t, wi, dir, rel, text)
				if allOpen || rel == c.at {
					openDocument(s, uris[rel], text)
				}
			}
			text := c.files[c.at]
			_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uris[c.at], text, strings.Index(text, "nA")), NewName: "nB"})
			if (err == nil) != c.accept {
				t.Errorf("%s (all open %v): %v, want accepted %v", c.name, allOpen, err, c.accept)
			}
		}
	}
}

// [spec feature.rename] — `?name?` markers are read as the compiler's
// SqlParamsSsl reads them, over the text a `+` chain joins: a quoted value
// is passed over whole, and a marker runs to the next `?`, quotes and all.
// A marker in a quoted value of the SQL a built-in runs is text and is
// left; in text not passed whole, which may be joined to more, the rename
// is refused. Each accepted case gives the SSL runner the same result
// before and after (`[['a?b', 7]]`, `[['x?nA?']]`, `[['z7z']]` and so on).
func TestRename_AQuotedSQLValue(t *testing.T) {
	for _, c := range []struct {
		name, sql string
		edits     int // 0: refused
	}{
		{"a ? in a quoted value", `x := SQLExecute("select 'a?b' as d, ?nA? as c");`, 3},
		{"a quote in a marker", `x := SQLExecute("select ?IIf(nA > 1, 'a', 'b')? as c");`, 3},
		{"a marker opening with a quote", `x := SQLExecute("select ?'k' + LimsString(nA)? as c");`, 3},
		{"quoted once joined", `x := SQLExecute("select '" + "x' || '?nA?' as c");`, 2},
		{"quoted once joined twice", `x := SQLExecute("select 'x' || '" + "y' || '?nA?' as c");`, 2},
		{"a marker once joined", `x := SQLExecute("select '" + s + "' || ?nA? || '" + s + "' as c");`, 3},
		{"a quoted value and a marker", `x := SQLExecute("select '?nA?' || ?nA? as c");`, 3},
		{"in parentheses", `x := SQLExecute(("select '?nA?' as c"));`, 2},
		{"two strings joined", `x := SQLExecute("select ?nA? as b" + " where 1 = 1");`, 3},
		{"kept in a variable", "s := \"select '?nA?' as c\";\nx := SQLExecute(s);", 0},
	} {
		s := NewSSLServer()
		uri := "file:///w/Main.srvscr"
		text := ":DECLARE nA, x, s;\nnA := 7;\ns := \"z\";\n" + c.sql + "\n:RETURN x;\n"
		openDocument(s, uri, text)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "nA")), NewName: "nB"})
		switch {
		case c.edits == 0 && err == nil:
			t.Errorf("%s: renamed, want refused", c.name)
		case c.edits > 0 && err != nil:
			t.Errorf("%s: %v", c.name, err)
		case c.edits > 0 && len(edit.Changes[protocol.DocumentUri(uri)]) != c.edits:
			t.Errorf("%s: %d edits, want %d", c.name, len(edit.Changes[protocol.DocumentUri(uri)]), c.edits)
		}
	}
}

// [spec feature.rename] — a new name that a :BEGININLINECODE body has as a
// word is refused where GetInlineCode lists the old name: the rename
// writes the new name into the list, which then fills the body's word in
// (the SSL runner: "x 1 nA" before renaming `nX` to `nA`, "x 1 1" after).
func TestRename_ToAWordOfAListedInlineBody(t *testing.T) {
	text := ":DECLARE nX, s;\nnX := 1;\n:BEGININLINECODE I;\nx nX nA\n:ENDINLINECODE;\ns := GetInlineCode(\"I\", {\"nX\"});\n:RETURN s;\n"
	for _, c := range []struct {
		to     string
		accept bool
	}{{"nA", false}, {"nB", true}, {"NA", true}} {
		s := NewSSLServer()
		uri := "file:///w/Main.srvscr"
		openDocument(s, uri, text)
		_, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, text, strings.Index(text, "nX")), NewName: c.to})
		if (err == nil) != c.accept {
			t.Errorf("to %s: %v, want accepted %v", c.to, err, c.accept)
		}
	}
}

// Prepare rename refuses for the reason rename gives (D20): a procedure
// reading a :PUBLIC an included script declares was told the name came
// from a caller or was a global.
func TestPrepareRename_GivesRenamesReason(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	const consts = ":PUBLIC gLimit;\ngLimit := 10;\n"
	const util = ":INCLUDE Core.Consts;\n:PROCEDURE Total;\n:DECLARE n;\nn := gLimit * 2;\n:RETURN n;\n:ENDPROC;\n"
	constsURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Consts.srvscr", consts)
	utilURI := writeAndIndex(t, wi, dir, "Server Scripts/Core/Util.srvscr", util)
	openDocument(s, constsURI, consts)
	openDocument(s, utilURI, util)
	at := placeOf(utilURI, util, strings.Index(util, "gLimit *")+1)
	_, prepared := s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: at})
	_, renamed := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "gCap"})
	if prepared == nil || renamed == nil || prepared.Error() != renamed.Error() {
		t.Errorf("prepare: %v\nrename: %v", prepared, renamed)
	}
}

// A call that runs a script by a name built or read where it runs, of
// text the file gives in a way rename does not fold (`AAdd(t,
// "App.Lib.Get")`), may run any script, which sees the variables of the
// code that runs it: a script that reads the name without declaring it
// refuses the rename, from it and to it (D21; the SSL runner: 10 before,
// "Variable [nA] is undefined!" after). With no such script, it renames.
func TestHandleRename_ScriptRunByANameNotFolded(t *testing.T) {
	const main = ":DECLARE nA, nX, t, a;\nnA := 5;\nnX := 1;\nt := {};\nAAdd(t, \"App.Lib.Get\");\na := ExecFunction(t[1]);\n:RETURN a + nX;\n"
	for _, c := range []struct {
		lib, at, newName string
		refused          bool
	}{
		{":PROCEDURE Get;\n:RETURN nA * 2;\n:ENDPROC;\n", "nA :=", "nB", true},
		{":PROCEDURE Get;\n:RETURN nA * 2;\n:ENDPROC;\n", "nX :=", "nA2", false},
		{":PROCEDURE Get;\n:RETURN nY * 2;\n:ENDPROC;\n", "nX :=", "nY", true},
		{":PROCEDURE Get;\n:RETURN 2;\n:ENDPROC;\n", "nA :=", "nB", false},
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		writeAndIndex(t, wi, dir, "Server Scripts/App/Lib.srvscr", c.lib)
		uri := writeAndIndex(t, wi, dir, "Server Scripts/App/Main.srvscr", main)
		openDocument(s, uri, main)
		edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, main, strings.Index(main, c.at)), NewName: c.newName})
		if refused := err != nil && strings.Contains(err.Error(), "runs a script by a name built or read where it runs"); refused != c.refused || !refused && edit == nil {
			t.Errorf("%q to %s with Lib %q: %v, %v; want refused %v", c.at, c.newName, c.lib, edit, err, c.refused)
		}
	}
}

// A procedure rename says it left the calls that may reach it by a name
// built where they run (D21; the SSL runner: "Procedure 'Get' was not
// found").
func TestHandleRename_ProcedureCalledByABuiltNameIsSaid(t *testing.T) {
	const lib = ":PROCEDURE Get;\n:RETURN 2;\n:ENDPROC;\n:PROCEDURE Other;\n:RETURN 3;\n:ENDPROC;\n"
	for body, n := range map[string]int{
		"t := \"App.Lib.\";\nt += \"Get\";\na := ExecFunction(t);\n":        1,
		"t := {};\nAAdd(t, \"App.Lib.Get\");\na := ExecFunction(t[1]);\n":   1,
		"a := ExecUdf(\"ExecFunction('App.Lib.\" + \"Get')\");\n":           1,
		"t := {};\nAAdd(t, \"App.Lib.Other\");\na := ExecFunction(t[1]);\n": 0,
	} {
		s := NewSSLServer()
		wi, dir := newResolverIndex(t)
		s.workspaceIndex = wi
		libURI := writeAndIndex(t, wi, dir, "Server Scripts/App/Lib.srvscr", lib)
		writeAndIndex(t, wi, dir, "Server Scripts/App/Main.srvscr", ":DECLARE a, t;\n"+body+":RETURN a;\n")
		openDocument(s, libURI, lib)
		var m messages
		if _, err := s.handleRename(m.context(), &protocol.RenameParams{TextDocumentPositionParams: placeOf(libURI, lib, len(":PROCEDURE G")), NewName: "Fetch"}); err != nil {
			t.Fatal(err)
		}
		if said := len(m.shown) == 1 && strings.Contains(m.shown[0].Message, fmt.Sprintf("left %d call", n)); said != (n > 0) {
			t.Errorf("%q: shown %+v, want %d left", body, m.shown, n)
		}
	}
}
