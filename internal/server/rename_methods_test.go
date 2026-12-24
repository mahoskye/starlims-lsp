package server

import (
	"os"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// Rename of a method (catalog/features/rename.md, "Methods"). All SSL
// here is written for these tests.

const (
	mthShapePath  = "Server Scripts/Rules/Shape.srvscr"
	mthSquarePath = "Server Scripts/Rules/Square.srvscr"
	mthRoundPath  = "Server Scripts/Rules/Round.srvscr"
	mthUsePath    = "Server Scripts/Rules/Use.srvscr"

	mthShape  = ":CLASS Shape;\n\n:PROCEDURE Area;\n\t:RETURN 2;\n:ENDPROC;\n\n:PROCEDURE Twice;\n\t:RETURN Me:Area() * 2;\n:ENDPROC;\n"
	mthSquare = ":CLASS Square;\n:INHERIT Rules.Shape;\n\n:PROCEDURE Thrice;\n\t:RETURN Base:Area() * 3 + me:AREA();\n:ENDPROC;\n"
	mthUse    = ":DECLARE oSquare;\noSquare := CreateUdObject(\"Rules.Square\");\n:RETURN oSquare:Area();\n"
)

// rename renames the method named on rel's header; it returns the text of
// every edited file after the edit, by path, and what was shown.
func (w *classWorkspace) rename(rel, method, newName string) (map[string]string, string, error) {
	w.t.Helper()
	w.asked(rel)
	m := &messages{}
	edit, err := w.s.handleRename(m.context(), &protocol.RenameParams{TextDocumentPositionParams: w.place(rel, ":PROCEDURE "+method, 12), NewName: newName})
	after := map[string]string{}
	if edit != nil {
		for path, uri := range w.uri {
			if edits := edit.Changes[uri]; len(edits) > 0 {
				after[path] = applyProtocolEdits(w.text[path], edits)
			}
		}
		if len(after) != len(edit.Changes) {
			w.t.Errorf("an edit to a file the test does not know: %+v", edit.Changes)
		}
	}
	var shown []string
	for _, s := range m.shown {
		shown = append(shown, s.Message)
	}
	return after, strings.Join(shown, "\n"), err
}

func wantTexts(t *testing.T, got, want map[string]string) {
	t.Helper()
	for path, text := range want {
		if got[path] != text {
			t.Errorf("%s:\n got  %q\n want %q", path, got[path], text)
		}
	}
	for path := range got {
		if _, ok := want[path]; !ok {
			t.Errorf("%s was edited: %q", path, got[path])
		}
	}
}

// [spec feature.rename/A12] [spec feature.rename/A45] From the header, the
// `Me:`, `Base:` and settled-variable calls that reach the method are
// renamed, in open files and closed ones, and nothing is left to say.
func TestRenameMethod_EditsTheCallsThatReachIt(t *testing.T) {
	for _, open := range []bool{false, true} {
		w := newClassWorkspace(t, map[string]string{mthShapePath: mthShape, mthSquarePath: mthSquare, mthUsePath: mthUse})
		if open {
			w.openAll()
		}
		got, shown, err := w.rename(mthShapePath, "Area", "Size")
		if err != nil || shown != "" {
			t.Errorf("open %v: error %v, message %q; want neither", open, err, shown)
		}
		wantTexts(t, got, map[string]string{
			mthShapePath:  strings.ReplaceAll(mthShape, "Area", "Size"),
			mthSquarePath: ":CLASS Square;\n:INHERIT Rules.Shape;\n\n:PROCEDURE Thrice;\n\t:RETURN Base:Size() * 3 + me:Size();\n:ENDPROC;\n",
			mthUsePath:    strings.ReplaceAll(mthUse, "Area", "Size"),
		})
	}
}

// [spec feature.rename/A45] A closed caller changed on disk after it was
// indexed is edited where its call is now.
func TestRenameMethod_ReadsAClosedCallerFromDisk(t *testing.T) {
	w := newClassWorkspace(t, map[string]string{mthShapePath: mthShape, mthSquarePath: mthSquare})
	moved := ":CLASS Square;\n:INHERIT Rules.Shape;\n/* moved down;\n/* and again;\n:PROCEDURE Thrice;\n:RETURN Base:Area();\n:ENDPROC;\n"
	if err := os.WriteFile(uriToPath(w.uri[mthSquarePath]), []byte(moved), 0o600); err != nil {
		t.Fatal(err)
	}
	w.text[mthSquarePath] = moved
	got, _, _ := w.rename(mthShapePath, "Area", "Size")
	if want := strings.ReplaceAll(moved, "Area", "Size"); got[mthSquarePath] != want {
		t.Errorf("got %q, want %q", got[mthSquarePath], want)
	}
}

// [spec feature.rename/A46] Calls that reach an override stay, and the
// class that has it is named: it keeps the old name.
func TestRenameMethod_AnOverrideKeepsItsCalls(t *testing.T) {
	round := ":CLASS Round;\n:INHERIT Rules.Shape;\n\n:PROCEDURE Area;\n\t:RETURN Base:Area() + Me:Area();\n:ENDPROC;\n"
	use := ":DECLARE oRound;\noRound := CreateUdObject(\"Rules.Round\");\n:RETURN oRound:Area();\n"
	w := newClassWorkspace(t, map[string]string{mthShapePath: mthShape, mthRoundPath: round, mthUsePath: use})
	got, shown, err := w.rename(mthShapePath, "Area", "Size")
	if err != nil {
		t.Fatal(err)
	}
	wantTexts(t, got, map[string]string{
		mthShapePath: strings.ReplaceAll(mthShape, "Area", "Size"),
		mthRoundPath: strings.Replace(round, "Base:Area", "Base:Size", 1),
	})
	if !strings.Contains(shown, "'Rules.Round' has a method Area") || strings.Contains(shown, "Rename left") {
		t.Errorf("message: %q; want the override named and no call left", shown)
	}

	// Asked from the override, the parent's own calls stay.
	got, shown, _ = w.rename(mthRoundPath, "Area", "Size")
	wantTexts(t, got, map[string]string{
		mthRoundPath: ":CLASS Round;\n:INHERIT Rules.Shape;\n\n:PROCEDURE Size;\n\t:RETURN Base:Area() + Me:Size();\n:ENDPROC;\n",
		mthUsePath:   strings.ReplaceAll(use, "Area", "Size"),
	})
	if !strings.Contains(shown, "'Rules.Shape' has a method Area") {
		t.Errorf("message: %q; want the parent's method named", shown)
	}
}

// [spec feature.rename/A47] A call on a receiver nothing settles is left
// and counted, one on an object of a built-in class is not one of them,
// and a like-named method of a class apart is neither edited nor said.
func TestRenameMethod_UnsettledCallsAreLeftAndSaid(t *testing.T) {
	given := ":PROCEDURE Run;\n:PARAMETERS oGiven;\n:DECLARE oMail;\noMail := Email{};\noMail:Area();\n:RETURN oGiven:Area() + Eval({|o| o:Area()}, oGiven);\n:ENDPROC;\n"
	apart := ":CLASS Apart;\n:PROCEDURE Area;\n:RETURN Me:Area();\n:ENDPROC;\n"
	// The parent calls what only its child has.
	parent := ":CLASS Parent;\n:PROCEDURE Run;\n:RETURN Me:Area();\n:ENDPROC;\n"
	child := ":CLASS Child;\n:INHERIT Rules.Parent;\n:PROCEDURE Area;\n:RETURN 1;\n:ENDPROC;\n"
	w := newClassWorkspace(t, map[string]string{
		"Server Scripts/Rules/Given.srvscr": given, "Server Scripts/Rules/Apart.srvscr": apart,
		"Server Scripts/Rules/Parent.srvscr": parent, "Server Scripts/Rules/Child.srvscr": child,
	})
	got, shown, err := w.rename("Server Scripts/Rules/Child.srvscr", "Area", "Size")
	if err != nil {
		t.Fatal(err)
	}
	wantTexts(t, got, map[string]string{"Server Scripts/Rules/Child.srvscr": strings.ReplaceAll(child, "Area", "Size")})
	if !strings.Contains(shown, "Rename left 3 calls of Area") || !strings.Contains(shown, "Given.srvscr (2)") || !strings.Contains(shown, "Parent.srvscr (1)") || strings.Contains(shown, "Apart") {
		t.Errorf("message: %q", shown)
	}
}

// [spec feature.rename/A48] A procedure of a script a class includes is a
// method of that class: its calls on the class's objects are edited, and
// `Me:` in the script itself, whichever class's it is, is left and said.
func TestRenameMethod_AProcedureAClassIncludes(t *testing.T) {
	lib := ":PROCEDURE Total;\n:RETURN 3;\n:ENDPROC;\n\n:PROCEDURE Other;\n:RETURN Me:Total();\n:ENDPROC;\n"
	class := ":CLASS Holder;\n:INCLUDE Rules.Lib;\n:PROCEDURE Get;\n:RETURN Me:Total();\n:ENDPROC;\n"
	use := ":DECLARE o;\no := CreateUdObject(\"Rules.Holder\");\n:RETURN o:Total();\n"
	w := newClassWorkspace(t, map[string]string{
		incLibPath: lib, "Server Scripts/Rules/Holder.srvscr": class, mthUsePath: use,
	})
	got, shown, err := w.rename(incLibPath, "Total", "Sum")
	if err != nil {
		t.Fatal(err)
	}
	wantTexts(t, got, map[string]string{
		incLibPath:                           strings.Replace(lib, "Total", "Sum", 1),
		"Server Scripts/Rules/Holder.srvscr": strings.ReplaceAll(class, "Total", "Sum"),
		mthUsePath:                           strings.ReplaceAll(use, "Total", "Sum"),
	})
	if !strings.Contains(shown, "Rename left 1 call of Total") || !strings.Contains(shown, "Lib.srvscr (1)") {
		t.Errorf("message: %q", shown)
	}
}

// [spec feature.rename/A45] Without a workspace index the class's own
// `Me:` calls are renamed with it.
func TestRenameMethod_WithoutAnIndex(t *testing.T) {
	s := NewSSLServer()
	uri := pathToURI("/ws/Shape.ssl")
	openDocument(s, uri, mthShape)
	edit, err := s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: placeOf(uri, mthShape, strings.Index(mthShape, "Area")), NewName: "Size"})
	if err != nil || edit == nil {
		t.Fatalf("got %+v, %v", edit, err)
	}
	if got, want := applyProtocolEdits(mthShape, edit.Changes[uri]), strings.ReplaceAll(mthShape, "Area", "Size"); got != want {
		t.Errorf("got %q, want %q", got, want)
	}
}

// [spec feature.rename/A47] A call that an include which is not certain
// may take is left and counted: the method may be that script's.
func TestRenameMethod_AnIncludeThatIsNotCertain(t *testing.T) {
	const shape, kind = "R/Shape.ssl", "R/K.ssl"
	area := ":PROCEDURE Area;\n:RETURN 1;\n:ENDPROC;\n"
	use := ":DECLARE o;\no := CreateUdObject(\"R.K\");\n:RETURN o:Area();\n"
	for _, c := range []struct {
		name, include, libs string
		left                bool
	}{
		{"one of two scripts, which have the method", "Lib", area, true},
		{"one of two scripts, which do not", "Lib", ":PROCEDURE Other;\n:ENDPROC;\n", false},
		{"a script that is not there", "Zed.Gone", area, true},
	} {
		class := ":CLASS K;\n:INHERIT R.Shape;\n:INCLUDE " + c.include + ";\n:PROCEDURE T;\n:RETURN Me:Area();\n:ENDPROC;\n"
		w := newClassWorkspace(t, map[string]string{
			shape: ":CLASS Shape;\n" + area, kind: class, "A/Lib.ssl": c.libs, "B/Lib.ssl": c.libs, "R/Use.ssl": use,
		})
		got, shown, err := w.rename(shape, "Area", "Size")
		if err != nil {
			t.Fatal(err)
		}
		want := map[string]string{shape: strings.Replace(":CLASS Shape;\n"+area, "Area", "Size", 1)}
		if !c.left {
			want[kind], want["R/Use.ssl"] = strings.Replace(class, "Area", "Size", 1), strings.Replace(use, "Area", "Size", 1)
		}
		wantTexts(t, got, want)
		if said := strings.Contains(shown, "Rename left 2 calls of Area"); said != c.left {
			t.Errorf("%s: message %q", c.name, shown)
		}
	}
}

// [spec feature.rename/A47] A variable that a code block, SetByName or an
// assignment within an expression assigns is of no settled class.
func TestRenameMethod_AVariableAssignedOtherThanByAStatement(t *testing.T) {
	shape := ":CLASS Shape;\n:PROCEDURE Area;\n:RETURN 1;\n:ENDPROC;\n"
	for line, left := range map[string]bool{
		"fn := {|x| o := x};":                                   true,
		"fn := {|x| Eval({|y| o := y}, x)};":                    true,
		"SetByName(\"o\", CreateUdObject(\"R.Other\"));":        true,
		":IF Empty(o := CreateUdObject(\"R.Other\"));\n:ENDIF;": true,
		"fn := {|o| o := 1};":                                   false,
		"fn := {|x| x:o := 1};":                                 false,
	} {
		use := ":DECLARE o, fn;\no := CreateUdObject(\"R.Shape\");\n" + line + "\n:RETURN o:Area();\n"
		w := newClassWorkspace(t, map[string]string{"R/Shape.ssl": shape, "R/Use.ssl": use})
		got, shown, err := w.rename("R/Shape.ssl", "Area", "Size")
		if err != nil {
			t.Fatal(err)
		}
		if edited := got["R/Use.ssl"] != ""; edited == left || strings.Contains(shown, "Rename left 1 call") != left {
			t.Errorf("%s: edited %v, message %q; want left %v", line, edited, shown, left)
		}
	}
}

// [spec feature.rename/A47] The header of a SQL data source is read for
// calls whether the file is open or closed.
func TestRenameMethod_AClosedSQLDataSource(t *testing.T) {
	const source = "Lab/P.ds"
	for _, open := range []bool{false, true} {
		w := newClassWorkspace(t, map[string]string{
			"R/Shape.ssl": ":CLASS Shape;\n:PROCEDURE Area;\n:RETURN 1;\n:ENDPROC;\n",
			source:        ":PARAMETERS p := CreateUdObject(\"R.Shape\"):Area();\nSELECT 1 FROM X WHERE A = @p\n",
		})
		if open {
			w.openAll()
		}
		_, shown, err := w.rename("R/Shape.ssl", "Area", "Size")
		if err != nil || !strings.Contains(shown, "P.ds (1)") {
			t.Errorf("open %v: message %q, error %v", open, shown, err)
		}
	}
}
