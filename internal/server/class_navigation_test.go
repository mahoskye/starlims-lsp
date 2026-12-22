package server

import (
	"fmt"
	"os"
	"sort"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// Classes in navigation: definition, hover, references, document highlight
// and completion follow `Me:Method()`, `Base:Method()`, a member of a
// variable whose class is settled, the class named by `:INHERIT` and
// `CreateUdObject`, and class fields (catalog/features/definition.md,
// "Classes"). All SSL here is written for these tests.

const (
	navBasePath  = "Server Scripts/Rules/BaseRule.srvscr"
	navDuePath   = "Server Scripts/Rules/DueRule.srvscr"
	navUsePath   = "Server Scripts/Rules/Use.srvscr"
	navOtherPath = "Server Scripts/Rules/OtherRule.srvscr"
	navElsePath  = "Server Scripts/Rules/Elsewhere.srvscr"

	navBase = ":CLASS BaseRule;\n" +
		":DECLARE nDays;\n" +
		"\n" +
		":PROCEDURE Constructor;\n" +
		"\tMe:nDays := 1;\n" +
		":ENDPROC;\n" +
		"\n" +
		"/*\n" +
		" * Description: How many days the rule allows.\n" +
		";\n" +
		":PROCEDURE Days;\n" +
		":PARAMETERS nExtra;\n" +
		":RETURN Me:nDays + nExtra;\n" +
		":ENDPROC;\n"

	navDue = ":CLASS DueRule;\n" +
		":INHERIT Rules.BaseRule;\n" +
		":DECLARE sName;\n" +
		"\n" +
		":PROCEDURE Check;\n" +
		":PARAMETERS nA;\n" +
		"\tMe:sName := \"x\";\n" +
		":RETURN Me:Double(nA) + Base:Days(2) + Me:Days(1) + Base:nDays;\n" +
		":ENDPROC;\n" +
		"\n" +
		":PROCEDURE Double;\n" +
		":PARAMETERS nA;\n" +
		":RETURN nA * 2;\n" +
		":ENDPROC;\n"

	navUse = ":DECLARE oRule, nA;\n" +
		"oRule := CreateUdObject(\"Rules.DueRule\");\n" +
		"nA := oRule:Check(1) + oRule:Days(2) + oRule:DOUBLE(3);\n" +
		"oRule:sName := \"y\";\n" +
		"nA := oRule:nDays;\n"

	// A class of its own with methods and a field of the same names: none
	// of its sites is a site of the classes above.
	navOther = ":CLASS OtherRule;\n" +
		":DECLARE sName, nDays;\n" +
		"\n" +
		":PROCEDURE Days;\n" +
		":RETURN Me:Double(Me:nDays);\n" +
		":ENDPROC;\n" +
		"\n" +
		":PROCEDURE Double;\n" +
		":PARAMETERS nA;\n" +
		"\tMe:sName := \"z\";\n" +
		":RETURN nA;\n" +
		":ENDPROC;\n"

	// Receivers nothing settles, and calls through the dispatcher.
	navElse = ":PROCEDURE Run;\n" +
		":PARAMETERS oGiven;\n" +
		":DECLARE oOther, oTwice;\n" +
		"oOther := CreateUdObject(\"Rules.OtherRule\");\n" +
		"oTwice := CreateUdObject(\"Rules.DueRule\");\n" +
		"oTwice := CreateUdObject(\"Rules.OtherRule\");\n" +
		":RETURN oGiven:Days(1) + oOther:Days() + oTwice:Double(2) + ExecFunction(\"Rules.BaseRule.Days\", {1}) + oOther:sName;\n" +
		":ENDPROC;\n"
)

// classWorkspace is a server over an indexed workspace that holds the
// files above, none of them open, with the client's text of each.
type classWorkspace struct {
	t    *testing.T
	s    *SSLServer
	wi   *WorkspaceIndex
	dir  string
	uri  map[string]string
	text map[string]string
}

func newClassWorkspace(t *testing.T, files map[string]string) *classWorkspace {
	t.Helper()
	w := &classWorkspace{t: t, s: NewSSLServer(), uri: map[string]string{}, text: map[string]string{}}
	w.wi, w.dir = newResolverIndex(t)
	w.s.workspaceIndex = w.wi
	for rel, content := range files {
		w.write(rel, content)
	}
	return w
}

func rulesWorkspace(t *testing.T) *classWorkspace {
	return newClassWorkspace(t, map[string]string{
		navBasePath: navBase, navDuePath: navDue, navUsePath: navUse, navOtherPath: navOther, navElsePath: navElse,
	})
}

// write puts a file on disk and into the index. The client's text of a
// closed file is the file as an editor reads it, without a byte-order mark.
func (w *classWorkspace) write(rel, content string) string {
	w.t.Helper()
	uri := writeAndIndex(w.t, w.wi, w.dir, rel, content)
	w.uri[rel] = uri
	if _, open := w.s.documents.GetDocument(uri); !open {
		w.text[rel] = strings.TrimPrefix(content, "\uFEFF")
	}
	return uri
}

// open opens rel with text, which need not be what is on disk.
func (w *classWorkspace) open(rel, text string) {
	openDocument(w.s, w.uri[rel], text)
	w.text[rel] = text
}

// openAll opens every file with the text on disk.
func (w *classWorkspace) openAll() {
	for rel := range w.uri {
		data, _ := os.ReadFile(uriToPath(w.uri[rel]))
		w.open(rel, string(data))
	}
}

// place is the position in rel's client text of the nth occurrence of
// needle, offset characters into it.
func (w *classWorkspace) place(rel, needle string, offset int) protocol.TextDocumentPositionParams {
	w.t.Helper()
	at := strings.Index(w.text[rel], needle)
	if at < 0 {
		w.t.Fatalf("%q is not in %s", needle, rel)
	}
	return placeOf(w.uri[rel], w.text[rel], at+offset)
}

// span is the range in rel's client text of name, the last word of the
// first occurrence of around.
func (w *classWorkspace) span(rel, around, name string) protocol.Location {
	w.t.Helper()
	at := strings.Index(w.text[rel], around)
	if at < 0 || !strings.HasSuffix(around, name) {
		w.t.Fatalf("%q is not in %s, or does not end with %q", around, rel, name)
	}
	at += len(around) - len(name)
	return protocol.Location{URI: w.uri[rel], Range: protocol.Range{Start: positionAt(w.text[rel], at), End: positionAt(w.text[rel], at+len(name))}}
}

// asked opens rel, the file the request is made in, when it is not open.
func (w *classWorkspace) asked(rel string) {
	if _, open := w.s.documents.GetDocument(w.uri[rel]); !open {
		data, _ := os.ReadFile(uriToPath(w.uri[rel]))
		w.open(rel, string(data))
	}
}

func (w *classWorkspace) definition(rel, needle string, offset int) []protocol.Location {
	w.t.Helper()
	w.asked(rel)
	def, err := w.s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: w.place(rel, needle, offset)})
	if err != nil {
		w.t.Fatal(err)
	}
	switch got := def.(type) {
	case nil:
		return nil
	case protocol.Location:
		return []protocol.Location{got}
	case []protocol.Location:
		return got
	default:
		w.t.Fatalf("definition answered a %T", def)
		return nil
	}
}

func (w *classWorkspace) hover(rel, needle string, offset int) string {
	w.t.Helper()
	w.asked(rel)
	hover, err := w.s.handleHover(nopContext, &protocol.HoverParams{TextDocumentPositionParams: w.place(rel, needle, offset)})
	if err != nil {
		w.t.Fatal(err)
	}
	if hover == nil {
		return ""
	}
	return hover.Contents.(protocol.MarkupContent).Value
}

func (w *classWorkspace) references(rel, needle string, offset int, declaration bool) []protocol.Location {
	w.t.Helper()
	w.asked(rel)
	refs, err := w.s.handleReferences(nopContext, &protocol.ReferenceParams{
		TextDocumentPositionParams: w.place(rel, needle, offset),
		Context:                    protocol.ReferenceContext{IncludeDeclaration: declaration}})
	if err != nil {
		w.t.Fatal(err)
	}
	return refs
}

func (w *classWorkspace) highlights(rel, needle string, offset int) []protocol.DocumentHighlight {
	w.t.Helper()
	w.asked(rel)
	marks, err := w.s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{TextDocumentPositionParams: w.place(rel, needle, offset)})
	if err != nil {
		w.t.Fatal(err)
	}
	return marks
}

// short names locations for a message: file name and start, sorted.
func (w *classWorkspace) short(locs []protocol.Location) []string {
	out := make([]string, 0, len(locs))
	for _, loc := range locs {
		name := loc.URI[strings.LastIndex(loc.URI, "/")+1:]
		out = append(out, fmt.Sprintf("%s %d:%d-%d", name, loc.Range.Start.Line, loc.Range.Start.Character, loc.Range.End.Character))
	}
	sort.Strings(out)
	return out
}

func (w *classWorkspace) wantLocations(what string, got []protocol.Location, want ...protocol.Location) {
	w.t.Helper()
	if g, x := strings.Join(w.short(got), ", "), strings.Join(w.short(want), ", "); g != x {
		w.t.Errorf("%s:\n got  %s\n want %s", what, g, x)
	}
}

// [spec feature.definition/A27] A method call is followed to the name of
// the procedure it reaches: `Me:` in the class or the nearest ancestor that
// declares it, `Base:` from the parent up, a variable from the class it was
// created as. The name is matched in any letter case, and the answer is
// the same whether the target is closed or open, from the start of the
// name to its end.
func TestClassNavigation_DefinitionFollowsAMethodCall(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		for _, c := range []struct {
			in, needle string
			skip       int
			to, header string
		}{
			{navDuePath, "Me:Double", 3, navDuePath, ":PROCEDURE Double"},
			{navDuePath, "Base:Days", 5, navBasePath, ":PROCEDURE Days"},
			{navDuePath, "Me:Days", 3, navBasePath, ":PROCEDURE Days"},
			{navUsePath, "oRule:Check", 6, navDuePath, ":PROCEDURE Check"},
			{navUsePath, "oRule:Days", 6, navBasePath, ":PROCEDURE Days"},
			{navUsePath, "oRule:DOUBLE", 6, navDuePath, ":PROCEDURE Double"},
			{navElsePath, "oOther:Days", 7, navOtherPath, ":PROCEDURE Days"},
		} {
			name := c.header[strings.LastIndex(c.header, " ")+1:]
			want := w.span(c.to, c.header, name)
			for _, into := range []int{0, 1, len(name)} {
				got := w.definition(c.in, c.needle, c.skip+into)
				w.wantLocations(fmt.Sprintf("opened %v: %s, %d into the name", opened, c.needle, into), got, want)
			}
			// On the receiver and on the colon the member is not asked for.
			if got := w.definition(c.in, c.needle, c.skip-1); len(got) == 1 && got[0] == want {
				t.Errorf("opened %v: %s: the colon answered as the method does", opened, c.needle)
			}
		}
	}
}

// [spec feature.definition/A27] The procedure's name is found in the text
// the client has: indented, after a character outside the Basic
// Multilingual Plane, on CR LF lines, behind a byte-order mark, moved or
// added in an open buffer that is not saved. So is the call.
func TestClassNavigation_DefinitionLandsOnTheNameInEveryShape(t *testing.T) {
	const child = ":CLASS DueRule;\n:INHERIT Rules.BaseRule;\n:PROCEDURE Check;\n:RETURN Me:Days(1);\n:ENDPROC;\n"
	for name, c := range map[string]struct {
		onDisk, opened string // the parent class; opened "" leaves it closed
		child          string // the asking class, when not the plain one
	}{
		"closed":                 {onDisk: ":CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n"},
		"closed, indented":       {onDisk: ":CLASS BaseRule;\n\t  :PROCEDURE   Days;\n\t:RETURN 1;\n\t:ENDPROC;\n"},
		"closed, longer letters": {onDisk: ":CLASS BaseRule;\n/* Größe 😀😀; :PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n"},
		"closed, CR LF":          {onDisk: ":CLASS BaseRule;\r\n:DECLARE nA;\r\n:PROCEDURE Days;\r\n:RETURN 1;\r\n:ENDPROC;\r\n"},
		"closed, a mark":         {onDisk: "\uFEFF:CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n"},
		"closed, another case":   {onDisk: ":class BaseRule;\n:procedure DAYS;\n:RETURN 1;\n:ENDPROC;\n"},
		"open, moved, not saved": {onDisk: ":CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n", opened: ":CLASS BaseRule;\n/* 😀 moved;\n\n   :PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n"},
		"open, added, not saved": {onDisk: ":CLASS BaseRule;\n:PROCEDURE First;\n:ENDPROC;\n", opened: ":CLASS BaseRule;\n:PROCEDURE First;\n:ENDPROC;\n/* 😀; :PROCEDURE Days;\n:ENDPROC;\n"},
		"open, with a kept mark": {onDisk: "\uFEFF:CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n", opened: "\uFEFF:CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n"},
		"the call on CR LF":      {onDisk: ":CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n", child: strings.ReplaceAll(child, "\n", "\r\n")},
		"the call after 😀":       {onDisk: ":CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n", child: strings.Replace(child, ":RETURN Me:Days", ":RETURN \"😀\" + Me:Days", 1)},
		"the call behind a mark": {onDisk: ":CLASS BaseRule;\n:PROCEDURE Days;\n:RETURN 1;\n:ENDPROC;\n", child: "\uFEFF" + child},
	} {
		asking := child
		if c.child != "" {
			asking = c.child
		}
		w := newClassWorkspace(t, map[string]string{navBasePath: c.onDisk, navDuePath: asking})
		if c.opened != "" {
			w.open(navBasePath, c.opened)
		}
		w.open(navDuePath, asking)
		header := ":PROCEDURE Days"
		for _, h := range []string{":PROCEDURE   Days", ":procedure DAYS"} {
			if strings.Contains(w.text[navBasePath], h) {
				header = h
			}
		}
		want := w.span(navBasePath, header, header[len(header)-4:])
		w.wantLocations(name, w.definition(navDuePath, "Me:Days", 4), want)
		if name == "the call behind a mark" || name == "the call after 😀" || name == "the call on CR LF" {
			refs := w.references(navBasePath, header, len(header)-2, false)
			w.wantLocations(name+": the call, from the header", refs, w.span(navDuePath, "Me:Days", "Days"))
		}
	}
}

// [spec feature.definition/A28] A procedure of a script the class includes
// is reached as `Me:Name()`: it comes after the class's own and before an
// ancestor's, and a script the included one includes is read too.
func TestClassNavigation_DefinitionFollowsAnIncludedProcedure(t *testing.T) {
	w := newClassWorkspace(t, map[string]string{
		"Server Scripts/Lab/Helpers.srvscr": ":PROCEDURE Normalize;\n:PARAMETERS sV;\n:RETURN Upper(sV);\n:ENDPROC;\n\n/*@private;\n:PROCEDURE Internal;\n:RETURN 1;\n:ENDPROC;\n\n:PROCEDURE Label;\n:RETURN \"helpers\";\n:ENDPROC;\n",
		"Server Scripts/Lab/More.srvscr":    ":INCLUDE Lab.Helpers;\n:INCLUDE Lab.More;\n:PROCEDURE Extra;\n:RETURN 1;\n:ENDPROC;\n",
		"Server Scripts/Lab/Root.srvscr":    ":CLASS Root;\n:PROCEDURE Label;\n:RETURN \"root\";\n:ENDPROC;\n:PROCEDURE Normalize;\n:RETURN 0;\n:ENDPROC;\n",
		"Server Scripts/Lab/Tagged.srvscr":  ":CLASS Tagged;\n:INHERIT Lab.Root;\n:INCLUDE Lab.More;\n:PROCEDURE Tag;\n:RETURN Me:Normalize(\"a\") + Me:Label() + Me:Internal() + Me:Extra() + Base:Label();\n:ENDPROC;\n",
		"Server Scripts/Lab/Child.srvscr":   ":CLASS Child;\n:INHERIT Lab.Tagged;\n:PROCEDURE Up;\n:RETURN Me:Normalize(\"c\");\n:ENDPROC;\n",
		"Server Scripts/Lab/Use.srvscr":     ":DECLARE oT;\noT := CreateUdObject(\"Lab.Child\");\n:RETURN oT:Normalize(\"b\");\n",
	})
	const helpers, more, root, tagged = "Server Scripts/Lab/Helpers.srvscr", "Server Scripts/Lab/More.srvscr", "Server Scripts/Lab/Root.srvscr", "Server Scripts/Lab/Tagged.srvscr"
	for _, c := range []struct {
		in, needle string
		skip       int
		to, header string
	}{
		{tagged, "Me:Normalize", 3, helpers, ":PROCEDURE Normalize"},
		{tagged, "Me:Label", 3, helpers, ":PROCEDURE Label"},
		{tagged, "Me:Internal", 3, helpers, ":PROCEDURE Internal"},
		{tagged, "Me:Extra", 3, more, ":PROCEDURE Extra"},
		{tagged, "Base:Label", 5, root, ":PROCEDURE Label"},
		{"Server Scripts/Lab/Child.srvscr", "Me:Normalize", 3, helpers, ":PROCEDURE Normalize"},
		{"Server Scripts/Lab/Use.srvscr", "oT:Normalize", 3, helpers, ":PROCEDURE Normalize"},
	} {
		name := c.header[strings.LastIndex(c.header, " ")+1:]
		w.wantLocations(c.in+" "+c.needle, w.definition(c.in, c.needle, c.skip+1), w.span(c.to, c.header, name))
	}
	// The included procedure's own header lists the calls that reach it.
	refs := w.references(helpers, ":PROCEDURE Normalize", 12, true)
	w.wantLocations("references to the included procedure", refs,
		w.span(helpers, ":PROCEDURE Normalize", "Normalize"),
		w.span(tagged, "Me:Normalize", "Normalize"),
		w.span("Server Scripts/Lab/Child.srvscr", "Me:Normalize", "Normalize"),
		w.span("Server Scripts/Lab/Use.srvscr", "oT:Normalize", "Normalize"))
}

// [spec feature.definition/A29] The class named by `:INHERIT` and by
// `CreateUdObject` is followed to the name on its `:CLASS` statement,
// wherever in the path or the string the cursor stands; the name on
// `:CLASS` answers itself. Two classes of one name are both answered, and
// a name no class file has is not.
func TestClassNavigation_DefinitionFollowsAClassName(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		w.write("Server Scripts/Rules/Brackets.srvscr", ":DECLARE o;\no := CreateUdObject([Rules.DueRule], {1});\no := CreateUdObject('rules.duerule');\n")
		w.write("Server Scripts/Rules/Late.srvscr", "/* 😀 a rule that comes late;\n\n  :CLASS   Late;\n:INHERIT Rules.Missing;\n")
		w.write("Server Scripts/Rules/UseLate.srvscr", ":DECLARE o;\no := CreateUdObject(\"Rules.Late\");\no := CreateUdObject(\"Rules.Missing\");\no := CreateUdObject(\"Rules.\" + sName);\n")
		if opened {
			w.openAll()
		}
		base := w.span(navBasePath, ":CLASS BaseRule", "BaseRule")
		due := w.span(navDuePath, ":CLASS DueRule", "DueRule")
		for _, into := range []int{0, 5, 6, len("Rules.BaseRule")} {
			w.wantLocations(fmt.Sprintf("opened %v: :INHERIT, %d into the path", opened, into), w.definition(navDuePath, "Rules.BaseRule", into), base)
		}
		for _, into := range []int{0, 7, len("Rules.DueRule")} {
			w.wantLocations(fmt.Sprintf("opened %v: CreateUdObject, %d into the string", opened, into), w.definition(navUsePath, "Rules.DueRule", into), due)
		}
		w.wantLocations("a bracket string", w.definition("Server Scripts/Rules/Brackets.srvscr", "[Rules.DueRule]", 3), due)
		w.wantLocations("another letter case", w.definition("Server Scripts/Rules/Brackets.srvscr", "rules.duerule", 3), due)
		w.wantLocations("a class statement below a comment", w.definition("Server Scripts/Rules/UseLate.srvscr", "Rules.Late", 8),
			w.span("Server Scripts/Rules/Late.srvscr", ":CLASS   Late", "Late"))
		w.wantLocations("the name on :CLASS", w.definition(navDuePath, ":CLASS DueRule", 9), due)
		w.wantLocations("a class nothing declares", w.definition("Server Scripts/Rules/UseLate.srvscr", "Rules.Missing", 8))
		w.wantLocations("a parent nothing declares", w.definition("Server Scripts/Rules/Late.srvscr", "Rules.Missing", 8))
		w.wantLocations("a name built from pieces", w.definition("Server Scripts/Rules/UseLate.srvscr", "\"Rules.\" +", 3))
		w.wantLocations("a script is not a class", w.definition(navElsePath, "Rules.OtherRule", 3), w.span(navOtherPath, ":CLASS OtherRule", "OtherRule"))

		// A second class of the name, in another folder: both are answered.
		w.write("Copy/Server Scripts/Rules/DueRule.srvscr", ":CLASS DueRule;\n:PROCEDURE Check;\n:ENDPROC;\n")
		w.wantLocations("two classes of one name", w.definition(navUsePath, "Rules.DueRule", 7), due,
			w.span("Copy/Server Scripts/Rules/DueRule.srvscr", ":CLASS DueRule", "DueRule"))
	}
}

// [spec feature.definition/A30] A field is followed to its `:DECLARE` in
// the class or the nearest ancestor that declares it, from `Me:`, `Base:`
// and a variable whose class is settled. A member no class in the chain
// declares keeps the answer it had.
func TestClassNavigation_DefinitionFollowsAField(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		sName := w.span(navDuePath, ":DECLARE sName", "sName")
		nDays := w.span(navBasePath, ":DECLARE nDays", "nDays")
		for _, c := range []struct {
			in, needle string
			skip       int
			want       protocol.Location
		}{
			{navDuePath, "Me:sName", 3, sName},
			{navDuePath, "Base:nDays", 5, nDays},
			{navBasePath, "Me:nDays", 3, nDays},
			{navUsePath, "oRule:sName", 6, sName},
			{navUsePath, "oRule:nDays", 6, nDays},
			{navOtherPath, "Me:sName", 3, w.span(navOtherPath, ":DECLARE sName", "sName")},
			{navOtherPath, "Me:nDays", 3, w.span(navOtherPath, ":DECLARE sName, nDays", "nDays")},
		} {
			for _, into := range []int{0, 2, 5} {
				w.wantLocations(fmt.Sprintf("opened %v: %s in %s, %d into the name", opened, c.needle, c.in, into),
					w.definition(c.in, c.needle, c.skip+into), c.want)
			}
		}
	}

	// A member the class does not declare: the object's own property, as
	// before, at the statement that first assigns it.
	const use = ":DECLARE oRule;\noRule := CreateUdObject(\"Rules.DueRule\");\noRule:sNote := \"n\";\noRule:sNote := oRule:sNote + \"!\";\n"
	w := rulesWorkspace(t)
	w.write("Server Scripts/Rules/Notes.srvscr", use)
	got := w.definition("Server Scripts/Rules/Notes.srvscr", "oRule:sNote + ", 7)
	w.wantLocations("a property the class does not declare", got, w.span("Server Scripts/Rules/Notes.srvscr", "oRule:sNote", "sNote"))
}

// [spec feature.definition/A31] Where the class is not settled or the walk
// up the classes cannot be made, a member is not followed: a parameter, a
// variable created as two classes, two class files of the name, a parent
// that resolves to nothing or to two, classes that inherit each other, a
// method no class in the chain declares, `Me:` outside a class.
func TestClassNavigation_UnsettledIsNotFollowed(t *testing.T) {
	w := rulesWorkspace(t)
	for _, c := range []struct {
		needle string
		skip   int
	}{
		{"oGiven:Days", 7}, {"oTwice:Double", 7},
	} {
		if got := w.definition(navElsePath, c.needle, c.skip+1); got != nil {
			t.Errorf("%s: want nothing, got %v", c.needle, w.short(got))
		}
		if got := w.hover(navElsePath, c.needle, c.skip+1); got != "" {
			t.Errorf("%s: want no hover, got %q", c.needle, got)
		}
	}

	// A method the chain does not declare, one every object has, and Me
	// in a file that is no class.
	w.write("Server Scripts/Rules/Loose.srvscr", ":DECLARE o;\no := CreateUdObject(\"Rules.DueRule\");\no:Gone(1);\no:AddProperty(\"a\");\nMe:Days(1);\nBase:Days(1);\n")
	for _, needle := range []string{"o:Gone", "o:AddProperty", "Me:Days", "Base:Days"} {
		if got := w.definition("Server Scripts/Rules/Loose.srvscr", needle, len(needle)-2); got != nil {
			t.Errorf("%s: want nothing, got %v", needle, w.short(got))
		}
	}

	// :INHERIT in a file that is no class names no parent: only a class
	// inherits, so neither the path nor `Base:` is followed.
	const stray = "Server Scripts/Rules/Stray.srvscr"
	w.write(stray, ":DECLARE nA;\n:INHERIT Rules.BaseRule;\nnA := Base:Days(1) + Base:nDays + Me:Days(2);\n")
	for _, c := range []struct {
		needle string
		skip   int
	}{{"Rules.BaseRule", 7}, {"Base:Days", 6}, {"Base:nDays", 6}, {"Me:Days", 4}} {
		if got := w.definition(stray, c.needle, c.skip); got != nil {
			t.Errorf("%s in a file that is no class: want nothing, got %v", c.needle, w.short(got))
		}
		if got := w.hover(stray, c.needle, c.skip); got != "" {
			t.Errorf("%s in a file that is no class: want no hover, got %q", c.needle, got)
		}
	}

	// Two class files answer to the name: neither is followed into.
	w.write("Copy/Server Scripts/Rules/DueRule.srvscr", ":CLASS DueRule;\n:DECLARE sName;\n:PROCEDURE Check;\n:ENDPROC;\n")
	if got := w.definition(navUsePath, "oRule:Check", 7); got != nil {
		t.Errorf("a method of two classes of one name: want nothing, got %v", w.short(got))
	}
	if got := w.definition(navUsePath, "oRule:nDays", 7); got != nil {
		t.Errorf("a field of two classes of one name: want nothing, got %v", w.short(got))
	}

	// A parent that is two files, or none: the class's own members are
	// followed, the inherited ones are not.
	for name, files := range map[string]map[string]string{
		"two parents": {
			"Server Scripts/Rules/BaseRule.srvscr":      navBase,
			"Copy/Server Scripts/Rules/BaseRule.srvscr": navBase,
			navDuePath: navDue,
		},
		"no parent": {navDuePath: navDue},
		"a loop": {
			navDuePath:  navDue,
			navBasePath: ":CLASS BaseRule;\n:INHERIT Rules.DueRule;\n:PROCEDURE Other;\n:RETURN Me:Days(1) + Me:Gone();\n:ENDPROC;\n",
		},
		"its own parent": {
			navDuePath:  strings.Replace(navDue, "Rules.BaseRule", "Rules.DueRule", 1),
			navBasePath: navBase,
		},
	} {
		w := newClassWorkspace(t, files)
		w.wantLocations(name+": its own method", w.definition(navDuePath, "Me:Double", 4), w.span(navDuePath, ":PROCEDURE Double", "Double"))
		for _, needle := range []string{"Me:Days", "Base:Days", "Base:nDays"} {
			if got := w.definition(navDuePath, needle, len(needle)-2); got != nil {
				t.Errorf("%s: %s: want nothing, got %v", name, needle, w.short(got))
			}
			if got := w.hover(navDuePath, needle, len(needle)-2); got != "" {
				t.Errorf("%s: %s: want no hover, got %q", name, needle, got)
			}
			if got := w.references(navDuePath, needle, len(needle)-2, true); len(got) > 0 && strings.HasPrefix(needle, "Base:D") && name != "a loop" {
				for _, loc := range got {
					if loc.URI != w.uri[navDuePath] {
						t.Errorf("%s: %s: a reference in another file: %v", name, needle, w.short(got))
					}
				}
			}
		}
		if name == "a loop" {
			if got := w.definition(navBasePath, "Me:Gone", 4); got != nil {
				t.Errorf("a loop: a method nothing declares: want nothing, got %v", w.short(got))
			}
		}
	}

	// A class that names itself as its parent, and two that name each
	// other: `Base:` has no parent to ask, `Me:` still reaches the class's
	// own.
	w = newClassWorkspace(t, map[string]string{
		"Server Scripts/Rules/Selfish.srvscr": ":CLASS Selfish;\n:INHERIT Rules.Selfish;\n:DECLARE nA;\n:PROCEDURE Go;\n:RETURN Me:Go() + Base:Go() + Base:nA + Me:nA;\n:ENDPROC;\n",
		"Server Scripts/Rules/LoopA.srvscr":   ":CLASS LoopA;\n:INHERIT Rules.LoopB;\n:PROCEDURE A;\n:RETURN Me:B() + Base:A() + Base:B();\n:ENDPROC;\n",
		"Server Scripts/Rules/LoopB.srvscr":   ":CLASS LoopB;\n:INHERIT Rules.LoopA;\n:PROCEDURE B;\n:RETURN Me:A();\n:ENDPROC;\n",
	})
	const selfish, loopA, loopB = "Server Scripts/Rules/Selfish.srvscr", "Server Scripts/Rules/LoopA.srvscr", "Server Scripts/Rules/LoopB.srvscr"
	w.wantLocations("Me: in a class that is its own parent", w.definition(selfish, "Me:Go", 4), w.span(selfish, ":PROCEDURE Go", "Go"))
	w.wantLocations("Me: field in a class that is its own parent", w.definition(selfish, "Me:nA", 4), w.span(selfish, ":DECLARE nA", "nA"))
	w.wantLocations("Base: in a class that is its own parent", w.definition(selfish, "Base:Go", 6))
	w.wantLocations("Base: field in a class that is its own parent", w.definition(selfish, "Base:nA", 6))
	w.wantLocations("Me: through a circle", w.definition(loopA, "Me:B", 3), w.span(loopB, ":PROCEDURE B", "B"))
	w.wantLocations("Base: to the parent in a circle", w.definition(loopA, "Base:B", 5), w.span(loopB, ":PROCEDURE B", "B"))
	w.wantLocations("Base: round a circle to the class itself", w.definition(loopA, "Base:A", 5))

	// A file being typed: nothing to follow yet, and no fault.
	for _, text := range []string{
		":CLASS ;\n:INHERIT Rules.;\n:PROCEDURE Check;\n:RETURN Me:Days(1) + Me: + Base:;\n",
		":CLASS DueRule;\n:INHERIT ;\n:PROCEDURE Check;\n:RETURN Me:Days(\n",
		":CLASS DueRule;\n:INHERIT Rules.BaseRule\n:PROCEDURE\n:RETURN Me:Days",
	} {
		w := newClassWorkspace(t, map[string]string{navBasePath: navBase, navDuePath: navDue})
		w.open(navDuePath, text)
		for offset := 0; offset <= len(text); offset++ {
			at := placeOf(w.uri[navDuePath], text, offset)
			_, _ = w.s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: at})
			_, _ = w.s.handleHover(nopContext, &protocol.HoverParams{TextDocumentPositionParams: at})
			_, _ = w.s.handleReferences(nopContext, &protocol.ReferenceParams{TextDocumentPositionParams: at, Context: protocol.ReferenceContext{IncludeDeclaration: true}})
			_, _ = w.s.handleDocumentHighlight(nopContext, &protocol.DocumentHighlightParams{TextDocumentPositionParams: at})
			_, _ = w.s.handleCompletion(nopContext, &protocol.CompletionParams{TextDocumentPositionParams: at})
		}
	}
}

// [spec feature.definition/A31] Without a workspace index a class still
// follows `Me:` to its own members; what lies in another file is not known.
func TestClassNavigation_WithoutAnIndex(t *testing.T) {
	s := newTestServerWithDocument(navDue)
	ask := func(needle string, skip int) any {
		def, err := s.handleDefinition(nopContext, &protocol.DefinitionParams{TextDocumentPositionParams: placeOf(testURI, navDue, strings.Index(navDue, needle)+skip)})
		if err != nil {
			t.Fatal(err)
		}
		return def
	}
	at := strings.Index(navDue, ":PROCEDURE Double") + len(":PROCEDURE ")
	want := protocol.Location{URI: testURI, Range: protocol.Range{Start: positionAt(navDue, at), End: positionAt(navDue, at+len("Double"))}}
	if got := ask("Me:Double", 4); got != want {
		t.Errorf("Me:Double with no index: got %+v, want %+v", got, want)
	}
	for _, needle := range []string{"Me:Days", "Base:Days", "Rules.BaseRule"} {
		if got := ask(needle, len(needle)-2); got != nil {
			t.Errorf("%s with no index: want nothing, got %+v", needle, got)
		}
	}
}

// [spec feature.hover/A33] Hover on a method call says what the procedure
// it reaches says of itself, and which class declares it.
func TestClassNavigation_HoverOnAMethodCall(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		for _, c := range []struct {
			in, needle string
			skip       int
			want       []string
		}{
			{navDuePath, "Me:Double", 4, []string{"**Double**", "*Method of class `Rules.DueRule`*", "- `nA`", "**Location:** Line 11-14"}},
			{navDuePath, "Base:Days", 6, []string{"**Days**", "*Method of class `Rules.BaseRule`*", "How many days the rule allows.", "- `nExtra`", "**Location:** Line 11-14"}},
			{navDuePath, "Me:Days", 4, []string{"**Days**", "*Method of class `Rules.BaseRule`*", "- `nExtra`"}},
			{navUsePath, "oRule:Check", 7, []string{"**Check**", "*Method of class `Rules.DueRule`*", "- `nA`"}},
			{navUsePath, "oRule:Days", 7, []string{"**Days**", "*Method of class `Rules.BaseRule`*"}},
		} {
			got := w.hover(c.in, c.needle, c.skip)
			for _, part := range c.want {
				if !strings.Contains(got, part) {
					t.Errorf("opened %v: hover on %s lacks %q:\n%s", opened, c.needle, part, got)
				}
			}
		}
	}
	w := newClassWorkspace(t, map[string]string{
		"Server Scripts/Lab/Helpers.srvscr": ":PROCEDURE Normalize;\n:PARAMETERS sV;\n:RETURN Upper(sV);\n:ENDPROC;\n",
		"Server Scripts/Lab/Tagged.srvscr":  ":CLASS Tagged;\n:INCLUDE Lab.Helpers;\n:PROCEDURE Tag;\n:RETURN Me:Normalize(\"a\");\n:ENDPROC;\n",
	})
	if got := w.hover("Server Scripts/Lab/Tagged.srvscr", "Me:Normalize", 4); !strings.Contains(got, "*Procedure of `Lab.Helpers`, included by class `Lab.Tagged`*") || !strings.Contains(got, "- `sV`") {
		t.Errorf("hover on an included procedure:\n%s", got)
	}
}

// [spec feature.hover/A34] Hover on a class name, in `:INHERIT`, in
// `CreateUdObject` and on `:CLASS`, names the class, its parent and its
// file, and counts what it declares.
func TestClassNavigation_HoverOnAClassName(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		due := "**Rules.DueRule**\n\n*Class*\n\n**Inherits:** `Rules.BaseRule`\n\n**File:** `Server Scripts/Rules/DueRule.srvscr`\n\n1 field(s), 2 method(s)"
		base := "**Rules.BaseRule**\n\n*Class*\n\n**File:** `Server Scripts/Rules/BaseRule.srvscr`\n\n1 field(s), 2 method(s)"
		if got := w.hover(navUsePath, "Rules.DueRule", 8); got != due {
			t.Errorf("opened %v: hover in CreateUdObject:\n%s\nwant\n%s", opened, got, due)
		}
		if got := w.hover(navDuePath, "Rules.BaseRule", 2); got != base {
			t.Errorf("opened %v: hover in :INHERIT:\n%s\nwant\n%s", opened, got, base)
		}
		if got := w.hover(navDuePath, ":CLASS DueRule", 9); got != due {
			t.Errorf("opened %v: hover on :CLASS:\n%s\nwant\n%s", opened, got, due)
		}
		// The keywords keep their own hover.
		for _, needle := range []string{":CLASS", ":INHERIT"} {
			if got := w.hover(navDuePath, needle, 3); strings.Contains(got, "*Class*") || got == "" {
				t.Errorf("opened %v: hover on the keyword %s:\n%s", opened, needle, got)
			}
		}
		w.write("Copy/Server Scripts/Rules/DueRule.srvscr", ":CLASS DueRule;\n")
		if got := w.hover(navUsePath, "Rules.DueRule", 8); !strings.Contains(got, "+1 other match(es)") {
			t.Errorf("opened %v: hover on a name two classes have:\n%s", opened, got)
		}
	}
}

// [spec feature.hover/A35] Hover on a field, at a use and on its own
// `:DECLARE`, says it is a field and of which class, and where it is
// declared as an editor counts the place.
func TestClassNavigation_HoverOnAField(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		w.write("Server Scripts/Rules/Wide.srvscr", ":CLASS Wide;\r\n/* 😀; :DECLARE nA, nWide;\r\n:PROCEDURE Go;\r\n\tnA := 1;\r\n:RETURN Me:nWide + nA;\r\n:ENDPROC;\r\n")
		if opened {
			w.openAll()
		}
		sName := "**sName**\n\n*field of class `Rules.DueRule`*\n\n**Declared at:** Line 3, Column 10"
		nDays := "**nDays**\n\n*field of class `Rules.BaseRule`*\n\n**Declared at:** Line 2, Column 10"
		for _, c := range []struct {
			in, needle string
			skip       int
			want       string
		}{
			{navDuePath, "Me:sName", 4, sName},
			{navDuePath, ":DECLARE sName", 10, sName},
			{navUsePath, "oRule:sName", 7, sName},
			{navDuePath, "Base:nDays", 6, nDays},
			{navUsePath, "oRule:nDays", 7, nDays},
			{navBasePath, ":DECLARE nDays", 10, nDays},
			// The column counts UTF-16 units, as the definition's range does.
			{"Server Scripts/Rules/Wide.srvscr", "Me:nWide", 4, "**nWide**\n\n*field of class `Rules.Wide`*\n\n**Declared at:** Line 2, Column 21"},
			{"Server Scripts/Rules/Wide.srvscr", ", nWide", 3, "**nWide**\n\n*field of class `Rules.Wide`*\n\n**Declared at:** Line 2, Column 21"},
		} {
			if got := w.hover(c.in, c.needle, c.skip); got != c.want {
				t.Errorf("opened %v: hover on %s in %s:\n%s\nwant\n%s", opened, c.needle, c.in, got, c.want)
			}
		}
		// A variable of a method is no field, and neither is a script's own.
		if got := w.hover(navDuePath, ":PARAMETERS nA", 13); !strings.Contains(got, "parameter") {
			t.Errorf("opened %v: hover on a method's parameter:\n%s", opened, got)
		}
		if got := w.hover(navUsePath, ":DECLARE oRule", 10); strings.Contains(got, "field") || got == "" {
			t.Errorf("opened %v: hover on a script's variable:\n%s", opened, got)
		}
	}
}

// [spec feature.references/A32] References to a method, asked from its
// header or from any call of it, are the header and every call that
// reaches that procedure: through `Me` and `Base` in the class and the
// classes that inherit it, on a variable whose class is settled, in open
// files and closed ones, next to the calls through the dispatcher.
func TestClassNavigation_ReferencesToAMethod(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		days := []protocol.Location{
			w.span(navBasePath, ":PROCEDURE Days", "Days"),
			w.span(navDuePath, "Base:Days", "Days"),
			w.span(navDuePath, "Me:Days", "Days"),
			w.span(navUsePath, "oRule:Days", "Days"),
			w.span(navElsePath, "\"Rules.BaseRule.Days", "Rules.BaseRule.Days"),
		}
		for _, from := range []struct {
			in, needle string
			skip       int
		}{
			{navBasePath, ":PROCEDURE Days", 12}, {navDuePath, "Base:Days", 6}, {navDuePath, "Me:Days", 4}, {navUsePath, "oRule:Days", 7},
		} {
			w.wantLocations(fmt.Sprintf("opened %v: Days from %s in %s", opened, from.needle, from.in), w.references(from.in, from.needle, from.skip, true), days...)
			w.wantLocations(fmt.Sprintf("opened %v: Days from %s in %s, without the declaration", opened, from.needle, from.in),
				w.references(from.in, from.needle, from.skip, false), days[1:]...)
		}
		double := []protocol.Location{
			w.span(navDuePath, ":PROCEDURE Double", "Double"),
			w.span(navDuePath, "Me:Double", "Double"),
			w.span(navUsePath, "oRule:DOUBLE", "DOUBLE"),
		}
		w.wantLocations(fmt.Sprintf("opened %v: Double from its header", opened), w.references(navDuePath, ":PROCEDURE Double", 12, true), double...)
		w.wantLocations(fmt.Sprintf("opened %v: Double from a call", opened), w.references(navUsePath, "oRule:DOUBLE", 8, true), double...)
		// The other class's methods of the same names are its own.
		w.wantLocations(fmt.Sprintf("opened %v: the other class's Days", opened), w.references(navOtherPath, ":PROCEDURE Days", 12, true),
			w.span(navOtherPath, ":PROCEDURE Days", "Days"), w.span(navElsePath, "oOther:Days", "Days"))
		w.wantLocations(fmt.Sprintf("opened %v: the other class's Double", opened), w.references(navOtherPath, "Me:Double", 4, true),
			w.span(navOtherPath, ":PROCEDURE Double", "Double"), w.span(navOtherPath, "Me:Double", "Double"))
	}

	// A call taken out of an open buffer and not saved is no longer listed,
	// and one added there is.
	w := rulesWorkspace(t)
	w.open(navUsePath, strings.Replace(navUse, "oRule:Days(2)", "2", 1)+"nA := oRule:Days(7);\n/* 😀; nA := oRule:Days(8);\n")
	text := w.text[navUsePath]
	second := strings.LastIndex(text, "oRule:Days") + len("oRule:")
	w.wantLocations("an open buffer is read as it is", w.references(navBasePath, ":PROCEDURE Days", 12, false),
		w.span(navDuePath, "Base:Days", "Days"), w.span(navDuePath, "Me:Days", "Days"), w.span(navUsePath, "oRule:Days", "Days"),
		protocol.Location{URI: w.uri[navUsePath], Range: protocol.Range{Start: positionAt(text, second), End: positionAt(text, second+4)}},
		w.span(navElsePath, "\"Rules.BaseRule.Days", "Rules.BaseRule.Days"))
}

// [spec feature.references/A33] References to a class, asked from its
// `:CLASS` statement, a `CreateUdObject` or an `:INHERIT`, are that
// statement's name and every create and inherit that names the class.
func TestClassNavigation_ReferencesToAClass(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		due := []protocol.Location{
			w.span(navDuePath, ":CLASS DueRule", "DueRule"),
			w.span(navUsePath, "\"Rules.DueRule", "Rules.DueRule"),
			w.span(navElsePath, "\"Rules.DueRule", "Rules.DueRule"),
		}
		w.wantLocations(fmt.Sprintf("opened %v: from :CLASS", opened), w.references(navDuePath, ":CLASS DueRule", 8, true), due...)
		w.wantLocations(fmt.Sprintf("opened %v: from a create", opened), w.references(navUsePath, "Rules.DueRule", 8, true), due...)
		w.wantLocations(fmt.Sprintf("opened %v: from a create, without the declaration", opened), w.references(navUsePath, "Rules.DueRule", 8, false), due[1:]...)
		base := []protocol.Location{
			w.span(navBasePath, ":CLASS BaseRule", "BaseRule"),
			w.span(navDuePath, ":INHERIT Rules.BaseRule", "Rules.BaseRule"),
		}
		w.wantLocations(fmt.Sprintf("opened %v: from :INHERIT", opened), w.references(navDuePath, "Rules.BaseRule", 9, true), base...)
		w.wantLocations(fmt.Sprintf("opened %v: from the parent's :CLASS", opened), w.references(navBasePath, ":CLASS BaseRule", 8, true), base...)
	}
}

// [spec feature.references/A34] References to a field, asked from its
// `:DECLARE` or from a use, are the declaration and every `Me:`, `Base:`
// and settled-variable use that reaches that field, and no like-named
// field of another class.
func TestClassNavigation_ReferencesToAField(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		if opened {
			w.openAll()
		}
		sName := []protocol.Location{
			w.span(navDuePath, ":DECLARE sName", "sName"),
			w.span(navDuePath, "Me:sName", "sName"),
			w.span(navUsePath, "oRule:sName", "sName"),
		}
		w.wantLocations(fmt.Sprintf("opened %v: sName from its declaration", opened), w.references(navDuePath, ":DECLARE sName", 10, true), sName...)
		w.wantLocations(fmt.Sprintf("opened %v: sName from a use", opened), w.references(navUsePath, "oRule:sName", 7, true), sName...)
		w.wantLocations(fmt.Sprintf("opened %v: sName from Me, without the declaration", opened), w.references(navDuePath, "Me:sName", 4, false), sName[1:]...)
		w.wantLocations(fmt.Sprintf("opened %v: sName from its declaration, without it", opened), w.references(navDuePath, ":DECLARE sName", 10, false), sName[1:]...)
		nDays := []protocol.Location{
			w.span(navBasePath, ":DECLARE nDays", "nDays"),
			w.nth(navBasePath, "Me:nDays", 0, 3, 5),
			w.nth(navBasePath, "Me:nDays", 1, 3, 5),
			w.span(navDuePath, "Base:nDays", "nDays"),
			w.span(navUsePath, "oRule:nDays", "nDays"),
		}
		w.wantLocations(fmt.Sprintf("opened %v: nDays from its declaration", opened), w.references(navBasePath, ":DECLARE nDays", 10, true), nDays...)
		w.wantLocations(fmt.Sprintf("opened %v: nDays from Base", opened), w.references(navDuePath, "Base:nDays", 6, true), nDays...)
		// The other class's fields of the same names are its own.
		w.wantLocations(fmt.Sprintf("opened %v: the other class's sName", opened), w.references(navOtherPath, "Me:sName", 4, true),
			w.span(navOtherPath, ":DECLARE sName", "sName"), w.span(navOtherPath, "Me:sName", "sName"), w.span(navElsePath, "oOther:sName", "sName"))
	}
}

// [spec feature.document_highlight/A12] Document highlight marks what
// references list in the file: a method's header and its calls through
// `Me` and `Base`, a field's declaration and its uses, a class's name.
func TestClassNavigation_HighlightAgreesWithReferences(t *testing.T) {
	w := rulesWorkspace(t)
	w.write("Server Scripts/Rules/Twice.srvscr", ":CLASS Twice;\n:INHERIT Rules.BaseRule;\n:DECLARE nSeen;\n:PROCEDURE Go;\n\tMe:nSeen := Me:Days(1) + Base:Days(2) + Me:Twice();\n:RETURN Me:nSeen;\n:ENDPROC;\n:PROCEDURE Twice;\n:RETURN Me:Go();\n:ENDPROC;\n")
	w.openAll()
	const twice = "Server Scripts/Rules/Twice.srvscr"
	for _, c := range []struct {
		in, needle string
		skip       int
	}{
		{navDuePath, ":PROCEDURE Double", 12}, {navDuePath, "Me:Double", 4},
		{navDuePath, "Me:Days", 4}, {navDuePath, "Base:Days", 6},
		{navBasePath, ":PROCEDURE Days", 12},
		{navDuePath, ":DECLARE sName", 10}, {navDuePath, "Me:sName", 4},
		{navBasePath, ":DECLARE nDays", 10}, {navBasePath, "Me:nDays", 4},
		{navUsePath, "oRule:Check", 7}, {navUsePath, "oRule:sName", 7}, {navUsePath, "Rules.DueRule", 8},
		{navDuePath, ":CLASS DueRule", 9}, {navDuePath, "Rules.BaseRule", 8},
		{twice, "Me:Days", 4}, {twice, "Base:Days", 6}, {twice, "Me:nSeen", 4}, {twice, ":PROCEDURE Twice", 12}, {twice, "Me:Go", 4},
	} {
		var want []string
		for _, ref := range w.references(c.in, c.needle, c.skip, true) {
			if ref.URI == w.uri[c.in] {
				want = append(want, fmt.Sprintf("%d:%d-%d", ref.Range.Start.Line, ref.Range.Start.Character, ref.Range.End.Character))
			}
		}
		var got []string
		for _, mark := range w.highlights(c.in, c.needle, c.skip) {
			got = append(got, fmt.Sprintf("%d:%d-%d", mark.Range.Start.Line, mark.Range.Start.Character, mark.Range.End.Character))
		}
		sort.Strings(want)
		sort.Strings(got)
		if len(want) == 0 || strings.Join(got, ", ") != strings.Join(want, ", ") {
			t.Errorf("highlight on %s in %s: got %v, want the references in the file %v", c.needle, c.in, got, want)
		}
	}

	// A declaration and an assignment are writes, a call and a read reads.
	kinds := map[string]protocol.DocumentHighlightKind{}
	for _, mark := range w.highlights(twice, "Me:nSeen", 4) {
		kinds[fmt.Sprintf("%d:%d", mark.Range.Start.Line, mark.Range.Start.Character)] = *mark.Kind
	}
	if kinds["2:9"] != protocol.DocumentHighlightKindWrite || kinds["4:4"] != protocol.DocumentHighlightKindWrite || kinds["5:11"] != protocol.DocumentHighlightKindRead {
		t.Errorf("highlight kinds of a field: %v", kinds)
	}
	for _, mark := range w.highlights(navDuePath, "Me:Double", 4) {
		want := protocol.DocumentHighlightKindRead
		if mark.Range.Start.Line == 10 {
			want = protocol.DocumentHighlightKindWrite
		}
		if *mark.Kind != want {
			t.Errorf("highlight kind of a method at line %d: %v", mark.Range.Start.Line, *mark.Kind)
		}
	}

	// A member nothing is known of stays unmarked, as before.
	if got := w.highlights(navElsePath, "oGiven:Days", 8); got != nil {
		t.Errorf("highlight on a member of an unsettled receiver: %+v", got)
	}
}

// [spec feature.completion/A28] After a variable whose class is settled,
// completion offers the members of that class as `Me:` does inside it: its
// fields and methods, the inherited ones, never `Constructor`, and the
// properties the script itself gave the object.
func TestClassNavigation_CompletionAfterAnObjectOfAClass(t *testing.T) {
	for _, opened := range []bool{false, true} {
		w := rulesWorkspace(t)
		const use = ":DECLARE oRule, oPlain;\noRule := CreateUdObject(\"Rules.DueRule\");\noRule:sNote := \"n\";\noPlain := CreateUdObject();\noPlain:sTag := 1;\noRule:\noPlain:\n"
		w.write("Server Scripts/Rules/Typing.srvscr", use)
		if opened {
			w.openAll()
		}
		w.open("Server Scripts/Rules/Typing.srvscr", use)
		uri := w.uri["Server Scripts/Rules/Typing.srvscr"]
		for _, trigger := range []bool{true, false} {
			items := completeAt(t, w.s, uri, use, strings.Index(use, "oRule:\n")+len("oRule:"), trigger)
			wantLabels(t, fmt.Sprintf("opened %v, trigger %v: after oRule:", opened, trigger), items, "sName", "Check", "Double", "nDays", "Days", "sNote")
			if item := findCompletionItem(items, "Check"); item == nil || item.Kind == nil || *item.Kind != protocol.CompletionItemKindMethod ||
				item.InsertText == nil || *item.InsertText != "Check(${1:nA})" || item.Detail == nil || *item.Detail != "Rules.DueRule method" {
				t.Errorf("Check must be a method of Rules.DueRule that inserts its call, got %+v", item)
			}
			if item := findCompletionItem(items, "Days"); item == nil || item.Detail == nil || *item.Detail != "Rules.BaseRule method (inherited)" {
				t.Errorf("Days must be marked as inherited, got %+v", item)
			}
			if item := findCompletionItem(items, "sName"); item == nil || item.Kind == nil || *item.Kind != protocol.CompletionItemKindField {
				t.Errorf("sName must be a field, got %+v", item)
			}
			// An object of no class keeps the list it had.
			plain := completeAt(t, w.s, uri, use, strings.Index(use, "oPlain:\n")+len("oPlain:"), trigger)
			wantLabels(t, "after an object of no class", plain, "sTag")
		}
	}

	// Typing the member's name keeps the list, and a class that is two
	// files, or a variable created as two classes, offers nothing of either.
	w := rulesWorkspace(t)
	const typed = ":DECLARE oRule;\noRule := CreateUdObject(\"Rules.DueRule\");\noRule:Ch\n"
	w.write("Server Scripts/Rules/Typing.srvscr", typed)
	w.open("Server Scripts/Rules/Typing.srvscr", typed)
	uri := w.uri["Server Scripts/Rules/Typing.srvscr"]
	wantLabels(t, "after oRule:Ch", completeAt(t, w.s, uri, typed, strings.Index(typed, "oRule:Ch")+len("oRule:Ch"), false), "sName", "Check", "Double", "nDays", "Days")
	w.write("Copy/Server Scripts/Rules/DueRule.srvscr", ":CLASS DueRule;\n:PROCEDURE Stray;\n:ENDPROC;\n")
	if items := completeAt(t, w.s, uri, typed, strings.Index(typed, "oRule:Ch")+len("oRule:"), true); len(items) != 0 {
		t.Errorf("two classes of one name: want no member, got %v", sortedLabels(items))
	}
	const twice = ":DECLARE oRule;\noRule := CreateUdObject(\"Rules.OtherRule\");\noRule := CreateUdObject(\"Rules.BaseRule\");\noRule:\n"
	w.open("Server Scripts/Rules/Typing.srvscr", twice)
	if items := completeAt(t, w.s, uri, twice, strings.Index(twice, "oRule:\n")+len("oRule:"), true); len(items) != 0 {
		t.Errorf("a variable created as two classes: want no member, got %v", sortedLabels(items))
	}
}

// At the places definition follows into a class, rename is as it was: a
// member name, a class name and a field are not renamed, and a method is
// renamed from its header in its own file only (feature.rename, known
// gaps). Nothing here starts renaming another symbol of the same name.
func TestClassNavigation_RenameIsAsItWas(t *testing.T) {
	w := rulesWorkspace(t)
	w.openAll()
	for _, c := range []struct {
		in, needle string
		skip       int
	}{
		{navDuePath, "Me:Double", 4}, {navDuePath, "Base:Days", 6}, {navDuePath, "Me:Days", 4}, {navDuePath, "Me:sName", 4},
		{navDuePath, "Base:nDays", 6}, {navDuePath, "Rules.BaseRule", 8}, {navDuePath, ":CLASS DueRule", 9}, {navDuePath, ":DECLARE sName", 10},
		{navUsePath, "oRule:Check", 7}, {navUsePath, "oRule:sName", 7}, {navUsePath, "Rules.DueRule", 8},
	} {
		at := w.place(c.in, c.needle, c.skip)
		if prepared, _ := w.s.handlePrepareRename(nopContext, &protocol.PrepareRenameParams{TextDocumentPositionParams: at}); prepared != nil {
			t.Errorf("prepare rename on %s in %s: want nothing, got %+v", c.needle, c.in, prepared)
		}
		if edit, _ := w.s.handleRename(nopContext, &protocol.RenameParams{TextDocumentPositionParams: at, NewName: "Renamed"}); edit != nil {
			t.Errorf("rename on %s in %s: want no edit, got %+v", c.needle, c.in, edit)
		}
	}
}

// nth is the range, length characters long, that starts skip characters
// into the nth occurrence (from 0) of needle in rel's client text.
func (w *classWorkspace) nth(rel, needle string, n, skip, length int) protocol.Location {
	w.t.Helper()
	text, at := w.text[rel], -1
	for i := 0; i <= n; i++ {
		next := strings.Index(text[at+1:], needle)
		if next < 0 {
			w.t.Fatalf("%q does not stand %d times in %s", needle, n+1, rel)
		}
		at += 1 + next
	}
	return protocol.Location{URI: w.uri[rel], Range: protocol.Range{Start: positionAt(text, at+skip), End: positionAt(text, at+skip+length)}}
}

// completeAt requests completion at the offset of text, the open document
// uri's text, on the typed `:` (trigger) or as an explicit invocation.
func completeAt(t *testing.T, s *SSLServer, uri, text string, offset int, trigger bool) []protocol.CompletionItem {
	t.Helper()
	params := &protocol.CompletionParams{TextDocumentPositionParams: placeOf(uri, text, offset)}
	if trigger {
		colon := ":"
		params.Context = &protocol.CompletionContext{TriggerKind: protocol.CompletionTriggerKindTriggerCharacter, TriggerCharacter: &colon}
	}
	result, err := s.handleCompletion(nopContext, params)
	if err != nil {
		t.Fatal(err)
	}
	items, _ := result.([]protocol.CompletionItem)
	return items
}

// [spec feature.definition/A29] [spec feature.definition/A30] The index
// keeps, of a class file that is not open, where the class's name and each
// field's name stand, and the field sites of any file apart from the sites
// the call graph draws.
func TestClassNavigation_WhatTheIndexKeeps(t *testing.T) {
	w := newClassWorkspace(t, map[string]string{
		navBasePath: "\uFEFF/* 😀 the base;\r\n  :CLASS   BaseRule;\r\n/* 😀; :DECLARE nDays, sLabel;\r\n:PROCEDURE Days;\r\n:RETURN Me:nDays;\r\n:ENDPROC;\r\n",
		navUsePath:  navUse,
	})
	fs, _ := w.wi.FileSymbolsFor(w.uri[navBasePath])
	if fs.ClassName != "BaseRule" || fs.ClassNameRange.Start.Line != 1 || fs.ClassNameRange.Start.Character != 11 || fs.ClassNameRange.End.Character != 19 {
		t.Errorf("the class name: %q at %+v", fs.ClassName, fs.ClassNameRange)
	}
	if len(fs.ClassFields) != 2 || fs.ClassFields[0].Name != "nDays" || fs.ClassFields[0].Range.Start.Line != 2 || fs.ClassFields[0].Range.Start.Character != 15 ||
		fs.ClassFields[1].Name != "sLabel" || fs.ClassFields[1].Range.Start.Character != 22 || fs.ClassFields[1].Range.End.Character != 28 {
		t.Errorf("the fields: %+v", fs.ClassFields)
	}
	if len(fs.FieldSites) != 1 || fs.FieldSites[0].Raw != "Me:nDays" || len(fs.ClassSites) != 0 {
		t.Errorf("the class file's sites: field %+v, others %+v", fs.FieldSites, fs.ClassSites)
	}
	use, _ := w.wi.FileSymbolsFor(w.uri[navUsePath])
	var field, graph []string
	for _, site := range use.FieldSites {
		field = append(field, site.Raw)
	}
	for _, site := range use.ClassSites {
		graph = append(graph, site.Raw)
	}
	if strings.Join(field, " ") != "oRule:sName oRule:nDays" || strings.Join(graph, " ") != "Rules.DueRule oRule:Check oRule:Days oRule:DOUBLE" {
		t.Errorf("the script's sites: field %v, others %v", field, graph)
	}
	if script, _ := w.wi.FileSymbolsFor(w.uri[navUsePath]); script.ClassName != "" || script.ClassFields != nil {
		t.Errorf("a script declares no class: %q %+v", script.ClassName, script.ClassFields)
	}

	// The call graph draws what it drew: no edge for a field.
	graphResult, err := w.s.handleCallGraph(&CallGraphParams{})
	if err != nil {
		t.Fatal(err)
	}
	for _, edge := range graphResult.Edges {
		if strings.Contains(edge.Target, "nDays") || strings.Contains(edge.Target, "sName") {
			t.Errorf("the call graph drew a field: %+v", edge)
		}
	}
}

// [spec feature.definition/A27] A data source written in SSL follows a
// class as a script does, and the SQL of one written in SQL names none.
func TestClassNavigation_InADataSource(t *testing.T) {
	const rows, plain = "Data Sources/Rules/Rows.ds", "Data Sources/Rules/Plain.ds"
	w := rulesWorkspace(t)
	w.write(rows, ":PARAMETERS nA;\n:DECLARE oRule;\noRule := CreateUdObject(\"Rules.DueRule\");\n:RETURN oRule:Check(nA) + oRule:nDays;\n")
	w.write(plain, ":PARAMETERS nA := 1;\nSELECT A FROM T WHERE B = @nA AND C = 'Rules.DueRule' /* oRule:Check(1) */\n")
	w.wantLocations("a method", w.definition(rows, "oRule:Check", 7), w.span(navDuePath, ":PROCEDURE Check", "Check"))
	w.wantLocations("a field", w.definition(rows, "oRule:nDays", 7), w.span(navBasePath, ":DECLARE nDays", "nDays"))
	w.wantLocations("a class", w.definition(rows, "Rules.DueRule", 7), w.span(navDuePath, ":CLASS DueRule", "DueRule"))
	if got := w.references(navDuePath, ":PROCEDURE Check", 12, false); !strings.Contains(strings.Join(w.short(got), " "), "Rows.ds 3:14-19") {
		t.Errorf("the data source's call is a reference: %v", w.short(got))
	}
	for _, needle := range []string{"Rules.DueRule", "oRule:Check"} {
		if got := w.definition(plain, needle, 7); got != nil {
			t.Errorf("%s in SQL: want nothing, got %v", needle, w.short(got))
		}
		if got := w.hover(plain, needle, 7); got != "" {
			t.Errorf("%s in SQL: want no hover, got %q", needle, got)
		}
	}
}

// [spec feature.definition/A27] [spec feature.references/A32] A call
// with white space or a line break at its colon is followed as one written
// without (feature.call_graph A24).
func TestClassNavigation_SpaceAroundTheColon(t *testing.T) {
	w := rulesWorkspace(t)
	const spaced = "Server Scripts/Rules/Spaced.srvscr"
	w.write(spaced, ":DECLARE oRule, n;\noRule := CreateUdObject(\"Rules.DueRule\");\nn := oRule: Days(1) + oRule\n\t:Check(2);\n:RETURN n;\n")
	want := w.span(navBasePath, ":PROCEDURE Days", "Days")
	w.wantLocations("oRule: Days", w.definition(spaced, "Days(1)", 1), want)
	w.wantLocations("oRule\\n:Check", w.definition(spaced, "Check(2)", 1), w.span(navDuePath, ":PROCEDURE Check", "Check"))
	found := false
	for _, loc := range w.references(navBasePath, ":PROCEDURE Days", len(":PROCEDURE D"), true) {
		found = found || loc.URI == w.uri[spaced]
	}
	if !found {
		t.Error("references to Days leave out the call written with a space")
	}
}
