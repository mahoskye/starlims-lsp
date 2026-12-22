package providers

import (
	"reflect"
	"testing"

	"starlims-lsp/internal/lexer"
	"starlims-lsp/internal/parser"
)

// What class navigation reads of a file: its member sites, the field ones
// included, the class its :CLASS statement declares, its fields and the
// class a variable is settled as. All SSL here is written for these tests.

// [spec feature.definition/A30] A member that is not called is a field
// site, under the limits a method call has: Me, Base, or a variable whose
// class is settled, and never the member of a member.
func TestExtractClassMemberSites_FieldSites(t *testing.T) {
	src := `:CLASS RushRule;
:INHERIT Rules.DueRule;
:PROCEDURE Counts;
:PARAMETERS oGiven;
	oRule := CreateUdObject("Rules.DueRule");
	Me:nSeen := oRule:nDays + Base:nDays + Me:Open() + oGiven:nDays + Me:oChild:nDeep + oRule:aRows[1];
:ENDPROC;`
	tokens := lexer.NewLexer(src).Tokenize()
	type brief struct {
		kind        ClassSiteKind
		raw, class  string
		start, stop int
	}
	var got []brief
	for _, site := range ExtractClassMemberSites(tokens) {
		if site.Kind == ClassMethod || site.Kind == ClassField {
			name := site.NameRange()
			got = append(got, brief{site.Kind, site.Raw, site.Class, name.Start.Character, name.End.Character})
		}
	}
	line := "\tMe:nSeen := oRule:nDays + Base:nDays + Me:Open() + oGiven:nDays + Me:oChild:nDeep + oRule:aRows[1];"
	at := func(prefix string) int { return len(prefix) }
	want := []brief{
		{ClassField, "Me:nSeen", "", at("\tMe:"), at("\tMe:nSeen")},
		{ClassField, "oRule:nDays", "Rules.DueRule", at("\tMe:nSeen := oRule:"), at("\tMe:nSeen := oRule:nDays")},
		{ClassField, "Base:nDays", "", at("\tMe:nSeen := oRule:nDays + Base:"), at("\tMe:nSeen := oRule:nDays + Base:nDays")},
		{ClassMethod, "Me:Open", "", at("\tMe:nSeen := oRule:nDays + Base:nDays + Me:"), at("\tMe:nSeen := oRule:nDays + Base:nDays + Me:Open")},
		{ClassField, "Me:oChild", "", at("\tMe:nSeen := oRule:nDays + Base:nDays + Me:Open() + oGiven:nDays + Me:"), at("\tMe:nSeen := oRule:nDays + Base:nDays + Me:Open() + oGiven:nDays + Me:oChild")},
		{ClassField, "oRule:aRows", "Rules.DueRule", len(line) - len("aRows[1];"), len(line) - len("[1];")},
	}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("member sites:\n got  %+v\n want %+v", got, want)
	}

	// The call graph's sites are these without the field ones.
	for _, site := range ExtractClassSites(tokens) {
		if site.Kind == ClassField {
			t.Errorf("ExtractClassSites gave a field site: %+v", site)
		}
	}
	if all, graph := len(ExtractClassMemberSites(tokens)), len(ExtractClassSites(tokens)); all != graph+5 {
		t.Errorf("%d sites with the field ones, %d without: want 5 apart", all, graph)
	}
}

// [spec feature.definition/A27] [spec feature.definition/A29] The cursor is
// on a site from the start of the member's name, or of the class target, to
// its end, and not on the receiver, the colon or the quotes.
func TestClassSiteAt(t *testing.T) {
	src := "o := CreateUdObject(\"Rules.DueRule\");\nnA := [😀] + o:Check(1) + o:nDays;\n"
	sites := ExtractClassMemberSites(lexer.NewLexer(src).Tokenize())
	col := func(prefix string) int { return len([]rune(prefix)) + 1 }
	for _, c := range []struct {
		line, column int
		raw          string
	}{
		{1, col("o := CreateUdObject(") + 0, ""},
		{1, col("o := CreateUdObject(\""), "Rules.DueRule"},
		{1, col("o := CreateUdObject(\"Rules.DueRule"), "Rules.DueRule"},
		{1, col("o := CreateUdObject(\"Rules.DueRule\""), ""},
		{2, col("nA := [😀] + o"), ""},
		{2, col("nA := [😀] + o:"), "o:Check"},
		{2, col("nA := [😀] + o:Check"), "o:Check"},
		{2, col("nA := [😀] + o:Check("), ""},
		{2, col("nA := [😀] + o:Check(1) + o:nD"), "o:nDays"},
		{2, col("nA := [😀] + o:Check(1) + o:nDays;"), ""},
	} {
		site, ok := ClassSiteAt(sites, c.line, c.column)
		if ok != (c.raw != "") || site.Raw != c.raw {
			t.Errorf("at %d:%d: got %q (%v), want %q", c.line, c.column, site.Raw, ok, c.raw)
		}
	}
}

// [spec feature.completion/A28] The class of a variable is the one its
// procedure settles, read where the variable stands.
func TestSettledClass(t *testing.T) {
	src := `:PROCEDURE One;
:PARAMETERS oGiven;
	oRule := CreateUdObject("Rules.DueRule");
	oTwice := CreateUdObject("Rules.DueRule");
	oTwice := CreateUdObject("Rules.BaseRule");
	oPlain := CreateUdObject();
	oGiven := CreateUdObject("Rules.DueRule");
	x := oRule:a + oTwice:a + oPlain:a + oGiven:a + Me:oRule:a;
:ENDPROC;
:PROCEDURE Two;
	x := oRule:a;
:ENDPROC;`
	tokens := lexer.NewLexer(src).Tokenize()
	var got []string
	for i, tok := range tokens {
		if tok.Type == lexer.TokenIdentifier && i+1 < len(tokens) && tokens[i+1].Text == ":" {
			got = append(got, tok.Text+"="+SettledClass(tokens, i))
		}
	}
	want := []string{"oRule=Rules.DueRule", "oTwice=", "oPlain=", "oGiven=", "Me=", "oRule=", "oRule="}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("settled classes: got %v, want %v", got, want)
	}
	if SettledClass(tokens, -1) != "" || SettledClass(tokens, len(tokens)) != "" {
		t.Error("an index outside the tokens must settle nothing")
	}
}

// [spec feature.definition/A29] The class a file declares is the name on
// its first statement, wherever that stands; a file that starts with
// anything else is no class.
func TestClassStatement(t *testing.T) {
	for _, c := range []struct {
		src     string
		name    string
		isClass bool
		at      Range
	}{
		{":CLASS DueRule;\n", "DueRule", true, Range{Start: Position{0, 7}, End: Position{0, 14}}},
		{"/* 😀 header;\n\n\t:class   Late;\n", "Late", true, Range{Start: Position{2, 10}, End: Position{2, 14}}},
		{":CLASS\n  Below;\n", "Below", true, Range{Start: Position{1, 2}, End: Position{1, 7}}},
		{"  :CLASS ;\n", "", true, Range{Start: Position{0, 2}, End: Position{0, 2}}},
		{":CLASS", "", true, Range{}},
		{":DECLARE a;\n:CLASS Late;\n", "", false, Range{}},
		{"", "", false, Range{}},
	} {
		name, at, isClass := ClassStatement(lexer.NewLexer(c.src).Tokenize())
		if name != c.name || isClass != c.isClass || at != c.at {
			t.Errorf("%q: got %q %v %+v, want %q %v %+v", c.src, name, isClass, at, c.name, c.isClass, c.at)
		}
	}
}

// [spec feature.definition/A30] A field's place is its name in the
// :DECLARE that first declares it, in characters.
func TestClassFieldDecls(t *testing.T) {
	src := ":CLASS Wide;\n/* 😀; :DECLARE nA, nWide;\n:DECLARE nA;\n:PROCEDURE Go;\n:PARAMETERS nP;\n:DECLARE nLocal;\n:ENDPROC;\n"
	tokens := lexer.NewLexer(src).Tokenize()
	p := parser.NewParser(tokens)
	procs := p.ExtractProcedures(p.Parse())
	got := ClassFieldDecls(procs, p.ExtractVariables())
	want := []ClassFieldDecl{
		{Name: "nA", Range: Range{Start: Position{1, 15}, End: Position{1, 17}}},
		{Name: "nWide", Range: Range{Start: Position{1, 19}, End: Position{1, 24}}},
	}
	if !reflect.DeepEqual(got, want) {
		t.Errorf("fields: got %+v, want %+v", got, want)
	}
}

// [spec feature.hover/A33] [spec feature.hover/A34] [spec feature.hover/A35]
func TestRenderClassHovers(t *testing.T) {
	method := RenderClassMethodHover(WorkspaceProcInfo{Name: "Days", Parameters: []string{"nExtra"}, StartLine: 8, EndLine: 11}, "*Method of class `Rules.BaseRule`*")
	if want := "**Days**\n\n*Method of class `Rules.BaseRule`*\n\n**Parameters:**\n- `nExtra`\n\n**Location:** Line 8-11"; method != want {
		t.Errorf("method hover:\n%s\nwant\n%s", method, want)
	}
	if got, want := RenderClassHover("Rules.BaseRule", "", "", 0, 1, 0), "**Rules.BaseRule**\n\n*Class*\n\n0 field(s), 1 method(s)"; got != want {
		t.Errorf("class hover:\n%s\nwant\n%s", got, want)
	}
	if got, want := RenderClassFieldHover("nDays", "Rules.BaseRule", 2, 10), "**nDays**\n\n*field of class `Rules.BaseRule`*\n\n**Declared at:** Line 2, Column 10"; got != want {
		t.Errorf("field hover:\n%s\nwant\n%s", got, want)
	}
}

// [spec feature.document_highlight/A12] The name on :CLASS is a
// declaration, as the name on :PROCEDURE is.
func TestHighlightsOf_ClassNameIsAWrite(t *testing.T) {
	src := ":CLASS DueRule;\n:INHERIT Rules.BaseRule;\n:PROCEDURE Go;\n\tMe:nA := Me:nA + 1;\n:ENDPROC;\n"
	tokens := lexer.NewLexer(src).Tokenize()
	got := HighlightsOf(src, tokens, []Range{
		{Start: Position{0, 7}, End: Position{0, 14}},
		{Start: Position{1, 9}, End: Position{1, 23}},
		{Start: Position{2, 11}, End: Position{2, 13}},
		{Start: Position{3, 4}, End: Position{3, 6}},
		{Start: Position{3, 13}, End: Position{3, 15}},
	})
	want := []DocumentHighlightKind{DocumentHighlightWrite, DocumentHighlightRead, DocumentHighlightWrite, DocumentHighlightWrite, DocumentHighlightRead}
	for i, h := range got {
		if h.Kind != want[i] {
			t.Errorf("range %d: kind %d, want %d", i, h.Kind, want[i])
		}
	}
}
