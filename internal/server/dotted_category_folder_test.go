package server

import (
	"fmt"
	"slices"
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// A category may have a dot in its name. Outside the canonical layout a
// folder of the whole name is that category (issue #437), and one of the
// last part's name only where no such folder has the file.

// TestCallGraph_DottedCategory: every kind of target is resolved in a
// folder of the category's whole name, as in the canonical layout.
func TestCallGraph_DottedCategory(t *testing.T) {
	// [spec feature.call_graph/A28]
	const gauge = ":CLASS Gauge;\n:PROCEDURE Read;\n:RETURN 1;\n:ENDPROC;\n"
	const of = ":PROCEDURE Of;\n:RETURN 1;\n:ENDPROC;\n"
	source := strings.Join([]string{
		`:INCLUDE Rain.Days.Lib;`,
		`:PROCEDURE Use;`,
		`:DECLARE oGauge;`,
		`oGauge := CreateUdObject("Rain.Days.Gauge");`,
		`oGauge:Read();`,
		`ExecFunction("Rain.Days.DaySum.Of");`,
		`RunDS("Rain.Days.DayList");`,
		`ExecFunction("Snow.Days.DaySum.Of");`,
		`:ENDPROC;`, ``}, "\n")
	for _, layout := range []struct {
		name, scripts, sources string
		both                   bool // a folder Days has files of the same names
	}{
		{"canonical", "Server Scripts/Rain.Days/", "Data Sources/Rain.Days/", false},
		{"whole name", "src/Rain.Days/", "src/Rain.Days/", false},
		{"other case", "src/rain.days/", "src/rain.days/", false},
		{"last part", "src/Days/", "src/Days/", false},
		{"both", "src/Rain.Days/", "src/Rain.Days/", true},
	} {
		t.Run(layout.name, func(t *testing.T) {
			wi, dir := newResolverIndex(t)
			write := func(scripts, sources string) (uris [4]string) {
				return [4]string{
					writeAndIndex(t, wi, dir, scripts+"Gauge.ssl", gauge),
					writeAndIndex(t, wi, dir, scripts+"DaySum.ssl", of),
					writeAndIndex(t, wi, dir, sources+"DayList.ds", "SELECT 1\n"),
					writeAndIndex(t, wi, dir, scripts+"Lib.ssl", ":DECLARE sLib;\n"),
				}
			}
			if layout.both {
				write("src/Days/", "src/Days/")
			}
			files := write(layout.scripts, layout.sources)
			use := writeAndIndex(t, wi, dir, "other/Use.ssl", source)
			s := NewSSLServer()
			s.workspaceIndex = wi

			var g CallGraphResult
			callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
			got := map[string][]string{}
			for _, e := range g.Edges {
				if !strings.HasPrefix(e.From, use) {
					continue
				}
				to := e.To
				if !e.Resolved {
					to = "unresolved"
				}
				got[e.Kind+" "+e.Target] = append(got[e.Kind+" "+e.Target], to)
			}
			snow := "unresolved" // no category Snow.Days
			if layout.name == "last part" || layout.both {
				snow = "a folder Days"
			}
			want := map[string]string{
				"CreateUdObject Rain.Days.Gauge":   files[0],
				"Method oGauge:Read":               procedureID(files[0], "Read"),
				"ExecFunction Rain.Days.DaySum.Of": procedureID(files[1], "Of"),
				"RunDS Rain.Days.DayList":          files[2],
				"Include Rain.Days.Lib":            files[3],
			}
			for key, to := range want {
				if !slices.Equal(got[key], []string{to}) {
					t.Errorf("%s -> %v, want %s alone", key, got[key], to)
				}
			}
			if s := got["ExecFunction Snow.Days.DaySum.Of"]; len(s) != 1 || (s[0] == "unresolved") != (snow == "unresolved") {
				t.Errorf("Snow.Days.DaySum.Of -> %v, want %s", s, snow)
			}
		})
	}
}

// TestDottedCategory_NavigationAndCompletion: with a like-named script in
// another folder, definition and completion take the one in the folder of
// the category's whole name.
func TestDottedCategory_NavigationAndCompletion(t *testing.T) {
	// [spec feature.cross_file_resolution/A35] [spec feature.completion/A9]
	wi, dir := newResolverIndex(t)
	proc := func(name string) string { return ":PROCEDURE Of;\n:ENDPROC;\n:PROCEDURE " + name + ";\n:ENDPROC;\n" }
	rain := writeAndIndex(t, wi, dir, "Rain.Days/DaySum.ssl", proc("InRain"))
	writeAndIndex(t, wi, dir, "Days/DaySum.ssl", proc("InDays"))
	writeAndIndex(t, wi, dir, "Lab/DaySum.ssl", proc("InLab"))
	if got := wi.ResolveDispatchTarget("Rain.Days.DaySum.Of"); len(got) != 1 || got[0].URI != rain {
		t.Errorf("Rain.Days.DaySum.Of = %+v, want %s alone", got, rain)
	}

	s := NewSSLServer()
	s.workspaceIndex = wi
	const line = `ExecFunction("Rain.Days.DaySum.");`
	caller := pathToURI(dir + "/Caller.ssl")
	openDocument(s, caller, line+"\n")
	res, err := s.handleCompletion(nil, &protocol.CompletionParams{TextDocumentPositionParams: protocol.TextDocumentPositionParams{
		TextDocument: protocol.TextDocumentIdentifier{URI: caller},
		Position:     protocol.Position{Character: uint32(strings.Index(line, `");`))},
	}})
	if err != nil {
		t.Fatal(err)
	}
	var labels []string
	items, _ := res.([]protocol.CompletionItem)
	for _, it := range items {
		labels = append(labels, it.Label)
	}
	if !slices.Contains(labels, "InRain") || slices.Contains(labels, "InDays") || slices.Contains(labels, "InLab") {
		t.Errorf("completion = %v, want the procedures of Rain.Days/DaySum.ssl", labels)
	}
}

// TestDottedCategory_Diagnostics: a call into the folder is no
// unknown_script, and unknown_procedure judges it as it judges one into a
// category of one part.
func TestDottedCategory_Diagnostics(t *testing.T) {
	// [spec diag.unknown_script] [spec diag.unknown_procedure]
	for _, folder := range []string{"Server Scripts/Rain.Days", "Rain.Days"} {
		t.Run(folder, func(t *testing.T) {
			wi, dir := newResolverIndex(t)
			writeAndIndex(t, wi, dir, folder+"/DaySum.ssl", ":PROCEDURE Of;\n:ENDPROC;\n")
			writeAndIndex(t, wi, dir, folder+"/Gauge.ssl", ":CLASS Gauge;\n:PROCEDURE Read;\n:ENDPROC;\n")

			s := NewSSLServer()
			s.workspaceIndex = wi
			for target, want := range map[string]string{
				"Rain.Days.DaySum.Of":   "script false, procedure false",
				"Rain.Days.DaySum.Gone": "script false, procedure true",
				"Rain.Days.Gone.Of":     "script true, procedure false",
				"Snow.Days.DaySum.Of":   "script true, procedure false",
			} {
				_, script := s.missingScript(target)
				if got := fmt.Sprintf("script %v, procedure %v", script, s.scriptLacksProcedure(target)); got != want {
					t.Errorf("%s: missing %s; want %s", target, got, want)
				}
			}
			if got := s.inNamedCategory("Rain.Days.Gauge", wi.ResolveClassTarget("Rain.Days.Gauge")); len(got) != 1 {
				t.Errorf("the class of Rain.Days.Gauge is not judged: %v", got)
			}
		})
	}
}
