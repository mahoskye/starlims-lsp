package server

import (
	"slices"
	"strings"
	"testing"
	"time"
)

// hintLabels returns the labels of the hints on each line of the document.
func hintLabels(t *testing.T, s *SSLServer, uri string) []string {
	t.Helper()
	hints, err := s.handleInlayHint(nil, &InlayHintParams{
		TextDocument: TextDocumentIdentifier{URI: uri},
		Range:        InlayHintRange{End: InlayHintPosition{Line: 1000}},
	})
	if err != nil {
		t.Fatal(err)
	}
	content, _ := s.documents.GetDocument(uri)
	lines := make([]string, strings.Count(content, "\n")+1)
	for _, h := range hints {
		lines[h.Position.Line] = strings.TrimSpace(lines[h.Position.Line] + " " + h.Label)
	}
	return lines
}

const levelScript = ":PROCEDURE Depth;\n:PARAMETERS sWell, dDay;\n:ENDPROC;\n:PROCEDURE One;\n:PARAMETERS sOnly;\n:ENDPROC;\n"

func TestInlayHints_TargetInAnotherScript(t *testing.T) {
	// [spec feature.inlay_hints/A17]
	wi, dir := newResolverIndex(t)
	script := func(path, text string) string {
		return writeAndIndex(t, wi, dir, "Server Scripts/"+path+".ssl", text)
	}
	level := script("Wells/Level", levelScript)
	script("Wells/Season", ":PARAMETERS sYear, nDays;\n:RETURN nDays;\n")
	script("Wells/Gauge", ":CLASS Gauge;\n:PROCEDURE Read;\n:PARAMETERS sA, sB;\n:ENDPROC;\n")
	for _, site := range []string{"one", "two"} {
		writeAndIndex(t, wi, dir, site+"/Server Scripts/Twice/Dup.ssl", levelScript)
	}
	const outer = "sName: aParameters:"
	calls := []struct{ code, want string }{
		{`ExecFunction("Wells.Level.Depth", {"W-01", Today()});`, outer + " sWell: dDay:"},
		{`ExecFunction([wells.level.DEPTH], {"W-01", Today()});`, outer + " sWell: dDay:"},
		{`DoProc("Wells.Level.Depth", {"W-01",, 3});`, "sProcedureName: aArguments: sWell:"},
		{`ExecFunction("Wells.Season", {"2027", 3});`, outer + " sYear: nDays:"},
		{`ExecFunction("Ice.Level.Depth", {1, 2});`, outer},
		{`ExecFunction("Wells.Lost.Depth", {1, 2});`, outer},
		{`ExecFunction("Wells.Level.Gone", {1, 2});`, outer},
		{`ExecFunction("Twice.Dup.Depth", {1, 2});`, outer},
		{`ExecFunction("Wells.Gauge.Read", {1, 2});`, outer},
		{`ExecFunction("Wells.Level." + sName, {1, 2});`, outer},
		{`ExecFunction("Wells.Level.Depth", aValues);`, outer},
		{`ExecFunction("Wells.Level.One", {1});`, outer},
	}
	var source strings.Builder
	var want []string
	for _, c := range calls {
		source.WriteString(c.code + "\n")
		want = append(want, c.want)
	}
	want = append(want, "")
	use := script("Wells/Use", source.String())
	s := NewSSLServer()
	s.workspaceIndex = wi
	s.documents.SetDocument(use, source.String(), 1)

	check := func(when string) {
		t.Helper()
		got := hintLabels(t, s, use)
		for i := range want {
			if got[i] != want[i] {
				t.Errorf("%s: %q is hinted %q, want %q", when, strings.Split(source.String(), "\n")[i], got[i], want[i])
			}
		}
	}
	check("closed")

	s.documents.SetDocument(level, strings.Replace(levelScript, "sWell, dDay", "sHole, dWhen", 1), 1)
	for i := range want {
		want[i] = strings.NewReplacer("sWell:", "sHole:", "dDay:", "dWhen:").Replace(want[i])
	}
	check("renamed and not saved")
}

func TestInlayHints_DispatcherParametersOff(t *testing.T) {
	// [spec feature.inlay_hints/A18]
	wi, dir := newResolverIndex(t)
	writeAndIndex(t, wi, dir, "Server Scripts/Wells/Level.ssl", levelScript)
	source := `ExecFunction("Wells.Level.Depth", {"W-01", Today()});
DoProc("Local", {1, 2});
ExecFunction("Wells.Gone.Depth", {1, 2});
sOut := Left(sIn, 2);
:PROCEDURE Local;
:PARAMETERS nA, nB;
:ENDPROC;
`
	use := writeAndIndex(t, wi, dir, "Server Scripts/Wells/Use.ssl", source)
	s := NewSSLServer()
	s.workspaceIndex = wi
	s.documents.SetDocument(use, source, 1)
	on := hintLabels(t, s, use)
	s.applySettings(map[string]any{"ssl": map[string]any{"inlayHints": map[string]any{"dispatcherParameters": false}}})
	off := hintLabels(t, s, use)

	if want := []string{"sName: aParameters: sWell: dDay:", "sProcedureName: aArguments: nA: nB:", "sName: aParameters:"}; !slices.Equal(on[:3], want) {
		t.Errorf("by default: %q, want %q", on[:3], want)
	}
	if want := []string{"sWell: dDay:", "nA: nB:", ""}; !slices.Equal(off[:3], want) {
		t.Errorf("turned off: %q, want %q", off[:3], want)
	}
	if on[3] == "" || on[3] != off[3] {
		t.Errorf("a built-in's hints went from %q to %q", on[3], off[3])
	}
}

func TestInlayHints_DispatcherParametersChangeAsksTheEditorToFetchAgain(t *testing.T) {
	// [spec feature.inlay_hints/A18]
	configure, arrived := refreshCalls(t, true)
	configure(map[string]any{"inlayHints": map[string]any{"dispatcherParameters": false}})
	arrived(1)
	configure(map[string]any{"inlayHints": map[string]any{"dispatcherParameters": false}})
	arrived(0)
}

func TestInlayHints_TargetChangeAsksTheEditorToFetchAgain(t *testing.T) {
	// [spec feature.inlay_hints/A19]
	for _, supported := range []bool{true, false} {
		wi, dir := newResolverIndex(t)
		const source = "ExecFunction(\"Wells.Level.Depth\", {1, 2});\n"
		use := writeAndIndex(t, wi, dir, "Server Scripts/Wells/Use.ssl", source)
		s := NewSSLServer()
		s.workspaceIndex, s.inlayHintRefresh = wi, supported
		asked := 0
		s.call = func(method string, _, _ any) {
			if method != MethodWorkspaceInlayHintRefresh {
				t.Errorf("the server sent %s", method)
			}
			// The client may ask for the hints before it answers.
			done := make(chan struct{})
			go func() {
				s.mu.Lock()
				defer s.mu.Unlock()
				hintLabels(t, s, use)
				close(done)
			}()
			select {
			case <-done:
			case <-time.After(5 * time.Second):
				t.Error("the request holds the server")
			}
			asked++
		}
		s.documents.SetDocument(use, source, 1)
		hintLabels(t, s, use)

		for _, step := range []struct {
			what, text string
			want       int
		}{
			{"the script comes into the workspace", levelScript, 1},
			{"another procedure of it changes", strings.Replace(levelScript, "sOnly", "sSole", 1), 0},
			{"a parameter is renamed", strings.Replace(levelScript, "dDay", "dWhen", 1), 1},
			{"nothing changes", strings.Replace(levelScript, "dDay", "dWhen", 1), 0},
		} {
			writeAndIndex(t, wi, dir, "Server Scripts/Wells/Level.ssl", step.text)
			asked = 0
			s.refreshOpenDocuments()
			want := step.want
			if !supported {
				want = 0
			}
			if asked != want {
				t.Errorf("supported %v: when %s the editor is asked %d times, want %d", supported, step.what, asked, want)
			}
		}
	}
}
