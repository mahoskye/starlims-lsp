package server

import (
	"slices"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// TestCallGraph_WrittenTargetsOnly: an edge is resolved only to the file
// its target names as written (issue #418), in the canonical layout and in
// plain folders alike.
func TestCallGraph_WrittenTargetsOnly(t *testing.T) {
	// [spec feature.call_graph/A27]
	for _, layout := range []struct{ name, scripts, sources string }{
		{"canonical", "Server Scripts/", "Data Sources/"},
		{"plain folders", "src/", "data/"},
	} {
		t.Run(layout.name, func(t *testing.T) {
			wi, dir := newResolverIndex(t)
			script := func(name, text string) string {
				return writeAndIndex(t, wi, dir, layout.scripts+name+".ssl", text)
			}
			gauge := ":CLASS Gauge;\n:PROCEDURE Read;\n:RETURN 1;\n:ENDPROC;\n"
			rain := script("Rain/Gauge", gauge)
			snow := script("Snow/Gauge", gauge)
			season := script("Wells/Season", ":PROCEDURE DryDays;\n:RETURN 1;\n:ENDPROC;\n")
			level := writeAndIndex(t, wi, dir, layout.sources+"Wells/Level.ds", "SELECT 1\n")
			child := script("Snow/Child", ":CLASS Child;\n:INHERIT Ice.Gauge;\n:PROCEDURE Up;\n:RETURN Base:Read();\n:ENDPROC;\n")
			hail := script("Snow/Hail", ":CLASS Hail;\n:INHERIT Snow.Gauge;\n:PROCEDURE Up;\n:RETURN Base:Read();\n:ENDPROC;\n")
			lost := script("Wells/Lost", ":INCLUDE Ice.Season;\nDoProc(\"DryDays\");\n")
			found := script("Wells/Found", ":INCLUDE Wells.Season;\nDoProc(\"DryDays\");\n")
			source := `ExecFunction("Wells.Season.DryDays");
ExecFunction("Season.DryDays");
ExecFunction("Wells.Season");
ExecFunction("Wells.DayCount.DryDays");
ExecFunction("Ice.Season.DryDays");
ExecFunction("DayCount.DryDays");
ExecFunction("Wells.Found.DryDays");
ExecFunction("Wells.Lost.DryDays");
RunDS("Wells.Level");
RunDS("Level");
RunDS("Ice.Level");
CreateUdObject("Gauge");
:PROCEDURE Good;
:DECLARE oGauge;
oGauge := CreateUdObject("Snow.Gauge");
oGauge:Read();
:ENDPROC;
:PROCEDURE Bad;
:DECLARE oGauge;
oGauge := CreateUdObject("Ice.Gauge");
oGauge:Read();
:ENDPROC;
`
			use := script("Wells/Use", source)
			s := NewSSLServer()
			s.workspaceIndex = wi

			var g CallGraphResult
			callCustom(t, s, MethodCallGraph, CallGraphParams{}, &g)
			kinds := map[string]string{}
			for _, n := range g.Nodes {
				kinds[n.ID] = n.Kind
			}
			got := map[string][]string{}
			for _, e := range g.Edges {
				key := e.From + " " + e.Kind + " " + e.Target
				to := e.To
				if !e.Resolved {
					if kinds[e.To] != GraphUnresolved {
						t.Errorf("%s: unresolved edge points at a %q node", key, kinds[e.To])
					}
					to = "unresolved"
				}
				if e.Ambiguous != (e.Target == "Gauge") {
					t.Errorf("%s: ambiguous = %v", key, e.Ambiguous)
				}
				got[key] = append(got[key], to)
			}
			dryDays := procedureID(season, "DryDays")
			good, bad := procedureID(use, "Good"), procedureID(use, "Bad")
			want := map[string][]string{
				use + " ExecFunction Wells.Season.DryDays":    {dryDays},
				use + " ExecFunction Season.DryDays":          {dryDays},
				use + " ExecFunction Wells.Season":            {season},
				use + " ExecFunction Wells.DayCount.DryDays":  {"unresolved"},
				use + " ExecFunction Ice.Season.DryDays":      {"unresolved"},
				use + " ExecFunction DayCount.DryDays":        {"unresolved"},
				use + " ExecFunction Wells.Found.DryDays":     {dryDays},
				use + " ExecFunction Wells.Lost.DryDays":      {"unresolved"},
				use + " RunDS Wells.Level":                    {level},
				use + " RunDS Level":                          {level},
				use + " RunDS Ice.Level":                      {"unresolved"},
				use + " CreateUdObject Gauge":                 {rain, snow},
				good + " CreateUdObject Snow.Gauge":           {snow},
				good + " Method oGauge:Read":                  {procedureID(snow, "Read")},
				bad + " CreateUdObject Ice.Gauge":             {"unresolved"},
				child + " Inherit Ice.Gauge":                  {"unresolved"},
				hail + " Inherit Snow.Gauge":                  {snow},
				procedureID(hail, "Up") + " Method Base:Read": {procedureID(snow, "Read")},
				lost + " Include Ice.Season":                  {"unresolved"},
				lost + " DoProc DryDays":                      {"unresolved"},
				found + " Include Wells.Season":               {season},
				found + " DoProc DryDays":                     {dryDays},
			}
			for key, to := range want {
				slices.Sort(got[key])
				if !slices.Equal(got[key], to) {
					t.Errorf("%s -> %v, want %v", key, got[key], to)
				}
			}
			for key, to := range got {
				if _, ok := want[key]; !ok {
					t.Errorf("unexpected edge %s -> %v", key, to)
				}
			}

			// Navigation keeps the guess.
			s.documents.SetDocument(use, source, 1)
			s.documentVersion[use] = 1
			result, err := s.handleDefinition(nil, &protocol.DefinitionParams{
				TextDocumentPositionParams: protocol.TextDocumentPositionParams{
					TextDocument: protocol.TextDocumentIdentifier{URI: use},
					Position:     protocol.Position{Line: 3, Character: 30},
				},
			})
			if loc, ok := result.(protocol.Location); err != nil || !ok || string(loc.URI) != season {
				t.Errorf("definition of Wells.DayCount.DryDays = %+v, %v; want %s", result, err, season)
			}
		})
	}
}
