package server

import (
	"encoding/json"
	"os"
	"path/filepath"
	"reflect"
	"strings"
	"testing"
	"time"
)

// closedWorkspace writes a workspace whose files have problems of each
// kind that matters here, and starts a client on it.
func closedWorkspace(t *testing.T, settings map[string]any) (*testClient, map[string]string) {
	t.Helper()
	root := t.TempDir()
	uris := map[string]string{}
	for name, text := range map[string]string{
		"Wells/Level.ssl": ":PROCEDURE Depth;\n:PARAMETERS sWell;\n:RETURN sWell;\n:ENDPROC;\n",
		"Wells/Gauge.ssl": ":CLASS Gauge;\n:PROCEDURE Read;\n:RETURN Me:Missing();\n:ENDPROC;\n",
		// The findings that need the workspace, one behind a character of
		// two UTF-16 units.
		"Wells/Hints.ssl": "ExecFunction(\"Wells.Level.Gone\", {\"W-01\"});\n" +
			"ExecFunction(\"Wells.Level.Depth\", {\"W-01\"});\n" +
			"ExecFunction(\"Wells.Tide.High\", {\"W-01\"});\n" +
			":DECLARE oG; oG := CreateUdObject(\"Wells.Gauge\");\n" +
			"DoProc(\"Nowhere\", {\"\U0001F600\"}); oG:Missing();\n",
		"Wells/Quiet.ssl": "/* @ssl-disable unknown_procedure;\nExecFunction(\"Wells.Level.Gone\");\n/* @ssl-enable unknown_procedure;\n",
		"Wells/Many.ssl":  "\ufeffnA := (1;\r\nnB := (2;\r\nnC := (3;\r\n:IF nA;\r\n",
		"Lists/Wells.ds":  "SELECT 1 /* open\n",
		"Lists/Notes.txt": "nA := (1;\n",
	} {
		path := filepath.Join(root, filepath.FromSlash(name))
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		if err := os.WriteFile(path, []byte(text), 0o644); err != nil {
			t.Fatal(err)
		}
		uris[name] = pathToURI(path)
	}
	c := newTestClient(t)
	c.start(root, map[string]any{"ssl": settings})
	c.eventually("the index", func() bool {
		c.s.mu.Lock()
		defer c.s.mu.Unlock()
		return !c.s.workspaceIndex.IsIndexing() && c.s.workspaceIndex.FileCount() >= 6
	})
	return c, uris
}

func (c *testClient) closedFiles(cursor string) *WorkspaceDiagnosticsResult {
	c.t.Helper()
	r, err := c.send(MethodWorkspaceDiagnostics, map[string]any{"cursor": cursor})
	if err != nil {
		c.t.Fatal(err)
	}
	return r.(*WorkspaceDiagnosticsResult)
}

// anyBudget sets how long one answer checks files for.
func anyBudget(t *testing.T, budget time.Duration) {
	old := workspaceDiagnosticsBudget
	workspaceDiagnosticsBudget = budget
	t.Cleanup(func() { workspaceDiagnosticsBudget = old })
}

func codesOf(items []FileDiagnostics, uri string) string {
	for _, item := range items {
		if item.URI == uri {
			var codes []string
			for _, d := range item.Diagnostics {
				codes = append(codes, d.Code.Value.(string))
			}
			return strings.Join(codes, " ")
		}
	}
	return ""
}

func TestWorkspaceDiagnostics_AsWhenOpen(t *testing.T) {
	// [spec feature.workspace_diagnostics/A1] [spec feature.workspace_diagnostics/A2]
	// [spec feature.workspace_diagnostics/A3]
	anyBudget(t, time.Minute)
	for name, settings := range map[string]map[string]any{
		"defaults": {},
		"set": {"diagnostics": map[string]any{
			"unknownScripts": true, "rules": map[string]any{"unknown_procedure": "hint"},
		}},
	} {
		c, uris := closedWorkspace(t, settings)
		if name == "set" {
			c.s.settings.MaxNumberOfProblems = 2
		}
		got := c.closedFiles("")
		if got.Next != "" || got.Indexing || got.Checked != got.Total || got.Total != 6 {
			t.Errorf("%s: next %q, indexing %v, %d of %d", name, got.Next, got.Indexing, got.Checked, got.Total)
		}
		if name == "defaults" {
			codes := codesOf(got.Items, uris["Wells/Hints.ssl"])
			if strings.Count(codes, "unknown_procedure") != 3 {
				t.Errorf("Hints.ssl: %q", codes)
			}
			if codes := codesOf(got.Items, uris["Wells/Gauge.ssl"]); !strings.Contains(codes, "unknown_method") {
				t.Errorf("Gauge.ssl: %q", codes)
			}
			if codes := codesOf(got.Items, uris["Wells/Quiet.ssl"]); codes != "" {
				t.Errorf("suppressed: %q", codes)
			}
		} else if codes := codesOf(got.Items, uris["Wells/Many.ssl"]); len(strings.Fields(codes)) != 2 {
			t.Errorf("capped: %q", codes)
		}
		if len(c.s.documents.URIs()) != 0 || len(c.s.cachedDiags) != 0 || len(c.s.checkedInputs) != 0 {
			t.Errorf("%s: something of the closed files was kept", name)
		}

		for file, uri := range uris {
			if strings.HasSuffix(file, ".txt") {
				continue
			}
			text, err := readSource(uriToPath(uri))
			if err != nil {
				t.Fatal(err)
			}
			c.open(uri, text)
			c.s.mu.Lock()
			published := c.s.published[uri].diagnostics
			c.s.mu.Unlock()
			var closed any = []any{}
			for _, item := range got.Items {
				if item.URI == uri {
					closed = item.Diagnostics
					if len(item.Diagnostics) == 0 {
						t.Errorf("%s: an item with no problems", file)
					}
				}
			}
			a, _ := json.Marshal(closed)
			b, _ := json.Marshal(published)
			if string(a) != string(b) {
				t.Errorf("%s, %s: closed %s, open %s", name, file, a, b)
			}
		}
	}
}

func TestWorkspaceDiagnostics_InParts(t *testing.T) {
	// [spec feature.workspace_diagnostics/A4] [spec feature.workspace_diagnostics/A5]
	anyBudget(t, time.Minute)
	c, uris := closedWorkspace(t, nil)
	whole := c.closedFiles("").Items

	workspaceDiagnosticsBudget = 0
	var parts []FileDiagnostics
	cursor, asked := "", 0
	for {
		got := c.closedFiles(cursor)
		asked++
		if got.Checked != asked || got.Total != 6 || len(got.Items) > 1 {
			t.Fatalf("part %d: %d of %d, %d items", asked, got.Checked, got.Total, len(got.Items))
		}
		parts = append(parts, got.Items...)
		if cursor = got.Next; cursor == "" {
			break
		}
	}
	if asked != 6 || !reflect.DeepEqual(parts, whole) {
		t.Errorf("%d parts give %d items, want 6 and the %d of one answer", asked, len(parts), len(whole))
	}

	// The cursor's own file goes: the next part starts after where it was.
	first := c.closedFiles("").Next
	second := c.closedFiles(first).Next
	if err := os.Remove(uriToPath(second)); err != nil {
		t.Fatal(err)
	}
	c.fileEvent(second, 3)
	if got := c.closedFiles(second); got.Next <= second || got.Checked != 2 || got.Total != 5 {
		t.Errorf("after the cursor's file is gone: next %q, %d of %d", got.Next, got.Checked, got.Total)
	}

	// An open document has its problems published, and is not in an answer.
	workspaceDiagnosticsBudget = time.Minute
	c.open(uris["Wells/Hints.ssl"], "nA := 1;\n")
	if got := c.closedFiles(""); codesOf(got.Items, uris["Wells/Hints.ssl"]) != "" || got.Total != 4 {
		t.Errorf("open: %q, %d files", codesOf(got.Items, uris["Wells/Hints.ssl"]), got.Total)
	}
}

func TestWorkspaceDiagnostics_NotReady(t *testing.T) {
	// [spec feature.workspace_diagnostics/A6] [spec feature.workspace_diagnostics/A7]
	c, _ := closedWorkspace(t, nil)
	c.s.workspaceIndex.indexing.Store(true)
	if got := c.closedFiles("file:///at"); !got.Indexing || got.Next != "file:///at" || len(got.Items) != 0 || got.Items == nil {
		t.Errorf("while indexing: %+v", got)
	}
	c.s.workspaceIndex.indexing.Store(false)
	for _, bad := range []any{nil, []string{"a"}, map[string]any{"cursor": 1}} {
		if _, err := c.send(MethodWorkspaceDiagnostics, bad); err == nil {
			t.Errorf("%v was answered", bad)
		}
	}

	none := newTestClient(t)
	none.start("", nil)
	if got := none.closedFiles(""); got.Total != 0 || got.Next != "" || got.Items == nil {
		t.Errorf("no folder: %+v", got)
	}
}
