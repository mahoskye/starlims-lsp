package server

import (
	"os"
	"path/filepath"
	"slices"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// A client may report a folder as one event where another reports each of
// its files: a folder moved outside the editor arrives as the old folder
// deleted and the new one created.

const folderHelpers = ":PROCEDURE Total;\n:PARAMETERS nA, nB;\n:RETURN nA + nB;\n:ENDPROC;\n"

// folderWorkspace writes scripts below "Old Orders" (one in a subfolder,
// one in a dot-folder that is never indexed) and starts a server on root.
func folderWorkspace(t *testing.T) (c *testClient, root string) {
	t.Helper()
	root = t.TempDir()
	for _, rel := range []string{"Old Orders/Helpers.ssl", "Old Orders/Sub Folder/Deep.ssl", "Old Orders/.history/Helpers.ssl"} {
		path := filepath.Join(root, filepath.FromSlash(rel))
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		writeTestFile(t, filepath.Dir(path), filepath.Base(path), folderHelpers)
	}
	writeTestFile(t, root, "Caller.ssl", ":DECLARE nR;\nnR := ExecFunction(\"Helpers.Total\", {1, 2});\n:RETURN nR;\n")
	c = newTestClient(t)
	c.start(root, nil)
	return c, root
}

// indexedBelow lists the indexed files, as paths relative to root.
func indexedBelow(t *testing.T, c *testClient, root string) []string {
	t.Helper()
	c.s.workspaceIndex.pending.Wait()
	var out []string
	for _, fs := range c.s.workspaceIndex.Files() {
		rel, err := filepath.Rel(root, uriToPath(fs.URI))
		if err != nil {
			t.Fatal(err)
		}
		out = append(out, filepath.ToSlash(rel))
	}
	slices.Sort(out)
	return out
}

func TestWatchedFiles_AFolderMovedIsFollowed(t *testing.T) {
	// [spec feature.cross_file_resolution/A32]
	c, root := folderWorkspace(t)
	before := []string{"Caller.ssl", "Old Orders/Helpers.ssl", "Old Orders/Sub Folder/Deep.ssl"}
	if got := indexedBelow(t, c, root); !slices.Equal(got, before) {
		t.Fatalf("indexed at the start = %v, want %v", got, before)
	}

	if err := os.Rename(filepath.Join(root, "Old Orders"), filepath.Join(root, "New Orders")); err != nil {
		t.Fatal(err)
	}
	// As the client spells them: escaped, and the new one with the slash a
	// folder's address may end in.
	c.send("workspace/didChangeWatchedFiles", map[string]any{"changes": []any{
		map[string]any{"uri": pathToURI(filepath.Join(root, "Old Orders")), "type": protocol.FileChangeTypeDeleted},
		map[string]any{"uri": pathToURI(filepath.Join(root, "New Orders")) + "/", "type": protocol.FileChangeTypeCreated},
	}})

	after := []string{"Caller.ssl", "New Orders/Helpers.ssl", "New Orders/Sub Folder/Deep.ssl"}
	if got := indexedBelow(t, c, root); !slices.Equal(got, after) {
		t.Errorf("indexed after the move = %v, want %v", got, after)
	}
	// The call that reached the script in the old folder reaches it in the new.
	res := c.s.workspaceIndex.ResolveDispatchTarget("Helpers.Total")
	if want := pathToURI(filepath.Join(root, "New Orders", "Helpers.ssl")); len(res) != 1 || res[0].URI != want {
		t.Errorf("Helpers.Total resolves to %+v, want %s alone", res, want)
	}
}

func TestWatchedFiles_ACreatedFolderIsReadAsItsFiles(t *testing.T) {
	// [spec feature.cross_file_resolution/A32]
	c, root := folderWorkspace(t)
	created := func(rel string) {
		t.Helper()
		c.fileEvent(pathToURI(filepath.Join(root, filepath.FromSlash(rel))), int(protocol.FileChangeTypeCreated))
	}
	write := func(rel string) {
		t.Helper()
		path := filepath.Join(root, filepath.FromSlash(rel))
		if err := os.MkdirAll(filepath.Dir(path), 0o755); err != nil {
			t.Fatal(err)
		}
		writeTestFile(t, filepath.Dir(path), filepath.Base(path), folderHelpers)
	}
	start := indexedBelow(t, c, root)

	// A dot-folder, a folder below one, and a folder outside the workspace
	// hold copies: created, they add nothing.
	write(".git/Copy.ssl")
	write("Old Orders/.history/Older/Copy.ssl")
	outside := t.TempDir()
	writeTestFile(t, outside, "Copy.ssl", folderHelpers)
	created(".git")
	created("Old Orders/.history")
	created("Old Orders/.history/Older")
	c.fileEvent(pathToURI(outside), int(protocol.FileChangeTypeCreated))
	// A folder that is not there, and a file that is no script.
	created("Never There")
	writeTestFile(t, root, "notes.txt", "DoProc")
	created("notes.txt")
	if got := indexedBelow(t, c, root); !slices.Equal(got, start) {
		t.Errorf("indexed = %v, want no more than %v", got, start)
	}

	// A folder with scripts at two depths and a dot-folder inside it.
	write("Added/One.ssl")
	write("Added/Deeper/Two.srvscr")
	write("Added/.history/One.ssl")
	writeTestFile(t, filepath.Join(root, "Added"), "readme.md", "DoProc")
	// One of its files is open: the editor's text is the newer one, and
	// the index keeps what it has for it until the document is saved.
	open := pathToURI(filepath.Join(root, "Added", "One.ssl"))
	c.open(open, folderHelpers)
	created("Added")
	want := append(slices.Clone(start), "Added/Deeper/Two.srvscr")
	slices.Sort(want)
	if got := indexedBelow(t, c, root); !slices.Equal(got, want) {
		t.Errorf("indexed = %v, want %v", got, want)
	}
}
