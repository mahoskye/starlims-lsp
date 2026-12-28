package main

import (
	"os"
	"path/filepath"
	"testing"
	"time"
)

func fill(t *testing.T, w *workspace, bytes int) string {
	t.Helper()
	file := filepath.Join(w.cacheDir(), "00", "entry")
	if err := os.MkdirAll(filepath.Dir(file), 0o755); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(file, make([]byte, bytes), 0o644); err != nil {
		t.Fatal(err)
	}
	return file
}

func exists(path string) bool {
	_, err := os.Stat(path)
	return err == nil
}

func TestWorkspaceEmptiesTheCacheOverTheLimit(t *testing.T) {
	w, err := newWorkspace(t.TempDir(), 100)
	if err != nil {
		t.Fatal(err)
	}
	file := fill(t, w, 100)
	if w.trim(); !exists(file) {
		t.Error("a cache at the limit was emptied")
	}
	fill(t, w, 101)
	if w.trim(); exists(file) {
		t.Error("a cache over the limit was kept")
	}
	fill(t, w, 1)
	if w.close(); exists(w.dir) {
		t.Error("the workspace is still there after close")
	}
}

func TestWorkspaceIsNotEmptiedWhileInUse(t *testing.T) {
	w, err := newWorkspace(t.TempDir(), 0)
	if err != nil {
		t.Fatal(err)
	}
	file := fill(t, w, 1)
	w.inUse.RLock()
	done := make(chan struct{})
	go func() { w.trim(); close(done) }()
	select {
	case <-done:
		t.Error("trim did not wait for the running command")
	case <-time.After(50 * time.Millisecond):
	}
	if !exists(file) {
		t.Error("the cache was emptied under a running command")
	}
	w.inUse.RUnlock()
	<-done
	if exists(file) {
		t.Error("the cache was kept once it was free")
	}
}

func TestNewWorkspaceRemovesOnlyStaleOnes(t *testing.T) {
	parent := t.TempDir()
	stale, live := filepath.Join(parent, "run-1"), filepath.Join(parent, "run-2")
	for _, dir := range []string{stale, live} {
		if err := os.Mkdir(dir, 0o755); err != nil {
			t.Fatal(err)
		}
	}
	old := time.Now().Add(-staleAfter - time.Minute)
	if err := os.Chtimes(stale, old, old); err != nil {
		t.Fatal(err)
	}
	if _, err := newWorkspace(parent, 0); err != nil {
		t.Fatal(err)
	}
	if exists(stale) {
		t.Error("a stale workspace was kept")
	}
	if !exists(live) {
		t.Error("the workspace of another run was removed")
	}
}

func TestWorkspaceStartsFromTheSavedBase(t *testing.T) {
	parent := t.TempDir()
	first, err := newWorkspace(parent, 10)
	if err != nil {
		t.Fatal(err)
	}
	first.start()
	file := fill(t, first, 100)
	first.saveBase()
	broken := filepath.Join(first.cacheDir(), "00", "broken")
	if err := os.WriteFile(broken, make([]byte, 10), 0o644); err != nil {
		t.Fatal(err)
	}
	if first.trim(); !exists(broken) {
		t.Error("the base counted towards the limit")
	}
	if err := os.WriteFile(broken, make([]byte, 11), 0o644); err != nil {
		t.Fatal(err)
	}
	if first.trim(); exists(broken) || !exists(file) {
		t.Error("the cache was not taken back to the base")
	}
	first.close()

	second, err := newWorkspace(parent, 10)
	if err != nil {
		t.Fatal(err)
	}
	defer second.close()
	second.start()
	if !exists(filepath.Join(second.cacheDir(), "00", "entry")) {
		t.Error("the next run did not start from the base")
	}
	if exists(filepath.Join(second.cacheDir(), "00", "broken")) {
		t.Error("the base holds a break")
	}
}

func TestWorkspaceBuildsAnOversizedBaseAnew(t *testing.T) {
	w, err := newWorkspace(t.TempDir(), 10)
	if err != nil {
		t.Fatal(err)
	}
	defer w.close()
	if err := os.MkdirAll(w.base, 0o755); err != nil {
		t.Fatal(err)
	}
	big, err := os.Create(filepath.Join(w.base, "big"))
	if err != nil {
		t.Fatal(err)
	}
	if err := big.Truncate(maxBase + 1); err != nil { // sparse: takes no space
		t.Fatal(err)
	}
	if err := big.Close(); err != nil {
		t.Fatal(err)
	}
	if w.start(); exists(w.cacheDir()) {
		t.Error("the run started from an oversized base")
	}
	fill(t, w, 5)
	if w.saveBase(); dirSize(w.base) != 5 {
		t.Error("the oversized base was not replaced")
	}
}
