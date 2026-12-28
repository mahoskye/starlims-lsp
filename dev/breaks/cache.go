package main

import (
	"context"
	"io/fs"
	"os"
	"os/exec"
	"os/signal"
	"path/filepath"
	"sync"
	"syscall"
	"time"
)

// Every break compiles its package again, and Go keeps what it compiled for
// about five days, whatever it adds up to: tens of gigabytes for one run of
// every break. So a run has a build cache of its own, emptied when the breaks
// have added more than a limit and removed at the end.
//
// Only the base outlives a run: a copy of the cache as it is before the first
// break, with the standard library and the packages as they are. A run starts
// from it, or the shortest one would compile all of that again.

// staleAfter is how long a workspace goes unused before a later run takes it
// for one left by a run that was killed. A `go test` gives up after ten
// minutes, so a run at work is never silent for this long.
const staleAfter = 2 * time.Hour

// maxBase is the size at which the base is built anew: every change to the
// sources adds to it, and nothing else takes away.
const maxBase = 1 << 30

type workspace struct {
	dir    string // holds the build cache and the overlays
	base   string // the build cache that runs start from, shared by them
	limit  int64  // bytes the breaks may add to the build cache
	seeded int64  // bytes the build cache started with; guarded by inUse

	ctx    context.Context
	cancel context.CancelFunc
	inUse  sync.RWMutex // read: a go command runs; write: the cache is removed
}

// newWorkspace makes a workspace under parent and removes the stale ones.
func newWorkspace(parent string, limit int64) (*workspace, error) {
	if err := os.MkdirAll(parent, 0o755); err != nil {
		return nil, err
	}
	old, _ := filepath.Glob(filepath.Join(parent, "run-*"))
	for _, dir := range old {
		if info, err := os.Stat(dir); err == nil && time.Since(info.ModTime()) > staleAfter {
			_ = os.RemoveAll(dir)
		}
	}
	dir, err := os.MkdirTemp(parent, "run-")
	if err != nil {
		return nil, err
	}
	ctx, cancel := context.WithCancel(context.Background())
	return &workspace{dir: dir, base: filepath.Join(parent, "base"), limit: limit, ctx: ctx, cancel: cancel}, nil
}

func (w *workspace) cacheDir() string { return filepath.Join(w.dir, "go-build") }

// goTest runs `go test` with the workspace's build cache, and returns its
// standard output, with standard error when both is set.
func (w *workspace) goTest(both bool, args ...string) ([]byte, error) {
	w.trim()
	w.inUse.RLock()
	now := time.Now()
	_ = os.Chtimes(w.dir, now, now) // still at work: see staleAfter
	cmd := exec.CommandContext(w.ctx, "go", append([]string{"test"}, args...)...)
	cmd.Env = append(os.Environ(), "GOCACHE="+w.cacheDir())
	// An interrupted go command removes its own temporary files.
	cmd.Cancel = func() error { return cmd.Process.Signal(os.Interrupt) }
	cmd.WaitDelay = 5 * time.Second
	var out []byte
	var err error
	if both {
		out, err = cmd.CombinedOutput()
	} else {
		out, err = cmd.Output()
	}
	w.inUse.RUnlock()
	if w.ctx.Err() != nil {
		select {} // cut short: what it says is no result, and the program is ending
	}
	return out, err
}

// trim takes the build cache back to the base when the breaks have added
// more than the limit, once no command is using it.
func (w *workspace) trim() {
	w.inUse.RLock()
	over := w.overLimit()
	w.inUse.RUnlock()
	if !over {
		return
	}
	w.inUse.Lock()
	defer w.inUse.Unlock()
	// Another break may have emptied it while this one waited.
	if w.overLimit() {
		w.reset()
	}
}

func (w *workspace) overLimit() bool { return dirSize(w.cacheDir())-w.seeded > w.limit }

// start fills the build cache from the base.
func (w *workspace) start() {
	w.inUse.Lock()
	defer w.inUse.Unlock()
	w.reset()
}

// reset makes the build cache a copy of the base, or empty when there is no
// base to use. The caller holds the write lock.
func (w *workspace) reset() {
	_ = os.RemoveAll(w.cacheDir())
	w.seeded = 0
	if size := dirSize(w.base); size == 0 || size > maxBase {
		return
	}
	// Another run may replace the base meanwhile; it is only a head start.
	if err := os.CopyFS(w.cacheDir(), os.DirFS(w.base)); err != nil {
		_ = os.RemoveAll(w.cacheDir())
		return
	}
	w.seeded = dirSize(w.cacheDir())
}

// saveBase makes the build cache the base of later runs. It is called before
// the first break, and does nothing when the run compiled nothing new.
func (w *workspace) saveBase() {
	w.inUse.Lock()
	defer w.inUse.Unlock()
	size := dirSize(w.cacheDir())
	if size == w.seeded {
		return
	}
	w.seeded = size
	next := filepath.Join(w.dir, "base")
	if os.CopyFS(next, os.DirFS(w.cacheDir())) != nil {
		return
	}
	_ = os.RemoveAll(w.base)
	_ = os.Rename(next, w.base) // fails when another run was first: its base will do
}

// close stops the commands that still run and removes the workspace. It
// keeps the lock, so no command starts afterwards.
func (w *workspace) close() {
	w.cancel()
	w.inUse.Lock()
	_ = os.RemoveAll(w.dir)
}

func dirSize(dir string) int64 {
	var size int64
	_ = filepath.WalkDir(dir, func(_ string, d fs.DirEntry, err error) error {
		if err != nil || d.IsDir() {
			return nil // a file may go while the directory is read
		}
		if info, err := d.Info(); err == nil {
			size += info.Size()
		}
		return nil
	})
	return size
}

// work is the workspace of this run.
var work *workspace

// openWork makes the workspace of this run, and has it removed when the run
// is interrupted.
func openWork(limit int64) {
	parent, err := os.UserCacheDir()
	if err != nil {
		parent = os.TempDir()
	}
	work, err = newWorkspace(filepath.Join(parent, "starlims-lsp-breaks"), limit)
	if err != nil {
		fatal("%v", err)
	}
	stop := make(chan os.Signal, 1)
	signal.Notify(stop, os.Interrupt, syscall.SIGTERM)
	go func() {
		<-stop
		exit(130)
	}()
	work.start()
}

// exit ends the program and leaves no workspace behind; os.Exit alone would,
// as it runs no deferred call.
func exit(code int) {
	if work != nil {
		work.close()
	}
	os.Exit(code)
}
