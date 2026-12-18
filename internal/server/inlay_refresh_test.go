package server

import (
	"testing"
	"time"
)

// refreshCalls starts a server for a client that does, or does not, take
// workspace/inlayHint/refresh, and returns how to change a setting and how
// to count the refresh requests that reach the client.
func refreshCalls(t *testing.T, refreshSupport bool) (configure func(ssl map[string]any), arrived func(want int)) {
	t.Helper()
	c := newTestClient(t)
	capabilities := map[string]any{}
	if refreshSupport {
		capabilities["workspace"] = map[string]any{"inlayHint": map[string]any{"refreshSupport": true}}
	}
	if _, err := c.send("initialize", map[string]any{"capabilities": capabilities}); err != nil {
		t.Fatal(err)
	}
	if _, err := c.send("initialized", map[string]any{}); err != nil {
		t.Fatal(err)
	}
	c.open("file:///hints.ssl", "sOut := Left(sIn, 2);\nnLen := Len(sIn);\n")
	configure = func(ssl map[string]any) {
		t.Helper()
		if _, err := c.send("workspace/didChangeConfiguration", map[string]any{"settings": map[string]any{"ssl": ssl}}); err != nil {
			t.Fatal(err)
		}
	}
	arrived = func(want int) {
		t.Helper()
		// The request leaves on a goroutine of its own: wait for the ones
		// expected, then a moment more for one too many.
		got := 0
		for waiting := true; waiting; {
			wait := 50 * time.Millisecond
			if got < want {
				wait = 2 * time.Second
			}
			select {
			case method := <-c.calls:
				if method != MethodWorkspaceInlayHintRefresh {
					t.Fatalf("the server sent %s", method)
				}
				got++
			case <-time.After(wait):
				waiting = false
			}
		}
		if got != want {
			t.Fatalf("refresh requests = %d, want %d", got, want)
		}
	}
	return configure, arrived
}

func TestInlayHints_SettingChangeAsksTheEditorToFetchAgain(t *testing.T) {
	// [spec feature.inlay_hints/A16]
	configure, arrived := refreshCalls(t, true)

	configure(map[string]any{"inlayHints": map[string]any{"minParameterCount": 1}})
	arrived(1)
	configure(map[string]any{"inlayHints": map[string]any{"enabled": false}})
	arrived(1)

	// A change that leaves the hints as they are asks for nothing.
	configure(map[string]any{"inlayHints": map[string]any{"enabled": false, "minParameterCount": 1}})
	configure(map[string]any{"format": map[string]any{"indentSize": 2}})
	configure(map[string]any{"inlayHints": map[string]any{"minParameterCount": "many"}})
	arrived(0)

	configure(map[string]any{"inlayHints": map[string]any{"enabled": true}})
	arrived(1)
}

func TestInlayHints_NoRefreshForAClientThatDoesNotTakeIt(t *testing.T) {
	// [spec feature.inlay_hints/A16]
	configure, arrived := refreshCalls(t, false)
	configure(map[string]any{"inlayHints": map[string]any{"minParameterCount": 1}})
	configure(map[string]any{"inlayHints": map[string]any{"enabled": false}})
	arrived(0)
}
