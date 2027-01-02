package server

// The ssl/workspaceDiagnostics request: the problems of the workspace's
// closed files, a part at a time. Normative behavior:
// catalog/features/workspace_diagnostics.md.

import (
	"fmt"
	"runtime/debug"
	"sort"
	"time"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// MethodWorkspaceDiagnostics is the custom request for the problems of the
// closed files.
const MethodWorkspaceDiagnostics = "ssl/workspaceDiagnostics"

// WorkspaceDiagnosticsParams are the parameters of an
// ssl/workspaceDiagnostics request. Cursor is the `next` of the answer
// before; without one the files are checked from the first.
type WorkspaceDiagnosticsParams struct {
	Cursor string `json:"cursor,omitempty"`
}

// WorkspaceDiagnosticsResult is one part of the closed files' problems.
type WorkspaceDiagnosticsResult struct {
	// Items are the files of this part that have problems.
	Items []FileDiagnostics `json:"items"`
	// Next is the cursor to ask for the next part with; absent, every
	// file is checked.
	Next string `json:"next,omitempty"`
	// Checked of Total closed files are behind the cursor.
	Checked int `json:"checked"`
	Total   int `json:"total"`
	// Indexing is true while the workspace index is still being built:
	// nothing was checked, and the client asks the same again.
	Indexing bool `json:"indexing"`
}

// FileDiagnostics are the problems of one file, as they would be published
// were it open.
type FileDiagnostics struct {
	URI         string                `json:"uri"`
	Diagnostics []protocol.Diagnostic `json:"diagnostics"`
}

// workspaceDiagnosticsBudget is how long one answer goes on checking files.
// The server answers one message at a time, so this is how long a request
// of an open document can have to wait for it. An answer checks at least
// one file.
var workspaceDiagnosticsBudget = 100 * time.Millisecond

// handleWorkspaceDiagnostics answers ssl/workspaceDiagnostics. The files are
// taken in order of their URI, and the cursor is the last one checked, so a
// file added or removed between two parts moves no other.
func (s *SSLServer) handleWorkspaceDiagnostics(params *WorkspaceDiagnosticsParams) *WorkspaceDiagnosticsResult {
	result := &WorkspaceDiagnosticsResult{Items: []FileDiagnostics{}}
	if s.workspaceIndex == nil {
		return result
	}
	if s.workspaceIndex.IsIndexing() {
		result.Indexing = true
		result.Next = params.Cursor
		return result
	}
	var closed []string
	for _, fs := range s.workspaceIndex.Files() {
		if !s.documents.IsOpen(fs.URI) {
			closed = append(closed, fs.URI)
		}
	}
	sort.Strings(closed)
	at := sort.Search(len(closed), func(i int) bool { return closed[i] > params.Cursor })

	stop := time.Now().Add(workspaceDiagnosticsBudget)
	for at < len(closed) {
		uri := closed[at]
		at++
		if found := s.closedFileDiagnostics(uri); len(found) > 0 {
			result.Items = append(result.Items, FileDiagnostics{URI: uri, Diagnostics: found})
		}
		if !time.Now().Before(stop) {
			break
		}
	}
	result.Checked, result.Total = at, len(closed)
	if at < len(closed) {
		result.Next = closed[at-1]
	}
	return result
}

// closedFileDiagnostics returns the problems of a file that is not open,
// read from disk. It keeps nothing of the file. A file that is gone has
// none, and neither has one whose check panics: an error would end every
// run at that file.
func (s *SSLServer) closedFileDiagnostics(uri string) (found []protocol.Diagnostic) {
	defer func() {
		if rec := recover(); rec != nil {
			fmt.Fprintf(serverLog, "ssl-lsp: panic checking %s: %v\n%s\n", uri, rec, debug.Stack())
			found = nil
		}
	}()
	content, err := readSource(uriToPath(uri))
	if err != nil {
		return nil
	}
	cache := parseContent(uri, 0, content)
	return s.protocolDiagnostics(uri, content, s.diagnosticsWith(uri, content, cache, s.workspaceInputsFor(uri, cache.Tokens)))
}
