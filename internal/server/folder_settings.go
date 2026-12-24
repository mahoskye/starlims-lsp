package server

import (
	"fmt"
	"reflect"
	"runtime/debug"
	"strings"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
)

// Settings by workspace folder (feature.diagnostics_pipeline, "Settings
// for each folder"): a client that announces `workspace.configuration` is
// asked for section `ssl` once for each folder, and for each open document
// outside every folder, and the answer holds for the documents of that
// scope. s.settings, from initializationOptions and didChangeConfiguration,
// is what each answer is laid over, and what holds with no answer.

// folderSettings is what the client answered, by scope: a folder of
// rootURIs, or a document outside every one.
type folderSettings struct {
	// ask records that the client answers workspace/configuration.
	ask bool
	// spelling holds each folder's address as the client gave it, which is
	// how it is asked for.
	spelling map[string]string
	byScope  map[string]Settings
	// asked holds, per scope, the number of the question asked last: an
	// answer to an earlier one is out of date.
	asked map[string]int
	count int
	// checked holds, per open document, the settings its published
	// diagnostics were computed with.
	checked map[string]Settings
}

func newFolderSettings() folderSettings {
	return folderSettings{spelling: map[string]string{}, byScope: map[string]Settings{}, asked: map[string]int{}, checked: map[string]Settings{}}
}

// settingsFor returns the settings that hold for the document at uri.
func (s *SSLServer) settingsFor(uri string) Settings {
	if !s.folders.ask {
		return s.settings
	}
	if settings, ok := s.folders.byScope[s.settingsScope(uri)]; ok {
		return settings
	}
	return s.settings
}

// settingsScope returns the innermost workspace folder that holds uri, or
// uri itself when none does.
func (s *SSLServer) settingsScope(uri string) string {
	scope := ""
	for _, root := range s.rootURIs {
		if len(root) > len(scope) && strings.HasPrefix(uri, strings.TrimSuffix(root, "/")+"/") {
			scope = root
		}
	}
	if scope == "" {
		return uri
	}
	return scope
}

// askAllSettings asks the client for the settings of every folder and of
// every open document outside them.
func (s *SSLServer) askAllSettings(context *glsp.Context) {
	scopes := append([]string(nil), s.rootURIs...)
	for _, uri := range s.documents.AllDocuments() {
		if s.settingsScope(uri) == uri {
			scopes = append(scopes, uri)
		}
	}
	s.askSettings(context, scopes)
}

// askSettings asks the client for the settings of scopes and, once it
// answers, checks again the open documents whose settings are others than
// they were checked with. The request waits for the client's answer, which
// only the goroutine that called this handler can read, so it leaves on
// its own (as the watcher registration does in registerFileWatcher).
func (s *SSLServer) askSettings(context *glsp.Context, scopes []string) {
	if !s.folders.ask || len(scopes) == 0 || context == nil || context.Call == nil {
		return
	}
	s.folders.count++
	number := s.folders.count
	section := "ssl"
	params := protocol.ConfigurationParams{}
	for _, scope := range scopes {
		s.folders.asked[scope] = number
		asked := scope
		if spelled, ok := s.folders.spelling[scope]; ok {
			asked = spelled
		} else if spelled, ok := s.clientURIs[scope]; ok {
			asked = spelled
		}
		params.Items = append(params.Items, protocol.ConfigurationItem{ScopeURI: &asked, Section: &section})
	}
	go func() {
		var answers []any
		context.Call(string(protocol.ServerWorkspaceConfiguration), params, &answers)
		s.takeSettings(context, number, scopes, answers)
	}()
}

// takeSettings puts the client's answers in force. A client that answered
// with an error, or with fewer answers than questions, leaves the settings
// as they are.
func (s *SSLServer) takeSettings(context *glsp.Context, number int, scopes []string, answers []any) {
	if len(answers) != len(scopes) {
		return
	}
	s.mu.Lock()
	if s.shutdown {
		s.mu.Unlock()
		return
	}
	hintsChanged := false
	for i, scope := range scopes {
		if s.folders.asked[scope] != number {
			continue
		}
		before, had := s.folders.byScope[scope]
		if !had {
			before = s.settings
		}
		after := s.settings
		if answers[i] == nil {
			delete(s.folders.byScope, scope)
		} else {
			after.apply(map[string]any{"ssl": answers[i]})
			s.folders.byScope[scope] = after
		}
		hintsChanged = hintsChanged || before.InlayHints != after.InlayHints
	}
	uris := s.documents.AllDocuments()
	refreshHints := hintsChanged && s.inlayHintRefresh
	s.mu.Unlock()

	for _, uri := range uris {
		s.recheckForSettings(uri)
	}
	if refreshHints {
		context.Call(MethodWorkspaceInlayHintRefresh, nil, nil)
	}
}

// recheckForSettings publishes the diagnostics of the open document at uri
// again when its settings are not those it was checked with. It holds s.mu
// for this document alone, as refreshOne does.
func (s *SSLServer) recheckForSettings(uri string) {
	s.mu.Lock()
	defer s.mu.Unlock()
	defer func() {
		if rec := recover(); rec != nil {
			fmt.Fprintf(serverLog, "ssl-lsp: panic checking under new settings: %v\n%s\n", rec, debug.Stack())
		}
	}()
	checked, ok := s.folders.checked[uri]
	if !ok || s.notify == nil || s.shutdown || reflect.DeepEqual(checked, s.settingsFor(uri)) {
		return
	}
	s.validateDocument(&glsp.Context{Notify: s.notify}, uri)
}

// remember keeps a folder's address as the client spells it.
func (f *folderSettings) remember(spelled string) {
	f.spelling[trimRootSlash(canonicalURI(spelled))] = spelled
}

// forget drops what was answered for a scope that is gone.
func (f *folderSettings) forget(scope string) {
	delete(f.spelling, scope)
	delete(f.byScope, scope)
	delete(f.asked, scope)
	delete(f.checked, scope)
}
