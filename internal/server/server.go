package server

import (
	"cmp"
	"encoding/json"
	"errors"
	"fmt"
	"maps"
	"path/filepath"
	"reflect"
	"regexp"
	"slices"
	"strings"
	"sync"
	"sync/atomic"

	"starlims-lsp/internal/providers"

	"github.com/tliron/glsp"
	protocol "github.com/tliron/glsp/protocol_3_16"
	"github.com/tliron/glsp/server"
)

// ClientSettings represents the settings sent from the client.
type ClientSettings struct {
	SSL *SSLSettings `json:"ssl"`
}

// SSLSettings represents SSL-specific settings from the client.
type SSLSettings struct {
	Format       *FormatSettings       `json:"format"`
	Diagnostics  *DiagnosticsSettings  `json:"diagnostics"`
	InlayHints   *InlayHintsSettings   `json:"inlayHints"`
	IntelliSense *IntelliSenseSettings `json:"intellisense"`
}

// IntelliSenseSettings groups completion/signature-help client settings.
type IntelliSenseSettings struct {
	SignatureHelp *SignatureHelpSettings `json:"signatureHelp"`
}

// SignatureHelpSettings configures signature help behavior.
type SignatureHelpSettings struct {
	// AutoTrigger controls whether the server advertises trigger characters
	// for signature help. When false (default), signature help still works
	// on explicit invocation (Ctrl+Shift+Space) and hover, but does not
	// auto-pop while typing. See issue #9.
	AutoTrigger *bool `json:"autoTrigger"`
}

// DiagnosticsSettings represents diagnostics settings from the client.
type DiagnosticsSettings struct {
	HungarianNotation *bool `json:"hungarianNotation"`
	HungarianTypes    *bool `json:"hungarianTypes"`
	UnusedVariables   *bool `json:"unusedVariables"`
	// UndeclaredVariables and SQLParams are the other two checks of
	// --strict (issue #405).
	UndeclaredVariables *bool `json:"undeclaredVariables"`
	SQLParams           *bool `json:"sqlParams"`
	// UndeclaredAssignments reports a variable that only an assignment
	// makes (issue #417).
	UndeclaredAssignments *bool `json:"undeclaredAssignments"`
	// NeverSetVariables reports a local that is read and never given a
	// value (issue #419).
	NeverSetVariables *bool `json:"neverSetVariables"`
	// UnknownScripts reports dispatch targets no script of the workspace
	// answers to (issue #404).
	UnknownScripts *bool `json:"unknownScripts"`
	// InfoDiagnostics enables the info severity tier (advisory detail for
	// assistant/LLM consumers and completionist teams). Default off —
	// info diagnostics are dropped unless enabled or per-rule configured.
	InfoDiagnostics   *bool     `json:"infoDiagnostics"`
	HungarianPrefixes *[]string `json:"hungarianPrefixes"`
	Globals           *[]string `json:"globals"`
	MaxBlockDepth     *int      `json:"maxBlockDepth"`
	// Size review triggers (issue #344) and the size ceiling (issue #358);
	// 0 disables each.
	MaxProcedureCodeLines *int               `json:"maxProcedureCodeLines"`
	MaxScriptCodeLines    *int               `json:"maxScriptCodeLines"`
	MaxScriptProcedures   *int               `json:"maxScriptProcedures"`
	MaxScriptBytes        *int               `json:"maxScriptBytes"`
	Rules                 *map[string]string `json:"rules"`
	// EndpointPatterns is a list of substrings/suffixes; any URI whose
	// lowercased path contains one of these is treated as an endpoint
	// script (Request/Response are then pre-injected ambients). In
	// addition to this setting, a leading-docblock `Endpoint:` marker
	// in the first ~30 lines also activates endpoint mode.
	EndpointPatterns *[]string `json:"endpointPatterns"`
}

// InlayHintsSettings represents inlay hint settings from the client.
type InlayHintsSettings struct {
	Enabled           *bool `json:"enabled"`
	MinParameterCount *int  `json:"minParameterCount"`
	// DispatcherParameters shows the names of DoProc's and ExecFunction's
	// own two parameters (default true).
	DispatcherParameters *bool `json:"dispatcherParameters"`
}

// FormatSettings represents formatting settings from the client.
type FormatSettings struct {
	IndentStyle               *string            `json:"indentStyle"`
	IndentSize                *int               `json:"indentSize"`
	MaxLineLength             *int               `json:"maxLineLength"`
	OperatorSpacing           *bool              `json:"operatorSpacing"`
	CommaSpacing              *bool              `json:"commaSpacing"`
	SemicolonEnforcement      *bool              `json:"semicolonEnforcement"`
	BlankLinesBetweenProcs    *int               `json:"blankLinesBetweenProcs"`
	BlankLineBetweenBlocks    *bool              `json:"blankLineBetweenBlocks"`
	BlankLinesBetweenSections *bool              `json:"blankLinesBetweenSections"`
	TrimTrailingWhitespace    *bool              `json:"trimTrailingWhitespace"`
	MaxConsecutiveBlankLines  *int               `json:"maxConsecutiveBlankLines"`
	BuiltinFunctionCase       *string            `json:"builtinFunctionCase"`
	SQL                       *SQLFormatSettings `json:"sql"`
}

// SQLFormatSettings represents SQL formatting settings from the client.
type SQLFormatSettings struct {
	Enabled          *bool   `json:"enabled"`
	Style            *string `json:"style"`
	KeywordCase      *string `json:"keywordCase"`
	IdentifierCase   *string `json:"identifierCase"`
	IndentSize       *int    `json:"indentSize"`
	MaxLineLength    *int    `json:"maxLineLength"`
	DetectSQLStrings *bool   `json:"detectSQLStrings"`
}

const serverName = "starlims-lsp"

// Version is the server version reported to LSP clients in
// `InitializeResult.serverInfo.version`. It is overridden at startup by
// the cmd/starlims-lsp main package via SetVersion so the wire-reported
// version matches the binary's built-in version (which is in turn supplied
// at build time by `-X main.version=...`).
var version = "dev"

// SetVersion overrides the version reported to LSP clients. Call from main
// before NewSSLServer.
func SetVersion(v string) {
	if v != "" {
		version = v
	}
}

// ExtendedServerCapabilities embeds the standard capabilities and adds LSP 3.17 features.
type ExtendedServerCapabilities struct {
	protocol.ServerCapabilities
	// InlayHintProvider indicates inlay hint support (LSP 3.17).
	InlayHintProvider bool `json:"inlayHintProvider,omitempty"`
	// PositionEncoding names the encoding of every position's Character
	// (LSP 3.17). Always "utf-16": it is the LSP default every client
	// must support, so stating it explicitly changes nothing for a 3.16
	// client and tells a 3.17 client not to expect any other encoding.
	PositionEncoding string `json:"positionEncoding,omitempty"`
}

// ExtendedInitializeResult is the initialize result with extended capabilities.
type ExtendedInitializeResult struct {
	Capabilities ExtendedServerCapabilities           `json:"capabilities"`
	ServerInfo   *protocol.InitializeResultServerInfo `json:"serverInfo,omitempty"`
}

// SSLServer is the SSL language server.
type SSLServer struct {
	// answers keeps what a rename request works out more than once.
	answers         requestAnswers
	documents       *DocumentManager
	handler         protocol.Handler
	settings        Settings
	documentVersion map[string]int
	// clientURIs holds, for each open document the client opened under
	// another spelling of its address than the canonical one, that
	// spelling (client_spelling.go).
	clientURIs     map[string]string
	savedOpen      map[string]bool
	diskDirtyOpen  map[string]bool
	workspaceIndex *WorkspaceIndex
	rootURIs       []string
	// folders holds the settings the client gave for one folder each.
	folders folderSettings

	// mu serializes message handling (WrapperHandler.Handle) with the one
	// background task that reads the same state, scheduleRefresh.
	mu sync.Mutex
	// checkedInputs holds, per open document, the workspace inputs its
	// published diagnostics were computed with.
	checkedInputs  map[string]workspaceInputs
	refreshPending atomic.Bool
	// inputsEpoch counts the changes that can move a document's workspace
	// inputs (each scheduleRefresh), and checkedEpoch holds, per open
	// document, the count when it was last checked. A document checked
	// since the last change is not worked out again by the refresh.
	inputsEpoch  atomic.Int64
	checkedEpoch map[string]int64
	// published holds, per open document, the findings sent last.
	published map[string]publishedSet
	// cachedDiags caches uncapped diagnostics per open document keyed by
	// content, workspace/index state, and active diagnostic settings so
	// repeated codeAction requests on cursor moves avoid recomputation.
	cachedDiags map[string]cachedDiagSet
	// sharedFacts holds, per open document changed since it was opened,
	// what other documents' problems read from it (sharedFactsOf).
	sharedFacts map[string]string
	// lastGraph is the call graph built last, and the state it was built
	// from (graphKey).
	lastGraph struct {
		key string
		g   *callGraph
	}
	// notify sends a notification outside a request; nil until
	// `initialized`.
	notify glsp.NotifyFunc
	// watchFiles records that the client accepts a file watcher
	// registered after startup; watcherRegistered prevents duplicate registration.
	watchFiles        bool
	watcherRegistered bool
	// inlayHintRefresh records that the client takes
	// workspace/inlayHint/refresh.
	inlayHintRefresh bool
	// call sends a request outside a request; nil until `initialized`.
	call glsp.CallFunc
	// shownHints is what the workspace said of the targets in each open
	// document when its inlay hints were last asked for.
	shownHints map[string]map[string][]string
	shutdown   bool
	// exitedEarly records an `exit` with no `shutdown` before it.
	exitedEarly bool
}

// Settings contains server settings.
type Settings struct {
	MaxNumberOfProblems      int
	Diagnostics              providers.DiagnosticOptions
	Formatting               providers.FormattingOptions
	InlayHints               providers.InlayHintOptions
	SignatureHelpAutoTrigger bool
	// EndpointPatterns is a list of case-insensitive path substrings;
	// any document URI whose lowercased path contains one of these
	// patterns is treated as an SSL endpoint script.
	EndpointPatterns []string
}

// DefaultSettings returns default settings.
func DefaultSettings() Settings {
	return Settings{
		MaxNumberOfProblems:      100,
		Diagnostics:              providers.DefaultDiagnosticOptions(),
		Formatting:               providers.DefaultFormattingOptions(),
		InlayHints:               providers.DefaultInlayHintOptions(),
		SignatureHelpAutoTrigger: false,
	}
}

// NewSSLServer creates a new SSL language server.
func NewSSLServer() *SSLServer {
	s := &SSLServer{
		documents:       NewDocumentManager(),
		settings:        DefaultSettings(),
		folders:         newFolderSettings(),
		documentVersion: make(map[string]int),
		checkedInputs:   make(map[string]workspaceInputs),
		checkedEpoch:    make(map[string]int64),
		sharedFacts:     make(map[string]string),
		published:       make(map[string]publishedSet),
		cachedDiags:     make(map[string]cachedDiagSet),
	}

	s.handler = protocol.Handler{
		Initialize:                         s.handleInitialize,
		Initialized:                        s.handleInitialized,
		Shutdown:                           s.handleShutdown,
		Exit:                               s.handleExit,
		TextDocumentDidOpen:                s.handleDidOpen,
		TextDocumentDidChange:              s.handleDidChange,
		TextDocumentDidClose:               s.handleDidClose,
		TextDocumentCompletion:             s.handleCompletion,
		TextDocumentHover:                  s.handleHover,
		TextDocumentDefinition:             s.handleDefinition,
		TextDocumentReferences:             s.handleReferences,
		TextDocumentDocumentHighlight:      s.handleDocumentHighlight,
		TextDocumentDocumentSymbol:         s.handleDocumentSymbol,
		TextDocumentCodeAction:             s.handleCodeAction,
		TextDocumentFoldingRange:           s.handleFoldingRange,
		TextDocumentSelectionRange:         s.handleSelectionRange,
		TextDocumentSignatureHelp:          s.handleSignatureHelp,
		TextDocumentDidSave:                s.handleDidSave,
		TextDocumentFormatting:             s.handleFormatting,
		TextDocumentRangeFormatting:        s.handleRangeFormatting,
		TextDocumentRename:                 s.handleRename,
		TextDocumentPrepareRename:          s.handlePrepareRename,
		TextDocumentSemanticTokensFull:     s.handleSemanticTokensFull,
		TextDocumentSemanticTokensRange:    s.handleSemanticTokensRange,
		WorkspaceSymbol:                    s.handleWorkspaceSymbol,
		WorkspaceDidChangeConfiguration:    s.handleDidChangeConfiguration,
		WorkspaceDidChangeWatchedFiles:     s.handleDidChangeWatchedFiles,
		WorkspaceDidChangeWorkspaceFolders: s.handleDidChangeWorkspaceFolders,
	}

	return s
}

// Run starts the language server.
func (s *SSLServer) Run() error {
	wrapper := NewWrapperHandler(&s.handler, s)
	srv := server.NewServer(wrapper, serverName, false)
	if err := srv.RunStdio(); err != nil {
		return err
	}
	s.mu.Lock()
	defer s.mu.Unlock()
	if s.exitedEarly {
		// The protocol gives this exit code 1.
		return errExitWithoutShutdown
	}
	return nil
}

var errExitWithoutShutdown = errors.New("the client sent exit without shutdown")

// handleInitialize handles the initialize request.
func (s *SSLServer) handleInitialize(context *glsp.Context, params *protocol.InitializeParams) (any, error) {
	// Capture workspace roots for indexing (ignoring empty URIs and duplicates)
	addRoot := func(uri string) {
		uri = trimRootSlash(uri)
		if uri == "" || slices.Contains(s.rootURIs, uri) {
			return
		}
		s.rootURIs = append(s.rootURIs, uri)
	}
	if len(params.WorkspaceFolders) > 0 {
		for _, folder := range params.WorkspaceFolders {
			addRoot(canonicalURI(folder.URI))
			s.folders.remember(folder.URI)
		}
	} else if params.RootURI != nil {
		addRoot(canonicalURI(*params.RootURI))
	} else if params.RootPath != nil && *params.RootPath != "" {
		addRoot(pathToURI(*params.RootPath))
	}

	// Issue #55: apply settings sent via initializationOptions. The VS Code
	// extension sends its rebuilt settings tree (ssl.diagnostics.globals,
	// etc.) here at startup. Without this, configured globals — and every
	// other client setting — were silently dropped until the user happened
	// to change a setting later.
	if params.InitializationOptions != nil {
		s.applySettings(params.InitializationOptions)
	}

	if ws := params.Capabilities.Workspace; ws != nil && ws.Configuration != nil {
		s.folders.ask = *ws.Configuration
	}
	if ws := params.Capabilities.Workspace; ws != nil && ws.DidChangeWatchedFiles != nil {
		dynamic := ws.DidChangeWatchedFiles.DynamicRegistration
		s.watchFiles = dynamic != nil && *dynamic
	}

	capabilities := s.handler.CreateServerCapabilities()

	capabilities.TextDocumentSync = protocol.TextDocumentSyncKindIncremental
	capabilities.CompletionProvider = &protocol.CompletionOptions{
		// Only ':' is advertised. '.' and ',' fire too aggressively during
		// list/decimal/expression entry. '(' was removed because the popup
		// it produced after typing an open-paren competed with signature
		// help and the full inventory it dumped was noisy. ':' is kept
		// because it is the SSL keyword prefix (`:DECLARE`) and the
		// member-access operator (`obj:prop`) — both are high-signal
		// completion moments. When ':' fires and no context-aware match is
		// found (see contextAwareCompletions), the handler returns only
		// keyword completions. The full inventory is reserved for explicit
		// Ctrl+Space invocation. See issue #8.
		TriggerCharacters: []string{":"},
	}
	capabilities.HoverProvider = true
	capabilities.DefinitionProvider = true
	capabilities.ReferencesProvider = true
	capabilities.DocumentHighlightProvider = true
	capabilities.DocumentSymbolProvider = true
	capabilities.CodeActionProvider = &protocol.CodeActionOptions{
		CodeActionKinds: []protocol.CodeActionKind{
			protocol.CodeActionKind(providers.CodeActionKindQuickFix),
			protocol.CodeActionKind(providers.CodeActionKindSourceFixAll),
		},
	}
	capabilities.FoldingRangeProvider = true
	capabilities.SelectionRangeProvider = true
	// Signature help is always supported via explicit invocation
	// (Ctrl+Shift+Space). Auto-trigger characters are only advertised when
	// the user opts in via ssl.intellisense.signatureHelp.autoTrigger,
	// because the popup obscures the line being typed otherwise. See #9.
	sigHelpOpts := &protocol.SignatureHelpOptions{}
	if s.settings.SignatureHelpAutoTrigger {
		sigHelpOpts.TriggerCharacters = []string{"(", ","}
		sigHelpOpts.RetriggerCharacters = []string{","}
	}
	capabilities.SignatureHelpProvider = sigHelpOpts
	capabilities.DocumentFormattingProvider = true
	capabilities.DocumentRangeFormattingProvider = true
	capabilities.WorkspaceSymbolProvider = true
	capabilities.Workspace = &protocol.ServerCapabilitiesWorkspace{
		WorkspaceFolders: &protocol.WorkspaceFoldersServerCapabilities{
			Supported:           ptrTo(true),
			ChangeNotifications: &protocol.BoolOrString{Value: true},
		},
	}
	capabilities.RenameProvider = &protocol.RenameOptions{
		PrepareProvider: ptrTo(true),
	}
	capabilities.SemanticTokensProvider = semanticTokensOptions()
	// The custom requests, each with the version of its result's shape
	// (feature.syntax_tree, feature.call_graph, feature.lexical_tokens,
	// feature.workspace_diagnostics).
	capabilities.Experimental = map[string]any{
		"ssl": map[string]int{
			"syntaxTree":           1,
			"callGraph":            1,
			"workspaceDiagnostics": 1,
			"lexicalTokens":        1,
		},
	}

	// Return extended capabilities with inlay hint support
	return ExtendedInitializeResult{
		Capabilities: ExtendedServerCapabilities{
			ServerCapabilities: capabilities,
			InlayHintProvider:  true,
			PositionEncoding:   positionEncodingUTF16,
		},
		ServerInfo: &protocol.InitializeResultServerInfo{
			Name:    serverName,
			Version: &version,
		},
	}, nil
}

// handleInitialized handles the initialized notification.
func (s *SSLServer) handleInitialized(ctx *glsp.Context, params *protocol.InitializedParams) error {
	s.notify, s.call = ctx.Notify, ctx.Call
	s.askAllSettings(ctx)

	// Start workspace indexing if we have roots
	if len(s.rootURIs) > 0 {
		s.workspaceIndex = NewWorkspaceIndex(s.rootURIs)
		s.workspaceIndex.onChange = s.scheduleRefresh
		s.workspaceIndex.StartBackgroundIndex()

		// Register file watchers for SSL file types, with a client that
		// says it accepts them this way.
		s.registerFileWatcher(ctx)
	}

	return nil
}

// registerFileWatcher dynamically registers SSL file-system watchers once when
// the client advertised dynamicRegistration support.
func (s *SSLServer) registerFileWatcher(ctx *glsp.Context) {
	if !s.watchFiles || s.watcherRegistered || ctx == nil || ctx.Call == nil {
		return
	}
	s.watcherRegistered = true
	// IMPORTANT: ctx.Call is a synchronous client→server round-trip and
	// handlers run on the same goroutine that reads incoming messages.
	// Calling it inline deadlocks: the reader is blocked waiting for the
	// client's registerCapability response, which can only arrive via the
	// reader. Run the registration in a background goroutine so the handler
	// returns and the reader keeps pumping messages.
	go ctx.Call(string(protocol.ServerClientRegisterCapability),
		protocol.RegistrationParams{
			Registrations: []protocol.Registration{{
				ID:     "ssl-file-watcher",
				Method: string(protocol.MethodWorkspaceDidChangeWatchedFiles),
				RegisterOptions: protocol.DidChangeWatchedFilesRegistrationOptions{
					Watchers: []protocol.FileSystemWatcher{
						{GlobPattern: "**/*.srvscr"},
						{GlobPattern: "**/*.ssl"},
						{GlobPattern: "**/*.ssl.txt"},
						{GlobPattern: "**/*.ds"},
						{GlobPattern: "**/*.ds.txt"},
					},
				},
			}},
		}, nil)
}

// handleShutdown handles the shutdown request.
func (s *SSLServer) handleShutdown(context *glsp.Context) error {
	s.shutdown = true
	if s.workspaceIndex != nil {
		s.workspaceIndex.Stop()
	}
	return nil
}

// handleExit handles the exit notification. The connection closes after it.
func (s *SSLServer) handleExit(context *glsp.Context) error {
	s.exitedEarly = !s.shutdown
	return nil
}

// handleDidOpen handles document open.
func (s *SSLServer) handleDidOpen(context *glsp.Context, params *protocol.DidOpenTextDocumentParams) error {
	uri := canonicalURI(params.TextDocument.URI)
	version := int(params.TextDocument.Version)
	content := params.TextDocument.Text

	s.documents.SetDocument(uri, content, version)
	s.documentVersion[uri] = version
	s.rememberSpelling(uri, params.TextDocument.URI)
	s.inputsEpoch.Add(1)
	if s.settingsScope(uri) == uri {
		s.askSettings(context, []string{uri})
	}

	// An editor opens a file with the text it holds, which is not always
	// the text on disk (an unsaved buffer restored): what other open
	// documents read from it is read from that text from now on, as after
	// a change (feature.diagnostics_pipeline A49).
	if s.workspaceIndex != nil {
		s.sharedFacts[uri] = s.sharedFactsOf(uri)
		s.scheduleRefresh()
	}

	// Validate
	s.validateDocument(context, uri)

	return nil
}

// handleDidChange handles document changes.
func (s *SSLServer) handleDidChange(context *glsp.Context, params *protocol.DidChangeTextDocumentParams) error {
	uri := canonicalURI(params.TextDocument.URI)
	version := int(params.TextDocument.Version)

	// Get current content, as the client holds it: its ranges count a
	// byte-order mark it kept.
	content, ok := s.documents.ClientText(uri)
	if !ok {
		return nil
	}

	// Apply changes
	for _, change := range params.ContentChanges {
		if changeEvent, ok := change.(protocol.TextDocumentContentChangeEvent); ok {
			content = applyChange(content, changeEvent)
		} else if changeEventWhole, ok := change.(protocol.TextDocumentContentChangeEventWhole); ok {
			content = changeEventWhole.Text
		}
	}

	s.documents.SetDocument(uri, content, version)
	s.documentVersion[uri] = version
	// A client may send a change under the version it had (the document
	// is read again then): the count of changes moves in any case, for
	// the call graph, which reads every call.
	s.inputsEpoch.Add(1)

	// What other open documents take from this one is read from its
	// buffer, as definition reads it: their problems follow the edit, not
	// the next save (feature.diagnostics_pipeline A49). A document whose
	// inputs did not change is not published again, and a keystroke that
	// changes nothing they read (most of them, inside a procedure's body)
	// does not have them worked out again: 63 ms a keystroke with three
	// large files open. Scheduled before this document is checked, so the
	// refresh knows it is checked already.
	if s.workspaceIndex != nil {
		facts := s.sharedFactsOf(uri)
		if old, seen := s.sharedFacts[uri]; !seen || old != facts {
			s.sharedFacts[uri] = facts
			s.scheduleRefresh()
		}
	}

	// Validate
	s.validateDocument(context, uri)

	return nil
}

// handleDidClose handles document close.
func (s *SSLServer) handleDidClose(context *glsp.Context, params *protocol.DidCloseTextDocumentParams) error {
	uri := canonicalURI(params.TextDocument.URI)
	s.documents.RemoveDocument(uri)
	delete(s.documentVersion, uri)
	delete(s.checkedInputs, uri)
	delete(s.checkedEpoch, uri)
	delete(s.sharedFacts, uri)
	delete(s.published, uri)
	delete(s.cachedDiags, uri)
	s.folders.forget(uri)
	s.inputsEpoch.Add(1)

	// The server owns a document's diagnostics: the editor keeps showing
	// the last set of a closed file until it is told there are none.
	context.Notify(protocol.ServerTextDocumentPublishDiagnostics, protocol.PublishDiagnosticsParams{
		URI:         uri,
		Diagnostics: []protocol.Diagnostic{},
	})
	// That went out under the client's spelling. From here on the file is
	// one the client does not hold, and is named as the server names it.
	delete(s.clientURIs, uri)

	// Revert unsaved live overlays immediately or synchronously re-index if
	// the buffer was saved while open, so subsequent requests see exact disk
	// state without racing ReindexAsync.
	wasSaved := s.savedOpen[uri]
	delete(s.savedOpen, uri)
	wasDiskDirty := s.diskDirtyOpen[uri]
	delete(s.diskDirtyOpen, uri)
	if s.workspaceIndex != nil && s.workspaceIndex.Indexable(uri) {
		if wasDiskDirty {
			_ = s.workspaceIndex.IndexFile(uri)
			return nil
		}
		if wasSaved {
			_ = s.workspaceIndex.IndexFile(uri)
		} else {
			s.workspaceIndex.RevertLive(uri)
			s.workspaceIndex.ReindexAsync(uri)
		}
	}

	return nil
}

// handleDidSave handles document save.
func (s *SSLServer) handleDidSave(context *glsp.Context, params *protocol.DidSaveTextDocumentParams) error {
	uri := canonicalURI(params.TextDocument.URI)
	// The file on disk is what other files dispatch to, and the next
	// cross-file rename starts from its new procedure names.
	if s.workspaceIndex != nil && s.workspaceIndex.Indexable(uri) {
		if _, indexed := s.workspaceIndex.FileSymbolsFor(uri); !indexed {
			_ = s.workspaceIndex.IndexFile(uri)
		} else if s.documents.IsOpen(uri) {
			cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
			var class liveClass
			class.name, class.nameRange, class.isClass = providers.ClassStatement(cache.Tokens)
			class.includes = providers.ExtractIncludeTargets(cache.Tokens)
			class.tokens = cache.Tokens
			s.workspaceIndex.SyncLiveProcedures(uri, providers.NonInlineProcedures(cache.Tokens, cache.Procedures), class)
		}
		if s.savedOpen == nil {
			s.savedOpen = map[string]bool{}
		}
		s.savedOpen[uri] = true
		delete(s.diskDirtyOpen, uri)
		s.workspaceIndex.ReindexAsync(uri)
	}
	// Other open documents may include this one.
	s.scheduleRefresh()
	// Published again on save (feature.diagnostics_pipeline). The text did
	// not change: when what the document takes from other files did not
	// either, its last findings are sent as they are, where checking it
	// again took 391 ms at 20,000 lines on every save.
	if last, ok := s.published[uri]; ok {
		content, _ := s.documents.GetDocument(uri)
		cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
		epoch := s.inputsEpoch.Load()
		if last.content == content && reflect.DeepEqual(s.workspaceInputsFor(uri, cache.Tokens), s.checkedInputs[uri]) {
			s.checkedEpoch[uri] = epoch
			context.Notify(protocol.ServerTextDocumentPublishDiagnostics, protocol.PublishDiagnosticsParams{URI: uri, Diagnostics: last.diagnostics})
			return nil
		}
	}
	s.validateDocument(context, uri)
	return nil
}

// handleDidChangeWatchedFiles handles file system change events.
func (s *SSLServer) handleDidChangeWatchedFiles(context *glsp.Context, params *protocol.DidChangeWatchedFilesParams) error {
	if s.workspaceIndex == nil {
		return nil
	}
	for _, event := range params.Changes {
		uri := canonicalURI(event.URI)
		switch event.Type {
		case protocol.FileChangeTypeCreated, protocol.FileChangeTypeChanged:
			// Copies under dot-directories or outside the workspace are
			// never indexed (issue #255).
			if !s.workspaceIndex.Indexable(uri) {
				// A folder, when the client reports a new one as one
				// event: its files are the ones created.
				if event.Type == protocol.FileChangeTypeCreated {
					s.workspaceIndex.IndexFolderAsync(uri, s.documents.OpenURIs())
				}
				continue
			}
			// Skip if file is currently open (open document is more
			// up-to-date; saving or closing it re-indexes). Parsing runs on
			// the background worker: a large checkout delivers thousands of
			// events, and indexing them here would hold up every request
			// behind them (issue #258).
			if _, open := s.documents.GetDocument(uri); !open {
				s.workspaceIndex.ReindexAsync(uri)
			} else {
				if s.diskDirtyOpen == nil {
					s.diskDirtyOpen = map[string]bool{}
				}
				s.diskDirtyOpen[uri] = true
			}
		case protocol.FileChangeTypeDeleted:
			s.workspaceIndex.RemoveFile(uri)
		}
	}
	return nil
}

// handleDidChangeWorkspaceFolders adds or removes workspace folders at runtime,
// indexing added folders asynchronously and purging files beneath removed ones
// (while preserving any file still covered by a remaining root and open buffers).
func (s *SSLServer) handleDidChangeWorkspaceFolders(context *glsp.Context, params *protocol.DidChangeWorkspaceFoldersParams) error {
	if params == nil {
		return nil
	}
	changed := false
	for _, folder := range params.Event.Removed {
		uri := trimRootSlash(canonicalURI(folder.URI))
		if idx := slices.Index(s.rootURIs, uri); idx >= 0 {
			s.rootURIs = slices.Delete(s.rootURIs, idx, idx+1)
			s.folders.forget(uri)
			changed = true
		}
		if s.workspaceIndex != nil {
			s.workspaceIndex.RemoveRoot(uri)
		}
	}
	for _, folder := range params.Event.Added {
		uri := trimRootSlash(canonicalURI(folder.URI))
		if uri == "" || slices.Contains(s.rootURIs, uri) {
			continue
		}
		s.rootURIs = append(s.rootURIs, uri)
		s.folders.remember(folder.URI)
		changed = true
		if s.workspaceIndex == nil {
			s.workspaceIndex = NewWorkspaceIndex(nil)
			s.workspaceIndex.onChange = s.scheduleRefresh
			close(s.workspaceIndex.doneCh)
		}
		s.workspaceIndex.AddRoot(uri, s.documents.OpenURIs())
	}
	if len(params.Event.Added) > 0 {
		s.registerFileWatcher(context)
	}
	if changed {
		s.askAllSettings(context)
		s.inputsEpoch.Add(1)
		s.scheduleRefresh()
	}
	return nil
}

// handleDidChangeConfiguration handles configuration changes.
func (s *SSLServer) handleDidChangeConfiguration(context *glsp.Context, params *protocol.DidChangeConfigurationParams) error {
	hintsBefore := s.settings.InlayHints

	// Parse settings from client
	if params.Settings != nil {
		s.applySettings(params.Settings)
	}

	// The hints an editor shows were computed under the old settings, and
	// nothing in the document changed to make it ask again: ask it to. The
	// request waits for the client's answer, which only the goroutine that
	// called this handler can read, so it leaves on its own (as the watcher
	// registration does in handleInitialized).
	if s.inlayHintRefresh && s.settings.InlayHints != hintsBefore {
		go context.Call(MethodWorkspaceInlayHintRefresh, nil, nil)
	}

	// The settings of a folder may have changed too, or alone: a client
	// asked for them sends this with no settings in it.
	s.askAllSettings(context)

	// Re-validate all documents
	for _, uri := range s.documents.AllDocuments() {
		s.validateDocument(context, uri)
	}
	return nil
}

// applySettings applies client settings to server configuration.
func (s *SSLServer) applySettings(settings interface{}) {
	s.settings.apply(settings)
}

// apply takes over the settings a client sent. One it did not send, or
// sent with a value it cannot have, stays as it is.
func (to *Settings) apply(settings interface{}) {
	if settings == nil {
		return
	}

	// Convert settings to JSON and back to parse
	data, err := json.Marshal(settings)
	if err != nil {
		// Log the error but continue with existing settings
		// This is not fatal - we just can't apply the new settings
		return
	}

	var clientSettings ClientSettings
	problems := decodeSettings(data, &clientSettings)
	if ssl := clientSettings.SSL; ssl != nil && ssl.Format != nil {
		dropOutside(&ssl.Format.IndentSize, "ssl.format.indentSize", 1, 8, &problems)
		dropOutside(&ssl.Format.MaxLineLength, "ssl.format.maxLineLength", 0, 200, &problems)
		dropOutside(&ssl.Format.BlankLinesBetweenProcs, "ssl.format.blankLinesBetweenProcs", 0, 3, &problems)
		dropOutside(&ssl.Format.MaxConsecutiveBlankLines, "ssl.format.maxConsecutiveBlankLines", 0, noLimit, &problems)
		if ssl.Format.SQL != nil {
			dropOutside(&ssl.Format.SQL.IndentSize, "ssl.format.sql.indentSize", 1, 8, &problems)
			dropOutside(&ssl.Format.SQL.MaxLineLength, "ssl.format.sql.maxLineLength", 0, 200, &problems)
		}
	}
	if ssl := clientSettings.SSL; ssl != nil && ssl.Diagnostics != nil {
		d := ssl.Diagnostics
		dropOutside(&d.MaxBlockDepth, "ssl.diagnostics.maxBlockDepth", 0, noLimit, &problems)
		dropOutside(&d.MaxProcedureCodeLines, "ssl.diagnostics.maxProcedureCodeLines", 0, noLimit, &problems)
		dropOutside(&d.MaxScriptCodeLines, "ssl.diagnostics.maxScriptCodeLines", 0, noLimit, &problems)
		dropOutside(&d.MaxScriptProcedures, "ssl.diagnostics.maxScriptProcedures", 0, noLimit, &problems)
		dropOutside(&d.MaxScriptBytes, "ssl.diagnostics.maxScriptBytes", 0, noLimit, &problems)
	}
	if ssl := clientSettings.SSL; ssl != nil && ssl.InlayHints != nil {
		dropOutside(&ssl.InlayHints.MinParameterCount, "ssl.inlayHints.minParameterCount", 1, 20, &problems)
	}
	for _, problem := range problems {
		fmt.Fprintf(serverLog, "ssl-lsp: setting ignored: %s\n", problem)
	}

	if clientSettings.SSL == nil {
		return
	}

	if clientSettings.SSL.Format != nil {
		format := clientSettings.SSL.Format

		// Apply formatting settings
		applyOptional(&to.Formatting.IndentStyle, format.IndentStyle)
		applyOptional(&to.Formatting.IndentSize, format.IndentSize)
		applyOptional(&to.Formatting.MaxLineLength, format.MaxLineLength)
		applyOptional(&to.Formatting.OperatorSpacing, format.OperatorSpacing)
		applyOptional(&to.Formatting.CommaSpacing, format.CommaSpacing)
		applyOptional(&to.Formatting.SemicolonEnforcement, format.SemicolonEnforcement)
		applyOptional(&to.Formatting.BlankLinesBetweenProcs, format.BlankLinesBetweenProcs)
		applyOptional(&to.Formatting.BlankLineBetweenBlocks, format.BlankLineBetweenBlocks)
		applyOptional(&to.Formatting.BlankLinesBetweenSections, format.BlankLinesBetweenSections)
		applyOptional(&to.Formatting.TrimTrailingWhitespace, format.TrimTrailingWhitespace)
		applyOptional(&to.Formatting.MaxConsecutiveBlankLines, format.MaxConsecutiveBlankLines)
		applyOptional(&to.Formatting.BuiltinFunctionCase, format.BuiltinFunctionCase)

		// Apply SQL formatting settings
		if format.SQL != nil {
			sql := format.SQL
			applyOptional(&to.Formatting.SQL.Enabled, sql.Enabled)
			applyOptional(&to.Formatting.SQL.Style, sql.Style)
			applyOptional(&to.Formatting.SQL.KeywordCase, sql.KeywordCase)
			applyOptional(&to.Formatting.SQL.IdentifierCase, sql.IdentifierCase)
			applyOptional(&to.Formatting.SQL.IndentSize, sql.IndentSize)
			applyOptional(&to.Formatting.SQL.MaxLineLength, sql.MaxLineLength)
			applyOptional(&to.Formatting.SQL.DetectSQLStrings, sql.DetectSQLStrings)
		}
	}

	// Apply diagnostics settings
	if clientSettings.SSL.Diagnostics != nil {
		diagnostics := clientSettings.SSL.Diagnostics
		applyOptional(&to.Diagnostics.CheckHungarianNotation, diagnostics.HungarianNotation)
		applyOptional(&to.Diagnostics.CheckHungarianTypes, diagnostics.HungarianTypes)
		applyOptional(&to.Diagnostics.CheckUnusedVars, diagnostics.UnusedVariables)
		applyOptional(&to.Diagnostics.CheckUndeclaredVars, diagnostics.UndeclaredVariables)
		applyOptional(&to.Diagnostics.CheckSQLParams, diagnostics.SQLParams)
		applyOptional(&to.Diagnostics.CheckUndeclaredAssignments, diagnostics.UndeclaredAssignments)
		applyOptional(&to.Diagnostics.CheckVariablesNeverSet, diagnostics.NeverSetVariables)
		applyOptional(&to.Diagnostics.CheckUnknownScripts, diagnostics.UnknownScripts)
		applyOptional(&to.Diagnostics.IncludeInfoDiagnostics, diagnostics.InfoDiagnostics)
		applyOptional(&to.Diagnostics.HungarianPrefixes, diagnostics.HungarianPrefixes)
		applyOptional(&to.Diagnostics.GlobalVariables, diagnostics.Globals)
		applyOptional(&to.Diagnostics.MaxBlockDepth, diagnostics.MaxBlockDepth)
		applyOptional(&to.Diagnostics.MaxProcedureCodeLines, diagnostics.MaxProcedureCodeLines)
		applyOptional(&to.Diagnostics.MaxScriptCodeLines, diagnostics.MaxScriptCodeLines)
		applyOptional(&to.Diagnostics.MaxScriptProcedures, diagnostics.MaxScriptProcedures)
		applyOptional(&to.Diagnostics.MaxScriptBytes, diagnostics.MaxScriptBytes)
		if diagnostics.Rules != nil {
			to.Diagnostics.RuleOverrides = keptSeverities(to.Diagnostics.RuleOverrides, *diagnostics.Rules)
		}
		applyOptional(&to.EndpointPatterns, diagnostics.EndpointPatterns)
	}

	// Apply inlay hints settings
	if clientSettings.SSL.InlayHints != nil {
		inlayHints := clientSettings.SSL.InlayHints
		applyOptional(&to.InlayHints.Enabled, inlayHints.Enabled)
		applyOptional(&to.InlayHints.MinParameterCount, inlayHints.MinParameterCount)
		applyOptional(&to.InlayHints.DispatcherParameters, inlayHints.DispatcherParameters)
	}

	// Apply intellisense settings
	if clientSettings.SSL.IntelliSense != nil && clientSettings.SSL.IntelliSense.SignatureHelp != nil {
		applyOptional(&to.SignatureHelpAutoTrigger, clientSettings.SSL.IntelliSense.SignatureHelp.AutoTrigger)
	}
}

func applyOptional[T any](target *T, value *T) {
	if value != nil {
		*target = *value
	}
}

// isDataSourceURI checks if a document URI refers to a data source file (.ds or .ds.txt).
func isDataSourceURI(uri string) bool {
	lower := strings.ToLower(uri)
	return strings.HasSuffix(lower, ".ds") || strings.HasSuffix(lower, ".ds.txt")
}

// isEndpointFile decides whether a document should be treated as an SSL
// endpoint script (where `Request` and `Response` are pre-injected runtime
// ambients). It uses two signals:
//
//  1. Configured `EndpointPatterns` — any pattern whose lowercased value
//     appears as a substring of the lowercased URI activates endpoint mode.
//  2. A leading-docblock `Endpoint:` marker scanned from the first ~30
//     lines of the file (the same convention used by the SSL agent guides).
//
// The default-empty pattern list means there are zero false positives
// out of the box: users opt in either via the marker in their files or
// the workspace setting.
func isEndpointFile(uri string, content string, patterns []string) bool {
	// URIs are percent-escaped (canonicalURI), so a pattern is matched
	// against the URI and against its path: "Server Scripts/API" matches
	// as written.
	lowerURI := strings.ToLower(uri)
	lowerPath := strings.ToLower(filepath.ToSlash(uriToPath(uri)))
	for _, p := range patterns {
		if p == "" {
			continue
		}
		lp := strings.ToLower(p)
		if strings.Contains(lowerURI, lp) || strings.Contains(lowerPath, lp) {
			return true
		}
	}

	// Scan only the leading docblock region — keep this cheap and
	// resistant to false positives from a stray "Endpoint:" appearing
	// deeper in the file (e.g. inside a string literal or comment block
	// that documents something unrelated).
	const maxLines = 30
	lines := 0
	for i := 0; i < len(content) && lines < maxLines; i++ {
		if content[i] == '\n' {
			lines++
		}
	}
	head := content
	if lines >= maxLines {
		// Truncate to the first `maxLines` lines.
		count := 0
		for i := 0; i < len(content); i++ {
			if content[i] == '\n' {
				count++
				if count >= maxLines {
					head = content[:i]
					break
				}
			}
		}
	}
	// Match `Endpoint:` at the start of a leading docblock line (` * Endpoint:`)
	// or a leading single-line SSL comment (`/* Endpoint: ...;`). Case-insensitive.
	return endpointMarkerRegexp.MatchString(head)
}

var endpointMarkerRegexp = regexp.MustCompile(`(?im)^(?:[\s\x{FEFF}\x{00A0}]*/\*)?[\s*]*Endpoint\s*:`)

// computeDiagnostics parses and evaluates diagnostics for an open document
// using the server's active settings, data-source/endpoint classification,
// include closure, and workspace class-file dispatch targets.
func (s *SSLServer) computeDiagnostics(uri string) (content string, cache *DocumentCache, diagnostics []providers.Diagnostic, isDataSource bool, ok bool) {
	content, ok = s.documents.GetDocument(uri)
	if !ok {
		return "", nil, nil, false, false
	}

	version := s.documentVersion[uri]
	cache = s.documents.ParseDocument(uri, version)
	s.syncLiveProcedures()
	epoch := s.inputsEpoch.Load()
	idxVer := s.workspaceIndex.Version()
	if cached, hit := s.cachedDiags[uri]; hit && s.diagCacheMatches(uri, cached, content, epoch, idxVer) {
		return content, cache, cached.diagnostics, isDataSourceURI(uri), true
	}
	diagnostics = s.diagnosticsWith(uri, content, cache, s.workspaceInputsFor(uri, cache.Tokens))
	s.storeCachedDiags(uri, content, epoch, s.workspaceIndex.Version(), diagnostics)
	return content, cache, diagnostics, isDataSourceURI(uri), true
}

type cachedDiagSet struct {
	content          string
	inputsEpoch      int64
	indexVersion     int64
	diagOpts         providers.DiagnosticOptions
	endpointPatterns []string
	diagnostics      []providers.Diagnostic
}

func (s *SSLServer) diagCacheMatches(uri string, c cachedDiagSet, content string, epoch, idxVer int64) bool {
	settings := s.settingsFor(uri)
	return c.content == content &&
		c.inputsEpoch == epoch &&
		c.indexVersion == idxVer &&
		slices.Equal(c.endpointPatterns, settings.EndpointPatterns) &&
		reflect.DeepEqual(c.diagOpts, settings.Diagnostics)
}

func (s *SSLServer) storeCachedDiags(uri, content string, epoch, idxVer int64, diagnostics []providers.Diagnostic) {
	if s.cachedDiags == nil {
		s.cachedDiags = make(map[string]cachedDiagSet)
	}
	settings := s.settingsFor(uri)
	opts := settings.Diagnostics
	opts.HungarianPrefixes = slices.Clone(opts.HungarianPrefixes)
	opts.GlobalVariables = slices.Clone(opts.GlobalVariables)
	opts.RuleOverrides = maps.Clone(opts.RuleOverrides)
	s.cachedDiags[uri] = cachedDiagSet{
		content:          content,
		inputsEpoch:      epoch,
		indexVersion:     idxVer,
		diagOpts:         opts,
		endpointPatterns: slices.Clone(settings.EndpointPatterns),
		diagnostics:      diagnostics,
	}
}

// diagnosticsWith evaluates diagnostics for a parsed document against the
// given workspace inputs.
func (s *SSLServer) diagnosticsWith(uri, content string, cache *DocumentCache, inputs workspaceInputs) []providers.Diagnostic {
	settings := s.settingsFor(uri)
	opts := settings.Diagnostics
	opts.IsDataSourceFile = isDataSourceURI(uri)
	opts.IsUnitTestFile = providers.IsUnitTestScript(uriToPath(uri))
	opts.IsEndpointFile = isEndpointFile(uri, content, settings.EndpointPatterns)
	opts.IncludeDeclaredVariables, opts.IncludesResolved = inputs.includeDeclared, inputs.includesResolved
	opts.ClassFileDispatchTargets = inputs.classTargets
	opts.IncludedProcedures = inputs.includedProcs
	opts.ReachedProcedures, opts.WorkspaceCalls = inputs.reached, inputs.calls

	// Data-source documents route through the text path, which owns the
	// SQL-mode handling: plain SQL gets no SSL diagnostics at all
	// (feature.diagnostics_pipeline A10, issue #77), and the hybrid
	// directives-then-SQL shape keeps diagnostics on its header only
	// (issue #104). Publishing continues either way so previously
	// published diagnostics are cleared.
	if opts.IsDataSourceFile {
		return providers.GetDiagnostics(content, opts)
	}
	return providers.GetDiagnosticsFromTokens(cache.Tokens, cache.AST, opts)
}

// toProtocolDiagnostic converts a provider diagnostic into an LSP diagnostic
// using m to translate rune columns into UTF-16 code units.
func toProtocolDiagnostic(m *utf16Mapper, d providers.Diagnostic) protocol.Diagnostic {
	pd := protocol.Diagnostic{
		Range:    m.rng(d.Range),
		Severity: ptrTo(protocol.DiagnosticSeverity(d.Severity)),
		Source:   &d.Source,
		Message:  d.Message,
	}
	if d.Code != "" {
		pd.Code = &protocol.IntegerOrString{Value: d.Code}
	}
	return pd
}

// protocolDiagnostics returns the diagnostics of content as the client gets
// them: the most severe of them up to the configured number, with their
// ranges in UTF-16 units (issue #307).
func (s *SSLServer) protocolDiagnostics(uri, content string, diagnostics []providers.Diagnostic) []protocol.Diagnostic {
	diagnostics = capDiagnostics(slices.Clone(diagnostics), s.settingsFor(uri).MaxNumberOfProblems)
	m := s.mapperFor(uri, content)
	converted := make([]protocol.Diagnostic, 0, len(diagnostics))
	for _, d := range diagnostics {
		converted = append(converted, toProtocolDiagnostic(m, d))
	}
	return converted
}

// validateDocument validates a document and sends diagnostics.
func (s *SSLServer) validateDocument(context *glsp.Context, uri string) {
	content, ok := s.documents.GetDocument(uri)
	if !ok {
		return
	}
	cache := s.documents.ParseDocument(uri, s.documentVersion[uri])
	epoch := s.inputsEpoch.Load()
	inputs := s.workspaceInputsFor(uri, cache.Tokens)
	idxVer := s.workspaceIndex.Version()
	s.checkedInputs[uri] = inputs
	s.checkedEpoch[uri] = epoch
	settings := s.settingsFor(uri)
	if s.folders.ask {
		s.folders.checked[uri] = settings
	}
	diagnostics := s.diagnosticsWith(uri, content, cache, inputs)
	s.storeCachedDiags(uri, content, epoch, idxVer, diagnostics)

	protocolDiags := s.protocolDiagnostics(uri, content, diagnostics)
	s.published[uri] = publishedSet{content: content, diagnostics: protocolDiags}
	context.Notify(protocol.ServerTextDocumentPublishDiagnostics, protocol.PublishDiagnosticsParams{
		URI:         uri,
		Diagnostics: protocolDiags,
	})
}

// publishedSet is what was last published for an open document, and the
// text it was worked out from.
type publishedSet struct {
	content     string
	diagnostics []protocol.Diagnostic
}

// capDiagnostics orders diagnostics most severe first — errors, then
// warnings, info, and hints — and by position within a severity, then
// keeps the first limit. Checks emit in rule order, so capping that order
// could publish 100 warnings and drop the error below them (issue #258).
// A limit of zero or less means no cap.
func capDiagnostics(diags []providers.Diagnostic, limit int) []providers.Diagnostic {
	slices.SortStableFunc(diags, func(a, b providers.Diagnostic) int {
		if c := cmp.Compare(severityRank(a.Severity), severityRank(b.Severity)); c != 0 {
			return c
		}
		if c := cmp.Compare(a.Range.Start.Line, b.Range.Start.Line); c != 0 {
			return c
		}
		return cmp.Compare(a.Range.Start.Character, b.Range.Start.Character)
	})
	if limit > 0 && len(diags) > limit {
		diags = diags[:limit]
	}
	return diags
}

// severityRank orders severities error < warning < info < hint; an
// unknown value sorts last.
func severityRank(s providers.DiagnosticSeverity) int {
	if s >= providers.SeverityError && s <= providers.SeverityHint {
		return int(s)
	}
	return int(providers.SeverityHint) + 1
}

// applyChange applies an incremental change to content.
//
// LSP positions count UTF-16 code units (protocol 3.16 has no other
// encoding), so a character outside the Basic Multilingual Plane occupies
// two columns. The offset arithmetic used to count runes, which put every
// edit after such a character one column late per character and left the
// server's copy of the document permanently out of step with the editor's
// (issue #256).
func applyChange(content string, change protocol.TextDocumentContentChangeEvent) string {
	if change.Range == nil {
		return change.Text
	}

	startOffset := positionOffset(content, int(change.Range.Start.Line), int(change.Range.Start.Character))
	endOffset := positionOffset(content, int(change.Range.End.Line), int(change.Range.End.Character))
	if endOffset < startOffset {
		endOffset = startOffset
	}
	return content[:startOffset] + change.Text + content[endOffset:]
}

// positionOffset converts an LSP position (0-based line, UTF-16 column) to
// a byte offset into content. A line past the end clamps to the end of
// content; a column past the end of its line clamps to the line end (before
// the newline), as the LSP specification directs. A line ends with LF,
// with CR LF, or with CR alone.
func positionOffset(content string, line, character int) int {
	offset := 0
	for i := 0; i < line; i++ {
		nl := strings.IndexAny(content[offset:], "\r\n")
		if nl < 0 {
			return len(content)
		}
		offset += nl + 1
		if content[offset-1] == '\r' && offset < len(content) && content[offset] == '\n' {
			offset++
		}
	}
	units := 0
	for i, r := range content[offset:] {
		if r == '\n' || r == '\r' || units >= character {
			return offset + i
		}
		if r >= 0x10000 {
			units += 2
		} else {
			units++
		}
	}
	return len(content)
}

// ptrTo returns a pointer to the value.
func ptrTo[T any](v T) *T {
	return &v
}
