package server

import (
	"bytes"
	"encoding/json"
	"strings"

	"github.com/tliron/glsp"
)

// Inside the server a file has one address, the canonical one (uri.go). A
// client has its own: it may leave a parenthesis unescaped or write its
// escapes in lower case, and it knows its open documents by the address it
// opened them with. An answer that names such a document in the server's
// spelling names, to that client, a file it does not hold: the problems are
// listed under a second entry, and an edit goes to a document it has to
// open first.
//
// So the server remembers how the client spelled each document it opened,
// and every answer and notification is put into that spelling here, where
// it leaves the server. No handler takes care of it, and none can forget
// to. A file the client never opened has no spelling but the server's.

// rememberSpelling records the address the client opened a document with,
// when it is not the canonical one.
func (s *SSLServer) rememberSpelling(canonical, asSent string) {
	if asSent == canonical {
		delete(s.clientURIs, canonical)
		return
	}
	if s.clientURIs == nil {
		s.clientURIs = make(map[string]string)
	}
	s.clientURIs[canonical] = asSent
}

// inClientSpelling returns v, an answer or the params of a notification on
// its way out, with every address of an open document as the client spells
// it. With no document opened under another spelling, and for an answer
// that names none, v is returned as it is.
func (s *SSLServer) inClientSpelling(v any) any {
	if len(s.clientURIs) == 0 || v == nil {
		return v
	}
	data, err := json.Marshal(v)
	if err != nil {
		return v
	}
	named := false
	for canonical := range s.clientURIs {
		if bytes.Contains(data, []byte(canonical)) {
			named = true
			break
		}
	}
	if !named {
		return v
	}
	// The answer is rewritten as the JSON it is sent as: the handlers
	// return many types, and an address can stand in any of them.
	decoder := json.NewDecoder(bytes.NewReader(data))
	decoder.UseNumber()
	var tree any
	if decoder.Decode(&tree) != nil {
		return v
	}
	out, err := json.Marshal(s.respell(tree))
	if err != nil {
		return v
	}
	return json.RawMessage(out)
}

// respell rewrites the addresses in a decoded JSON value: a string that is
// one, and a member name that is one (the keys of a WorkspaceEdit's
// changes). The text of an edit is code, and is never an address.
func (s *SSLServer) respell(v any) any {
	switch v := v.(type) {
	case string:
		return s.spellAddress(v)
	case []any:
		for i := range v {
			v[i] = s.respell(v[i])
		}
		return v
	case map[string]any:
		out := make(map[string]any, len(v))
		for name, member := range v {
			if name != "newText" {
				member = s.respell(member)
			}
			out[s.spellAddress(name)] = member
		}
		return out
	}
	return v
}

// spellAddress returns str in the client's spelling when it is the
// canonical address of an open document, or one of the call graph's ids
// built from it: the address and `#name` (procedureID), with `unresolved:`
// before it for a procedure the file lacks. A canonical address holds no
// `#`, so the first one ends it. Any other string is returned as it is.
func (s *SSLServer) spellAddress(str string) string {
	rest, unresolved := strings.CutPrefix(str, unresolvedIDPrefix)
	address, name, isID := strings.Cut(rest, "#")
	own, ok := s.clientURIs[address]
	if !ok || (unresolved && !isID) {
		return str
	}
	if isID {
		own += "#" + name
	}
	if unresolved {
		own = unresolvedIDPrefix + own
	}
	return own
}

// notifyInClientSpelling wraps a notify function so that what it sends is
// in the client's spelling.
func (s *SSLServer) notifyInClientSpelling(notify glsp.NotifyFunc) glsp.NotifyFunc {
	if notify == nil {
		return nil
	}
	return func(method string, params any) {
		notify(method, s.inClientSpelling(params))
	}
}
