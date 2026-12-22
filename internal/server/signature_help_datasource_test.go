package server

import (
	"strings"
	"testing"

	protocol "github.com/tliron/glsp/protocol_3_16"
)

// The SQL of a SQL data source is not SSL. `Left(NAME, 2)` there is the
// database's function, and the server answered with SSL's `Left`, whose
// parameters are not the database's. In the header, a default is SSL and
// is answered as before; so is an SSL data source.
// [spec feature.signature_help/A16]
func TestSignatureHelp_NotInTheSQLOfADataSource(t *testing.T) {
	ask := func(uri, text, after string) *protocol.SignatureHelp {
		t.Helper()
		s := NewSSLServer()
		s.documents.SetDocument(uri, text, 1)
		s.documentVersion[uri] = 1
		at := strings.Index(text, after)
		if at < 0 {
			t.Fatalf("%q not in the text", after)
		}
		help, err := s.handleSignatureHelp(nil, &protocol.SignatureHelpParams{TextDocumentPositionParams: protocol.TextDocumentPositionParams{
			TextDocument: protocol.TextDocumentIdentifier{URI: uri},
			Position:     positionAt(text, at+len(after)),
		}})
		if err != nil {
			t.Fatal(err)
		}
		return help
	}
	sql := ":PARAMETERS sCode := Left(\"ABC\", 2);\nSELECT Left(NAME, 2), Upper(CODE)\nFROM ORDERS\nWHERE CODE = @sCode\n"
	if help := ask("file:///ws/Orders.ds", sql, "SELECT Left(NAME, "); help != nil {
		t.Errorf("in the SQL: %q, want no answer", help.Signatures[0].Label)
	}
	if help := ask("file:///ws/Orders.ds", sql, "Upper("); help != nil {
		t.Errorf("in the SQL, second call: %q, want no answer", help.Signatures[0].Label)
	}
	if help := ask("file:///ws/Orders.ds", sql, "sCode := Left(\"ABC\", "); help == nil || !strings.HasPrefix(help.Signatures[0].Label, "Left(") {
		t.Errorf("in a default of the header: %v, want SSL's Left", help)
	}
	ssl := ":PARAMETERS sCode;\n:RETURN SQLExecute(\"select NAME from ORDERS where CODE = ?sCode?\") + Left(sCode, 2);\n"
	if help := ask("file:///ws/Rows.ds", ssl, "Left(sCode, "); help == nil || !strings.HasPrefix(help.Signatures[0].Label, "Left(") {
		t.Errorf("in an SSL data source: %v, want SSL's Left", help)
	}
	if help := ask("file:///ws/Orders.ssl", "x := Left(NAME, 2);\n", "Left(NAME, "); help == nil {
		t.Error("in a script: no answer")
	}
}
