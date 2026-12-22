package server

import (
	"fmt"
	"strings"
	"testing"
	"time"
)

// [spec feature.diagnostics_pipeline] — an open script that calls itself
// through ExecFunction("Cat.Script.Proc") thousands of times is checked in
// time growing with its length: each call site read the file's summary
// again, and 2,400 of them took 6 s a keystroke.
func TestDiagnostics_ManySelfDispatchesStayFast(t *testing.T) {
	s := NewSSLServer()
	wi, dir := newResolverIndex(t)
	s.workspaceIndex = wi
	var b strings.Builder
	b.WriteString(":DECLARE nR;\nnR := DoProc(\"P0\");\n:RETURN nR;\n")
	const n = 800
	for i := range n {
		fmt.Fprintf(&b, ":PROCEDURE P%d;\n:DECLARE nV;\nnV := %d;\n:IF nV > 1000000;\nExecFunction(\"M.Big.P%d\");\nExecFunction(\"M.Big.P%d\");\nExecFunction(\"M.Big.P%d\");\n:ENDIF;\n:RETURN nV;\n:ENDPROC;\n", i, i, (i*7)%n, (i*13)%n, (i*31)%n)
	}
	text := b.String()
	uri := writeAndIndex(t, wi, dir, "Server Scripts/M/Big.srvscr", text)
	openDocument(s, uri, text)
	s.documentVersion[uri]++
	start := time.Now()
	s.computeDiagnostics(uri)
	if took := time.Since(start); took > 2*time.Second {
		t.Errorf("diagnostics took %v", took)
	}
}
