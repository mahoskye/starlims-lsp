package main

import (
	"bytes"
	"encoding/json"
	"errors"
	"os"
	"path/filepath"
	"strings"
	"testing"
)

type failingWriter struct{}

func (failingWriter) Write([]byte) (int, error) {
	return 0, errors.New("broken pipe")
}

func TestCLIContract_ExportSignatures(t *testing.T) {
	var stdout, stderr bytes.Buffer
	code, serve := cliMain([]string{"--export-signatures"}, strings.NewReader(""), &stdout, &stderr)
	if serve || code != exitOK {
		t.Fatalf("cliMain(--export-signatures) = (%d, %v), stderr=%q", code, serve, stderr.String())
	}
	var exported ExportedData
	if err := json.Unmarshal(stdout.Bytes(), &exported); err != nil {
		t.Fatalf("invalid exported JSON: %v", err)
	}
	if len(exported.Functions) < 100 || len(exported.Classes) < 10 || len(exported.Keywords) < 20 || len(exported.Operators) < 5 {
		t.Fatalf("unexpected export counts: funcs=%d classes=%d kw=%d ops=%d",
			len(exported.Functions), len(exported.Classes), len(exported.Keywords), len(exported.Operators))
	}

	// --export-signatures --help prints usage and exits 0.
	stdout.Reset()
	stderr.Reset()
	code, serve = cliMain([]string{"--export-signatures", "--help"}, strings.NewReader(""), &stdout, &stderr)
	if serve || code != exitOK || !strings.Contains(stdout.String(), "Usage:") {
		t.Fatalf("--export-signatures --help = (%d, %v), stdout=%q", code, serve, stdout.String())
	}

	// Unknown trailing flag exits 2 (usage error) with empty stdout.
	stdout.Reset()
	stderr.Reset()
	code, serve = cliMain([]string{"--export-signatures", "--bogus"}, strings.NewReader(""), &stdout, &stderr)
	if serve || code != exitUsage || stdout.Len() != 0 || stderr.Len() == 0 {
		t.Fatalf("--export-signatures --bogus = (%d, %v), stdout=%q stderr=%q", code, serve, stdout.String(), stderr.String())
	}

	// Write failure returns exitFinding (1) without calling os.Exit.
	stderr.Reset()
	code, serve = cliMain([]string{"--export-signatures"}, strings.NewReader(""), failingWriter{}, &stderr)
	if serve || code != exitFinding || stderr.Len() == 0 {
		t.Fatalf("--export-signatures write failure = (%d, %v), stderr=%q", code, serve, stderr.String())
	}
}

func TestCLIContract_FormatBareCRDataSourceAndMultiFileBlankLine(t *testing.T) {
	// Bare-CR SSL data source with `--` comment must be formatted (not misclassified as SQL).
	bareCRDS := ":PARAMETERS nA := 1; -- note\r:DECLARE sX;\rsX:=\"a\";\r:RETURN sX;\r"
	var stdout, stderr bytes.Buffer
	code := formatMain([]string{"--stdin", "--ds"}, strings.NewReader(bareCRDS), &stdout, &stderr)
	if code != exitOK {
		t.Fatalf("format --stdin --ds bare CR failed (%d): %s", code, stderr.String())
	}
	if !strings.Contains(stdout.String(), "sX := \"a\";") {
		t.Fatalf("bare-CR SSL data source with -- comment was left unformatted: %q", stdout.String())
	}

	// Multiple files lacking a trailing newline must still be separated by a blank line.
	dir := t.TempDir()
	f1 := filepath.Join(dir, "a.ds")
	f2 := filepath.Join(dir, "b.ds")
	if err := os.WriteFile(f1, []byte("SELECT 1"), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(f2, []byte("SELECT 2"), 0o644); err != nil {
		t.Fatal(err)
	}
	stdout.Reset()
	stderr.Reset()
	code = formatMain([]string{f1, f2}, strings.NewReader(""), &stdout, &stderr)
	if code != exitOK {
		t.Fatalf("multi-file format failed (%d): %s", code, stderr.String())
	}
	if got := stdout.String(); got != "SELECT 1\n\nSELECT 2" {
		t.Fatalf("multi-file output without trailing newline = %q, want %q", got, "SELECT 1\n\nSELECT 2")
	}

	// Empty first file must not prepend spurious blank lines ahead of second file.
	fEmpty := filepath.Join(dir, "empty.ssl")
	fGood := filepath.Join(dir, "good.ssl")
	if err := os.WriteFile(fEmpty, nil, 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(fGood, []byte("x:=1;\n"), 0o644); err != nil {
		t.Fatal(err)
	}
	stdout.Reset()
	stderr.Reset()
	code = formatMain([]string{fEmpty, fGood}, strings.NewReader(""), &stdout, &stderr)
	if code != exitOK || stdout.String() != "x := 1;\n" {
		t.Fatalf("empty+good multi-file format = (%d, %q), want (0, %q)", code, stdout.String(), "x := 1;\n")
	}

	// Bare-CR document ending in unterminated string must stay untouched (--check exits 0).
	stdout.Reset()
	stderr.Reset()
	code = formatMain([]string{"--check", "--stdin"}, strings.NewReader("x := 1;\rs := \"unterminated"), &stdout, &stderr)
	if code != exitOK {
		t.Fatalf("bare-CR unterminated string --check = %d (%s), want 0", code, stderr.String())
	}

	// Leading BOM + space + BOM stays intact on CLI --format.
	stdout.Reset()
	stderr.Reset()
	code = formatMain([]string{"--stdin"}, strings.NewReader("\ufeff \ufeff:DECLARE x;\nx:=1;\n"), &stdout, &stderr)
	if code != exitOK || !strings.HasPrefix(stdout.String(), "\ufeff \ufeff:DECLARE x;") {
		t.Fatalf("CLI --format dropped second BOM: (%d, %q)", code, stdout.String())
	}

	// Multiple bare-CR SQL data sources must still be separated by a blank line
	// (not fused into a single \r\n line break).
	crDS1 := filepath.Join(dir, "cr1.ds")
	crDS2 := filepath.Join(dir, "cr2.ds")
	if err := os.WriteFile(crDS1, []byte("SELECT 1\r"), 0o644); err != nil {
		t.Fatal(err)
	}
	if err := os.WriteFile(crDS2, []byte("SELECT 2\r"), 0o644); err != nil {
		t.Fatal(err)
	}
	stdout.Reset()
	stderr.Reset()
	code = formatMain([]string{crDS1, crDS2}, strings.NewReader(""), &stdout, &stderr)
	if code != exitOK || stdout.String() != "SELECT 1\r\n\nSELECT 2\r" {
		t.Fatalf("multi-file bare-CR .ds format = (%d, %q), want (0, %q)", code, stdout.String(), "SELECT 1\r\n\nSELECT 2\r")
	}
}
