package main

import (
	"bytes"
	"fmt"
	"os"
	"path/filepath"
	"runtime"
	"strings"
	"testing"
)

// The formatter works on UTF-8 text. Anything else would be written back
// with U+FFFD where the author's bytes were.
// [spec feature.cli_contract/A17]
func TestFormatRefusesTextThatIsNotUTF8(t *testing.T) {
	inputs := map[string]string{
		"windows-1252": "s := \"caf\xe9\";\nx:=1;\n",
		"utf-16":       "\xff\xfex\x00:\x00=\x001\x00;\x00",
		"utf-16 ascii": "x\x00:\x00=\x001\x00;\x00",
	}
	for name, content := range inputs {
		t.Run(name, func(t *testing.T) {
			dir := t.TempDir()
			bad, good := filepath.Join(dir, "bad.ssl"), filepath.Join(dir, "good.ssl")
			for path, text := range map[string]string{bad: content, good: "x:=1;\n"} {
				if err := os.WriteFile(path, []byte(text), 0o644); err != nil {
					t.Fatal(err)
				}
			}
			for _, mode := range []string{"--write", "--check", ""} {
				args := []string{bad, good}
				if mode != "" {
					args = append([]string{mode}, args...)
				}
				var out, errOut bytes.Buffer
				if code := formatMain(args, strings.NewReader(""), &out, &errOut); code != 1 {
					t.Errorf("mode %q: exit code %d, want 1", mode, code)
				}
				if !strings.Contains(errOut.String(), "UTF-8") || !strings.Contains(errOut.String(), bad) {
					t.Errorf("mode %q: stderr does not explain: %q", mode, errOut.String())
				}
				if strings.Contains(out.String(), "\uFFFD") {
					t.Errorf("mode %q: wrote corrupted text: %q", mode, out.String())
				}
			}
			if got, _ := os.ReadFile(bad); string(got) != content {
				t.Errorf("the file changed: %q", got)
			}
			if got, _ := os.ReadFile(good); string(got) != "x := 1;\n" {
				t.Errorf("the other file was not formatted: %q", got)
			}

			var out, errOut bytes.Buffer
			if code := formatMain([]string{"--stdin"}, strings.NewReader(content), &out, &errOut); code != 1 || out.Len() != 0 {
				t.Errorf("stdin: exit code %d, stdout %q", code, out.String())
			}
		})
	}
}

func TestFormatWriteKeepsModeAndLink(t *testing.T) {
	if runtime.GOOS == "windows" {
		t.Skip("needs Unix permissions and symbolic links")
	}
	dir := t.TempDir()
	real, link := filepath.Join(dir, "real.ssl"), filepath.Join(dir, "link.ssl")
	if err := os.WriteFile(real, []byte("x:=1;\n"), 0o640); err != nil {
		t.Fatal(err)
	}
	if err := os.Symlink(real, link); err != nil {
		t.Fatal(err)
	}
	var out, errOut bytes.Buffer
	if code := formatMain([]string{"--write", link}, strings.NewReader(""), &out, &errOut); code != 0 {
		t.Fatalf("exit code %d: %s", code, errOut.String())
	}
	if got, _ := os.ReadFile(real); string(got) != "x := 1;\n" {
		t.Errorf("target holds %q", got)
	}
	if info, err := os.Lstat(link); err != nil || info.Mode()&os.ModeSymlink == 0 {
		t.Errorf("the link was replaced: %v %v", info, err)
	}
	if info, err := os.Stat(real); err != nil || info.Mode().Perm() != 0o640 {
		t.Errorf("mode changed: %v %v", info, err)
	}
	if entries, _ := os.ReadDir(dir); len(entries) != 2 {
		t.Errorf("a temporary file was left behind: %v", entries)
	}
}

// A read-only script is reported, not replaced.
func TestFormatWriteReadOnlyFile(t *testing.T) {
	if runtime.GOOS == "windows" || os.Geteuid() == 0 {
		t.Skip("needs Unix permissions and an ordinary user")
	}
	path := filepath.Join(t.TempDir(), "a.ssl")
	if err := os.WriteFile(path, []byte("x:=1;\n"), 0o444); err != nil {
		t.Fatal(err)
	}
	var out, errOut bytes.Buffer
	if code := formatMain([]string{"--write", path}, strings.NewReader(""), &out, &errOut); code != 1 {
		t.Errorf("exit code %d, want 1", code)
	}
	if got, _ := os.ReadFile(path); string(got) != "x:=1;\n" {
		t.Errorf("the file changed: %q", got)
	}
}

// A UTF-8 byte-order mark is an encoding marker, not text. A file that
// starts with one is checked and formatted as the same file without it,
// and the mark is written back.
// [spec feature.cli_contract/A20]
func TestByteOrderMarkChangesNoAnswer(t *testing.T) {
	mark := string(rune(0xFEFF))
	dir := t.TempDir()

	// --validate: a correct data source, in each documented order.
	for name, text := range map[string]string{
		"parameters.ds": ":PARAMETERS sDay := \"\";\nSELECT sample_id\nFROM samples\nWHERE due = @sDay\n",
		"header.ds":     "/* Samples due on a day */\n:PARAMETERS sDay := \"\";\nSELECT sample_id\nFROM samples\nWHERE due = @sDay\n",
		"plain.ds":      "SELECT sample_id\nFROM samples\n",
		"script.ssl":    ":PROCEDURE Demo;\n\t:RETURN 1;\n:ENDPROC;\n",
		"wrong.ssl":     ":PROCEDURE Demo;\n\t:RETURN 1 and 2;\n:ENDPROC;\n",
		// Findings on the line the mark is on keep their columns.
		"wrong.ds": ":PARAMETERS nLab := 1, sDay;\nSELECT a FROM t WHERE l = @nLab AND d = @sDay AND x = @nOther\n",
	} {
		plain := runValidateCLI(t, "", writeFile(t, dir, "plain/"+name, text))
		marked := runValidateCLI(t, "", writeFile(t, dir, "marked/"+name, mark+text))
		if marked.code != plain.code {
			t.Errorf("--validate %s: exit %d with the mark, %d without", name, marked.code, plain.code)
		}
		a, b := decodeResults(t, plain.stdout)[0], decodeResults(t, marked.stdout)[0]
		if got, want := fmt.Sprint(b["diagnostics"]), fmt.Sprint(a["diagnostics"]); got != want {
			t.Errorf("--validate %s: with the mark\n%s\nwithout\n%s", name, got, want)
		}
	}

	// --format: the same layout after the mark, and a formatted file passes --check.
	for name, text := range map[string]string{
		"formatted.ssl":   ":PROCEDURE Demo;\n\t:RETURN 1;\n:ENDPROC;\n",
		"unformatted.ssl": "/* A note;\n:PROCEDURE Demo;\n:DECLARE a;\na:=1;\n:RETURN a;\n:ENDPROC;\n:PROCEDURE Other;\n:ENDPROC;\n",
		"one-line.ssl":    "x:=1;",
		"query.ds":        ":PARAMETERS sDay := \"\";\nSELECT sample_id\nFROM samples\nWHERE due = @sDay\n",
	} {
		plainPath, markedPath := writeFile(t, dir, "fplain/"+name, text), writeFile(t, dir, "fmarked/"+name, mark+text)
		plain, marked := runFormatCLI(t, "", plainPath), runFormatCLI(t, "", markedPath)
		if marked.stdout != mark+plain.stdout {
			t.Errorf("--format %s: with the mark %q, want the mark and %q", name, marked.stdout, plain.stdout)
		}
		if a, b := runFormatCLI(t, "", "--check", plainPath).code, runFormatCLI(t, "", "--check", markedPath).code; a != b {
			t.Errorf("--format --check %s: exit %d with the mark, %d without", name, b, a)
		}
	}
}
