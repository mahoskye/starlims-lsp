package main

import (
	"bytes"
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
