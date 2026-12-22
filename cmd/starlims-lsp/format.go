package main

import (
	"bytes"
	"errors"
	"fmt"
	"io"
	"io/fs"
	"os"
	"path/filepath"
	"strconv"
	"strings"
	"unicode/utf8"

	"starlims-lsp/internal/providers"
)

// formatCLIOptions holds the flags of the --format mode (issue #100).
type formatCLIOptions struct {
	stdin bool
	write bool
	check bool
	ds    bool // --ds: treat every input as a data source
	fmt   providers.FormattingOptions
	files []string
}

// formatMain runs one --format invocation against the given streams and
// returns the process exit code (feature.cli_contract): 0 success, 1 an
// I/O failure or --check finding a file to change, 2 a usage error.
func formatMain(args []string, stdin io.Reader, stdout, stderr io.Writer) int {
	opts, err := parseFormatArgs(args)
	if errors.Is(err, errHelp) {
		printFormatHelp(stdout)
		return exitOK
	}
	if err != nil {
		fmt.Fprintf(stderr, "Error: %v\n", err)
		fmt.Fprintln(stderr, "Run 'starlims-lsp --format --help' for usage")
		return exitUsage
	}

	if opts.stdin {
		content, err := io.ReadAll(stdin)
		if err != nil {
			fmt.Fprintf(stderr, "Error reading stdin: %v\n", err)
			return exitFinding
		}
		if err := checkTextEncoding(content); err != nil {
			fmt.Fprintf(stderr, "Error reading stdin: %v\n", err)
			return exitFinding
		}
		formatted := formatContent(string(content), opts.fmt, opts.ds)
		if opts.check {
			if formatted != string(content) {
				fmt.Fprintln(stderr, "<stdin> is not formatted")
				return exitFinding
			}
			return exitOK
		}
		if _, err := io.WriteString(stdout, formatted); err != nil {
			fmt.Fprintf(stderr, "Error writing output: %v\n", err)
			return exitFinding
		}
		return exitOK
	}

	hasErrors := false
	needsFormat := []string{}
	wroteAny := false
	prevEndedNewline := true
	for _, filePath := range opts.files {
		content, err := os.ReadFile(filePath)
		if err == nil {
			err = checkTextEncoding(content)
		}
		if err != nil {
			fmt.Fprintf(stderr, "Error reading %s: %v\n", filePath, err)
			hasErrors = true
			continue
		}
		formatted := formatContent(string(content), opts.fmt, opts.ds || isDataSourcePath(filePath))

		switch {
		case opts.check:
			if formatted != string(content) {
				needsFormat = append(needsFormat, filePath)
			}
		case opts.write:
			if formatted != string(content) {
				if err := replaceFile(filePath, []byte(formatted)); err != nil {
					fmt.Fprintf(stderr, "Error writing %s: %v\n", filePath, err)
					hasErrors = true
					continue
				}
				fmt.Fprintf(stderr, "formatted %s\n", filePath)
			}
		default:
			var err error
			if wroteAny && len(formatted) > 0 {
				if prevEndedNewline {
					_, err = fmt.Fprintln(stdout)
				} else {
					_, err = io.WriteString(stdout, "\n\n")
				}
			}
			if len(opts.files) > 1 {
				fmt.Fprintf(stderr, "==> %s <==\n", filePath)
			}
			if err == nil {
				_, err = io.WriteString(stdout, formatted)
			}
			if err != nil {
				fmt.Fprintf(stderr, "Error writing output: %v\n", err)
				return exitFinding
			}
			if len(formatted) > 0 {
				wroteAny = true
				prevEndedNewline = strings.HasSuffix(formatted, "\n")
			}
		}
	}

	if opts.check && len(needsFormat) > 0 {
		for _, f := range needsFormat {
			fmt.Fprintf(stderr, "%s is not formatted\n", f)
		}
		return exitFinding
	}
	if hasErrors {
		return exitFinding
	}
	return exitOK
}

// checkTextEncoding refuses input the formatter would corrupt. It works on
// UTF-8 text: a byte that is not UTF-8 comes out as U+FFFD, which loses the
// original for good, and UTF-16 has a NUL beside every ASCII character.
func checkTextEncoding(content []byte) error {
	if bytes.IndexByte(content, 0) >= 0 {
		return errors.New("not formatted: the text holds NUL bytes (UTF-16?); convert it to UTF-8 first")
	}
	if !utf8.Valid(content) {
		return errors.New("not formatted: the text is not valid UTF-8; convert it to UTF-8 first")
	}
	return nil
}

// replaceFile gives the file at path new content, all of it or none: the
// content goes to a temporary file beside it, which then takes its place. A
// full disk used to leave the script cut off where the write stopped.
func replaceFile(path string, content []byte) error {
	// Replace what a symbolic link points to, not the link.
	target, err := filepath.EvalSymlinks(path)
	if err != nil {
		return err
	}
	// Renaming over a file needs no permission on the file itself, so ask
	// for it: a read-only script must stay as it is.
	existing, err := os.OpenFile(target, os.O_WRONLY, 0)
	if err != nil {
		return err
	}
	info, err := existing.Stat()
	existing.Close()
	if err != nil {
		return err
	}

	tmp, err := os.CreateTemp(filepath.Dir(target), ".starlims-lsp-*.tmp")
	if errors.Is(err, fs.ErrPermission) {
		// The file may be changed but the folder may not: write in place.
		return os.WriteFile(target, content, info.Mode().Perm())
	}
	if err != nil {
		return err
	}
	defer os.Remove(tmp.Name()) // fails harmlessly once renamed
	_, err = tmp.Write(content)
	if err == nil {
		err = tmp.Chmod(info.Mode().Perm())
	}
	if closeErr := tmp.Close(); err == nil {
		err = closeErr
	}
	if err != nil {
		return err
	}
	return os.Rename(tmp.Name(), target)
}

// parseFormatArgs parses --format's flags and file arguments.
func parseFormatArgs(args []string) (formatCLIOptions, error) {
	opts := formatCLIOptions{fmt: providers.DefaultFormattingOptions()}

	i := 0
	next := func(flag string) (string, error) {
		i++
		if i >= len(args) {
			return "", fmt.Errorf("%s requires a value", flag)
		}
		return args[i], nil
	}

	for ; i < len(args); i++ {
		arg := args[i]
		if arg == "--" {
			// End of flags: everything after is a file path, even a
			// dash-prefixed one (feature.cli_contract).
			opts.files = append(opts.files, args[i+1:]...)
			break
		}
		switch arg {
		case "--help", "-h":
			return opts, errHelp
		case "--stdin":
			opts.stdin = true
		case "--write", "-w":
			opts.write = true
		case "--check":
			opts.check = true
		case "--ds":
			opts.ds = true
		case "--indent-style":
			v, err := next(arg)
			if err != nil {
				return opts, err
			}
			if v != "tab" && v != "space" {
				return opts, fmt.Errorf("--indent-style must be 'tab' or 'space'")
			}
			opts.fmt.IndentStyle = v
		case "--indent-size":
			v, err := next(arg)
			if err != nil {
				return opts, err
			}
			n, err := strconv.Atoi(v)
			if err != nil || n < 1 || n > 8 {
				return opts, fmt.Errorf("--indent-size must be an integer from 1 to 8")
			}
			opts.fmt.IndentSize = n
		case "--max-line-length":
			v, err := next(arg)
			if err != nil {
				return opts, err
			}
			n, err := strconv.Atoi(v)
			if err != nil || n < 0 || n > 200 {
				return opts, fmt.Errorf("--max-line-length must be an integer from 0 to 200 (0 disables wrapping)")
			}
			opts.fmt.MaxLineLength = n
		case "--no-sql":
			opts.fmt.SQL.Enabled = false
		case "--detect-sql-strings":
			opts.fmt.SQL.DetectSQLStrings = true
		default:
			if isFlagLike(arg) {
				return opts, fmt.Errorf("unknown flag %q", arg)
			}
			opts.files = append(opts.files, arg)
		}
	}

	if opts.write && opts.check {
		return opts, fmt.Errorf("--write and --check cannot be combined")
	}
	if opts.stdin && opts.write {
		return opts, fmt.Errorf("--stdin cannot be combined with --write")
	}
	if opts.stdin && len(opts.files) > 0 {
		return opts, fmt.Errorf("--stdin cannot be combined with file arguments")
	}
	if !opts.stdin && len(opts.files) == 0 {
		return opts, fmt.Errorf("no input files specified")
	}
	return opts, nil
}

func printFormatHelp(w io.Writer) {
	fmt.Fprintln(w, "starlims-lsp --format - Format SSL source code")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Usage:")
	fmt.Fprintln(w, "  starlims-lsp --format [flags] <file.ssl> [file2.ssl ...]")
	fmt.Fprintln(w, "  starlims-lsp --format [flags] --stdin")
	fmt.Fprintln(w, "  cat script.ssl | starlims-lsp --format --stdin")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Modes:")
	fmt.Fprintln(w, "  (default)   Write formatted output to stdout")
	fmt.Fprintln(w, "  --write     Rewrite files in place (reports changed files on stderr)")
	fmt.Fprintln(w, "  --check     Write nothing; exit 1 listing files that need formatting")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Flags:")
	fmt.Fprintln(w, "  --stdin                Read from stdin instead of files")
	fmt.Fprintln(w, "  --indent-style <v>     'tab' (default) or 'space'")
	fmt.Fprintln(w, "  --indent-size <n>      Spaces per level in space mode; tab width for line accounting (default 4)")
	fmt.Fprintln(w, "  --max-line-length <n>  Wrap limit in columns; 0 disables (default 90)")
	fmt.Fprintln(w, "  --no-sql               Disable embedded SQL formatting")
	fmt.Fprintln(w, "  --detect-sql-strings   Also format SQL in a string no SQL function takes")
	fmt.Fprintln(w, "  --ds                   Treat input as a data source (implied for .ds/.ds.txt files)")
	fmt.Fprintln(w, "  --help                 Print this help message")
	fmt.Fprintln(w, "  --                     End of flags: every later argument is a file path")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Any other argument starting with '-' is rejected as an unknown flag.")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Exit codes:")
	fmt.Fprintln(w, "  0 - Success (with --check: every input is already formatted)")
	fmt.Fprintln(w, "  1 - An input could not be read (or is not UTF-8) or written, the output could not")
	fmt.Fprintln(w, "      be written, or --check found one to change")
	fmt.Fprintln(w, "  2 - Usage error (unknown flag, bad value, conflicting modes, no inputs)")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Data sources (.ds/.ds.txt files, or any input under --ds) whose content")
	fmt.Fprintln(w, "is SQL-mode (plain SQL, or builder directives followed by SQL) pass")
	fmt.Fprintln(w, "through unchanged. Other inputs are always formatted as SSL.")
	fmt.Fprintln(w)
	fmt.Fprintln(w, "Examples:")
	fmt.Fprintln(w, "  starlims-lsp --format --write *.ssl")
	fmt.Fprintln(w, "  starlims-lsp --format --check *.ssl        # CI gate")
	fmt.Fprintln(w, "  starlims-lsp --format --indent-style space --stdin < script.ssl")
}

func formatContent(content string, opts providers.FormattingOptions, dataSource bool) string {
	// A data source (a .ds/.ds.txt path, or --ds) whose content classifies
	// as SQL-mode (plain SQL, or builder directives followed by SQL) passes
	// through unchanged — the SSL formatter would corrupt it (issues
	// #84/#104). The classifier defaults marker-free content to SQL (D15),
	// so it must only ever see known data sources: an ordinary script with
	// no colon keyword and no `:=` is still SSL (issue #255).
	// A byte-order mark is no part of what is classified (issue #255).
	// Normalize bare CR before SQL-mode classification so `--` comments in
	// bare-CR SSL data sources do not run to EOF (feature.cli_contract A21).
	if dataSource && providers.IsSQLModeDataSource(providers.LineEndsAsLF(strings.TrimPrefix(content, "\uFEFF"))) {
		return content
	}

	// A line that ends with CR alone is a line, and the output has LF
	// there. Inside a string or a :REGION body the CR is part of a value
	// and stays (feature.formatting A10). If the document ends in an
	// unterminated string, leave the original text untouched (feature.cli_contract A21).
	normalized := providers.KeepValueLineEnds(content)
	if providers.HasUnterminatedString(normalized) {
		return content
	}
	opts.DataSource = dataSource
	edits := providers.FormatDocument(normalized, opts)
	if len(edits) > 0 {
		return edits[0].NewText
	}
	return normalized
}
