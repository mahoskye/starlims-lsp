package providers

import (
	"slices"
	"strings"
)

// fixAllCandidate is a preferred fix that source.fixAll may apply.
type fixAllCandidate struct {
	diag  Diagnostic
	edits []TextEdit
	// unchecked is set while nothing has said whether the fix brings an
	// error; besides is an error code it may bring.
	unchecked bool
	besides   string
}

// fixCheck tells whether edits to a document bring an error it does not
// have (feature.code_actions A13). Each answer takes the diagnostics of the
// edited text, so the document's own are collected once, and the fixes of
// source.fixAll are asked about together where that will do.
type fixCheck struct {
	text         string
	lines        []string
	lineStarts   []int
	isDataSource bool

	own       []Diagnostic
	collected bool
	readings  int // how many texts were diagnosed
}

// maxCheckedText is the size from which fixes are offered unchecked.
const maxCheckedText = 512 * 1024

func (c *fixCheck) errorsOf(text string) []Diagnostic {
	c.readings++
	opts := DefaultDiagnosticOptions()
	opts.IsDataSourceFile = c.isDataSource
	return slices.DeleteFunc(GetDiagnostics(text, opts), func(d Diagnostic) bool { return d.Severity != SeverityError })
}

func (c *fixCheck) ownErrors() []Diagnostic {
	if !c.collected {
		c.own, c.collected = c.errorsOf(c.text), true
	}
	return c.own
}

// apply returns the text with edits made; ok is false where they overlap.
func (c *fixCheck) apply(edits []TextEdit) (result string, ok bool) {
	type span struct {
		start, end int
		newText    string
	}
	spans := make([]span, 0, len(edits))
	for _, ed := range edits {
		s := span{posToRuneOffset(ed.Range.Start, c.lineStarts, c.lines), posToRuneOffset(ed.Range.End, c.lineStarts, c.lines), ed.NewText}
		if s.start < 0 || s.end < s.start {
			return "", false
		}
		spans = append(spans, s)
	}
	slices.SortFunc(spans, func(a, b span) int { return a.start - b.start })
	runes := []rune(c.text)
	var b strings.Builder
	at := 0
	for _, s := range spans {
		if s.start < at || s.end > len(runes) {
			return "", false
		}
		b.WriteString(string(runes[at:s.start]))
		b.WriteString(s.newText)
		at = s.end
	}
	b.WriteString(string(runes[at:]))
	return b.String(), true
}

// addsError reports whether the edited text has more errors of some code
// than the document. The code besides is not counted.
func (c *fixCheck) addsError(edits []TextEdit, besides string) bool {
	if len(c.text) > maxCheckedText || len(edits) == 0 {
		return false
	}
	edited, ok := c.apply(edits)
	if !ok {
		return false
	}
	count := map[string]int{}
	for _, d := range c.ownErrors() {
		count[d.Code]++
	}
	for _, d := range c.errorsOf(edited) {
		if count[d.Code]--; count[d.Code] < 0 && (besides == "" || d.Code != besides) {
			return true
		}
	}
	return false
}

// newErrorLines returns the lines of the edited text with an error the
// document does not have on that line. Unlike addsError it sees an error
// one fix brings where another takes one of the same code away. ok is false
// where the edits overlap.
func (c *fixCheck) newErrorLines(edits []TextEdit) (lines map[int]bool, ok bool) {
	edited, ok := c.apply(edits)
	if !ok {
		return nil, false
	}
	type key struct {
		code, message string
		line          int
	}
	count := map[key]int{}
	for _, d := range c.ownErrors() {
		count[key{d.Code, d.Message, d.Range.Start.Line}]++
	}
	lines = map[int]bool{}
	for _, d := range c.errorsOf(edited) {
		k := key{d.Code, d.Message, d.Range.Start.Line}
		if count[k]--; count[k] < 0 {
			lines[k.line] = true
		}
	}
	return lines, true
}

// passing returns the candidates that bring no error, in their order. All
// unchecked ones are tried at once. Where that brings errors, those on
// their lines are tried apart from the rest, down to one by one.
func (c *fixCheck) passing(candidates []fixAllCandidate) []fixAllCandidate {
	if len(c.text) > maxCheckedText {
		return candidates
	}
	fails := make([]bool, len(candidates))
	var try func(group []int)
	try = func(group []int) {
		if len(group) == 0 {
			return
		}
		if len(group) == 1 {
			cand := candidates[group[0]]
			fails[group[0]] = c.addsError(cand.edits, cand.besides)
			return
		}
		var edits []TextEdit
		for _, i := range group {
			edits = append(edits, candidates[i].edits...)
		}
		errorLines, ok := c.newErrorLines(edits)
		if ok && len(errorLines) == 0 {
			return
		}
		var suspects, rest []int
		for _, i := range group {
			if errorLines[candidates[i].diag.Range.Start.Line] {
				suspects = append(suspects, i)
			} else {
				rest = append(rest, i)
			}
		}
		switch {
		case len(suspects) == 0:
			try(group[:len(group)/2])
			try(group[len(group)/2:])
		default:
			for _, i := range suspects {
				try([]int{i})
			}
			try(rest)
		}
	}
	var unchecked []int
	for i, cand := range candidates {
		if cand.unchecked {
			unchecked = append(unchecked, i)
		}
	}
	try(unchecked)
	var passed []fixAllCandidate
	for i, cand := range candidates {
		if !fails[i] {
			passed = append(passed, cand)
		}
	}
	return passed
}

// largestSafe returns those of candidates, taken in order, that bring no
// error when applied with the ones taken before them.
func (c *fixCheck) largestSafe(candidates []fixAllCandidate) (safe []fixAllCandidate, edits []TextEdit) {
	var add func(group []fixAllCandidate)
	add = func(group []fixAllCandidate) {
		trial := slices.Clone(edits)
		for _, cand := range group {
			trial = append(trial, cand.edits...)
		}
		if !c.addsError(trial, "") {
			safe, edits = append(safe, group...), trial
			return
		}
		if len(group) > 1 {
			add(group[:len(group)/2])
			add(group[len(group)/2:])
		}
	}
	if len(candidates) > 0 {
		add(candidates)
	}
	return safe, edits
}
