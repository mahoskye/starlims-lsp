package server

import (
	"reflect"
	"strings"
	"testing"
)

// A setting that takes one of a few words: a word that is not one of them
// is ignored and named, as a value of the wrong type is.

func TestSettings_AWordThatIsNotOneOfTheValuesIsIgnored(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A36]
	log := captureServerLog(t)
	s := NewSSLServer()
	s.applySettings(map[string]any{"ssl": map[string]any{
		"format": map[string]any{
			"indentStyle":         "spaces",
			"indentSize":          2,
			"builtinFunctionCase": "pascalCase",
			"sql": map[string]any{
				"style":          "canonical",
				"keywordCase":    "Upper",
				"identifierCase": "lowercase",
				"maxLineLength":  70,
			},
		},
		"diagnostics": map[string]any{
			"rules": map[string]any{"prefer_exitcase": "eror", "keyword_uppercase": "error", "bare_logical_operator": " Warn "},
		},
	}})

	defaults := DefaultSettings().Formatting
	got := s.settings.Formatting
	if got.IndentStyle != defaults.IndentStyle || got.BuiltinFunctionCase != defaults.BuiltinFunctionCase ||
		got.SQL.Style != defaults.SQL.Style || got.SQL.KeywordCase != defaults.SQL.KeywordCase || got.SQL.IdentifierCase != defaults.SQL.IdentifierCase {
		t.Errorf("a misspelled value was applied: %+v", got)
	}
	// The settings beside them apply.
	if got.IndentSize != 2 || got.SQL.MaxLineLength != 70 {
		t.Errorf("the settings beside the misspelled ones were lost: %+v", got)
	}
	if rules := s.settings.Diagnostics.RuleOverrides; len(rules) != 2 || rules["keyword_uppercase"] != "error" || strings.TrimSpace(rules["bare_logical_operator"]) != "Warn" {
		t.Errorf("rules = %v, want the two entries that name a severity", rules)
	}
	for _, want := range []string{
		`ssl.format.indentStyle: expected "tab" or "space", got "spaces"`,
		`ssl.format.builtinFunctionCase: expected "PascalCase" or "preserve", got "pascalCase"`,
		`ssl.format.sql.style: expected "standard", "canonicalCompact", "expanded" or "compact", got "canonical"`,
		`ssl.format.sql.keywordCase: expected "upper", "lower" or "preserve", got "Upper"`,
		`ssl.format.sql.identifierCase: expected "preserve", "lower" or "upper", got "lowercase"`,
		`ssl.diagnostics.rules.prefer_exitcase: expected "off", "hint", "info", "warn", "warning" or "error", got "eror"`,
	} {
		if !strings.Contains(log.String(), want) {
			t.Errorf("log lacks %q:\n%s", want, log)
		}
	}
	if n := strings.Count(log.String(), "setting ignored"); n != 6 {
		t.Errorf("want 6 settings named, got %d:\n%s", n, log)
	}
}

func TestSettings_AMisspelledValueKeepsTheLastGoodOne(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A36]
	captureServerLog(t)
	s := NewSSLServer()
	apply := func(format map[string]any) {
		s.applySettings(map[string]any{"ssl": map[string]any{"format": format}})
	}
	apply(map[string]any{"indentStyle": "space", "builtinFunctionCase": "preserve", "sql": map[string]any{"keywordCase": "lower"}})
	apply(map[string]any{"indentStyle": "tabs", "builtinFunctionCase": "Pascal", "sql": map[string]any{"keywordCase": "LOWER"}})
	got := s.settings.Formatting
	if got.IndentStyle != "space" || got.BuiltinFunctionCase != "preserve" || got.SQL.KeywordCase != "lower" {
		t.Errorf("a misspelled value replaced the one in force: %+v", got)
	}

	// So does a rule's severity, whatever the case of its name; a rule
	// left out of the new map is no longer overridden.
	rules := func(r map[string]any) {
		s.applySettings(map[string]any{"ssl": map[string]any{"diagnostics": map[string]any{"rules": r}}})
	}
	rules(map[string]any{"unknown_procedure": "ERROR", "keyword_uppercase": "off", "unused_variable": "hint"})
	rules(map[string]any{"Unknown_Procedure": "eror", "keyword_uppercase": "bogus"})
	want := map[string]string{"unknown_procedure": "ERROR", "keyword_uppercase": "off"}
	kept := map[string]string{}
	for name, severity := range s.settings.Diagnostics.RuleOverrides {
		kept[strings.ToLower(name)] = severity
	}
	if !reflect.DeepEqual(kept, want) {
		t.Errorf("rules after misspelled severities: %v, want %v", kept, want)
	}
}

func TestSettings_EveryValueOfAFixedSetIsTaken(t *testing.T) {
	// [spec feature.diagnostics_pipeline/A36]
	// The values docs/configuration/CONFIGURATION.md gives each setting,
	// written out here: read from the server's own table, a value missing
	// there would be missing here too.
	documented := map[string][]string{
		"ssl.format.indentStyle":                  {"tab", "space"},
		"ssl.format.builtinFunctionCase":          {"preserve", "PascalCase"},
		"ssl.format.sql.style":                    {"standard", "canonicalCompact", "expanded", "compact"},
		"ssl.format.sql.keywordCase":              {"upper", "lower", "preserve"},
		"ssl.format.sql.identifierCase":           {"preserve", "lower", "upper"},
		"ssl.diagnostics.rules.keyword_uppercase": {"off", "hint", "info", "warn", "warning", "error", "ERROR", " Off "},
	}
	log := captureServerLog(t)
	for path, values := range documented {
		for _, value := range values {
			// path is ssl.<section>...<name>: build the nested object.
			var tree any = value
			keys := strings.Split(path, ".")
			for i := len(keys) - 1; i >= 0; i-- {
				tree = map[string]any{keys[i]: tree}
			}
			NewSSLServer().applySettings(tree)
			if log.Len() != 0 {
				t.Errorf("%s: the documented value %q was refused: %s", path, value, log)
				log.Reset()
			}
		}
	}
	if len(settingValues) != len(documented)-1 {
		t.Errorf("the server checks %d settings with a fixed set, the test knows %d", len(settingValues), len(documented)-1)
	}
}
