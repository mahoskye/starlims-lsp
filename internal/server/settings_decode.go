package server

import (
	"encoding/json"
	"fmt"
	"math"
	"reflect"
	"slices"
	"strconv"
	"strings"
)

// settingValues holds the values of each setting that takes one of a fixed
// set of words, by the setting's path. The formatter compares against these
// words exactly, so a word that is not one of them used to pick a behaviour
// without saying so: "spaces" indented with tabs, "pascalCase" left the
// casing alone.
var settingValues = map[string][]string{
	"ssl.format.indentStyle":         {"tab", "space"},
	"ssl.format.builtinFunctionCase": {"PascalCase", "preserve"},
	// "compact" is the retired name of canonicalCompact, still taken.
	"ssl.format.sql.style":          {"standard", "canonicalCompact", "expanded", "compact"},
	"ssl.format.sql.keywordCase":    {"upper", "lower", "preserve"},
	"ssl.format.sql.identifierCase": {"preserve", "lower", "upper"},
}

// ruleSeverities are the values of an entry of ssl.diagnostics.rules, read
// without regard to case or the space around them, as the diagnostics read
// them (providers.normalizeRuleOverrides, which drops any other word).
var ruleSeverities = []string{"off", "hint", "info", "warn", "warning", "error"}

// keepSeverity stands in the decoded rules for an entry whose value was
// refused: the rule keeps the severity it had (keptSeverities). Any reader
// that does not resolve it drops it, as it drops any word that is not a
// severity.
const keepSeverity = "\x00keep"

// keptSeverities resolves keepSeverity in rules from the overrides in
// force before them, by the rule's name in any case: a rule whose value
// was refused keeps the last value taken, or none (feature.
// diagnostics_pipeline A36).
func keptSeverities(previous, rules map[string]string) map[string]string {
	out := make(map[string]string, len(rules))
	for key, value := range rules {
		if value != keepSeverity {
			out[key] = value
			continue
		}
		for old, severity := range previous {
			if strings.EqualFold(strings.TrimSpace(old), strings.TrimSpace(key)) {
				out[key] = severity
			}
		}
	}
	return out
}

// oneOf names a fixed set of values for the person who wrote the setting:
// "a", "b" or "c".
func oneOf(values []string) string {
	quoted := make([]string, len(values))
	for i, v := range values {
		quoted[i] = strconv.Quote(v)
	}
	if len(quoted) < 2 {
		return strings.Join(quoted, "")
	}
	return strings.Join(quoted[:len(quoted)-1], ", ") + " or " + quoted[len(quoted)-1]
}

// decodeSettings reads client settings key by key into target, a pointer
// to a settings struct whose leaves are pointers. A key whose value has the
// wrong type, or is not one of the words its setting takes, stays nil, as
// if the client had not sent it, and is described in the returned list.
// Decoding the whole object at once let one mistyped value discard every
// other setting.
func decodeSettings(data []byte, target any) []string {
	var problems []string
	decodeSettingsInto(data, reflect.ValueOf(target).Elem(), "", &problems)
	return problems
}

func decodeSettingsInto(data json.RawMessage, target reflect.Value, path string, problems *[]string) {
	if string(data) == "null" {
		return
	}
	report := func(want string) {
		name := path
		if name == "" {
			name = "settings"
		}
		*problems = append(*problems, fmt.Sprintf("%s: expected %s, got %s", name, want, shortJSON(data)))
	}

	switch {
	case target.Kind() == reflect.Pointer && target.Type().Elem().Kind() == reflect.Struct:
		section := reflect.New(target.Type().Elem())
		decodeSettingsInto(data, section.Elem(), path, problems)
		target.Set(section)

	case target.Kind() == reflect.Struct:
		var members map[string]json.RawMessage
		if json.Unmarshal(data, &members) != nil {
			report("an object")
			return
		}
		for i := range target.NumField() {
			name := target.Type().Field(i).Tag.Get("json")
			raw, ok := memberFold(members, name)
			if !ok {
				continue
			}
			decodeSettingsInto(raw, target.Field(i), strings.TrimPrefix(path+"."+name, "."), problems)
		}

	case target.Type() == reflect.TypeFor[*map[string]string]():
		// ssl.diagnostics.rules: one bad entry leaves the others in force.
		var members map[string]json.RawMessage
		if json.Unmarshal(data, &members) != nil {
			report("an object")
			return
		}
		out := make(map[string]string, len(members))
		for _, key := range sortedKeys(members) {
			var value *string
			if json.Unmarshal(members[key], &value) != nil {
				*problems = append(*problems, fmt.Sprintf("%s.%s: expected a string, got %s", path, key, shortJSON(members[key])))
				out[key] = keepSeverity
				continue
			}
			if value == nil {
				continue
			}
			if !slices.Contains(ruleSeverities, strings.ToLower(strings.TrimSpace(*value))) {
				*problems = append(*problems, fmt.Sprintf("%s.%s: expected %s, got %s", path, key, oneOf(ruleSeverities), shortJSON(members[key])))
				out[key] = keepSeverity
				continue
			}
			out[key] = *value
		}
		target.Set(reflect.ValueOf(&out))

	default:
		value := reflect.New(target.Type().Elem())
		if json.Unmarshal(data, value.Interface()) != nil {
			report(settingTypeName(target.Type().Elem()))
			return
		}
		if values, fixed := settingValues[path]; fixed && !slices.Contains(values, value.Elem().String()) {
			report(oneOf(values))
			return
		}
		target.Set(value)
	}
}

// memberFold finds a member by name, falling back to a case-insensitive
// match as encoding/json does.
func memberFold(members map[string]json.RawMessage, name string) (json.RawMessage, bool) {
	if raw, ok := members[name]; ok {
		return raw, true
	}
	for _, key := range sortedKeys(members) {
		if strings.EqualFold(key, name) {
			return members[key], true
		}
	}
	return nil, false
}

func sortedKeys(members map[string]json.RawMessage) []string {
	keys := make([]string, 0, len(members))
	for key := range members {
		keys = append(keys, key)
	}
	slices.Sort(keys)
	return keys
}

// settingTypeName names a setting's type for the person who wrote it.
func settingTypeName(t reflect.Type) string {
	switch t.Kind() {
	case reflect.Bool:
		return "true or false"
	case reflect.Int:
		return "a whole number"
	case reflect.Slice:
		return "a list of strings"
	default:
		return "a string"
	}
}

// shortJSON is a value as the client sent it, cut to a readable length.
func shortJSON(data json.RawMessage) string {
	const limit = 60
	runes := []rune(string(data))
	if len(runes) > limit {
		return string(runes[:limit]) + "..."
	}
	return string(runes)
}

// dropOutside clears a count outside the range CONFIGURATION.md gives its
// setting, from low to high, and describes it. The formatter repeats these
// counts as text and cannot repeat one a negative number of times, an
// indent of 0 spaces flattened every block, and one of 1000 was taken.
func dropOutside(value **int, path string, low, high int, problems *[]string) {
	if *value == nil || (**value >= low && **value <= high) {
		return
	}
	expected := fmt.Sprintf("%d to %d", low, high)
	if high == noLimit {
		expected = fmt.Sprintf("%d or more", low)
	}
	*problems = append(*problems, fmt.Sprintf("%s: expected %s, got %d", path, expected, **value))
	*value = nil
}

// noLimit is the high end of a count CONFIGURATION.md gives no upper bound.
const noLimit = math.MaxInt
