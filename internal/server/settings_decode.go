package server

import (
	"encoding/json"
	"fmt"
	"reflect"
	"slices"
	"strings"
)

// decodeSettings reads client settings key by key into target, a pointer
// to a settings struct whose leaves are pointers. A key whose value has the
// wrong type stays nil, as if the client had not sent it, and is described
// in the returned list. Decoding the whole object at once let one mistyped
// value discard every other setting.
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
				continue
			}
			if value != nil {
				out[key] = *value
			}
		}
		target.Set(reflect.ValueOf(&out))

	default:
		value := reflect.New(target.Type().Elem())
		if json.Unmarshal(data, value.Interface()) != nil {
			report(settingTypeName(target.Type().Elem()))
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

// dropNegative clears a numeric setting below zero and describes it. The
// formatter repeats these counts as text, and cannot repeat one a negative
// number of times.
func dropNegative(value **int, path string, problems *[]string) {
	if *value != nil && **value < 0 {
		*problems = append(*problems, fmt.Sprintf("%s: expected 0 or more, got %d", path, **value))
		*value = nil
	}
}
