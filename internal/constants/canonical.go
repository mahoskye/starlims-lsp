package constants

import (
	"sort"
	"strings"
)

// Function and class inventory are sourced from the published SSL element
// reference (see the generated_*.go files). The published reference defines
// 330 user-facing functions and 29 user-facing classes.
//
// Function signatures — parameter names, types, required-ness, defaults,
// descriptions, return type — are generated from the same reference
// (GeneratedFunctionSignatures). They used to be hand-curated here, and
// drifted from the reference until hover described a parameter under one
// name while the exceptions beneath it used another (issue #252). The only
// hand-written signature content left is the small, documented set of
// overrides in function_overrides.go.

// SSLFunctionNames contains the canonical developer-facing SSL function
// inventory, sourced from the published ssl-element-reference.json
// (330 functions), sorted without regard to case.
var SSLFunctionNames = canonicalNames(GeneratedFunctionSignatures, func(s FunctionSignature) string { return s.Name })

// SSLClassNames contains the canonical developer-facing SSL class inventory,
// sourced from the published ssl-element-reference.json (29 classes).
var SSLClassNames = canonicalNames(GeneratedClassDetails, func(c ClassDetails) string { return c.Title })

// ReturnsObjectNames are the objects only a built-in method returns
// (12 objects), named as the reference names them.
var ReturnsObjectNames = canonicalNames(GeneratedReturnsObjectDetails, func(r ReturnsObjectDetails) string { return r.Title })

// canonicalNames lists the published names of a generated inventory,
// sorted by their lowercase form.
func canonicalNames[V any](inventory map[string]V, name func(V) string) []string {
	names := make([]string, 0, len(inventory))
	for _, v := range inventory {
		names = append(names, name(v))
	}
	sort.Strings(names)
	sort.SliceStable(names, func(i, j int) bool { return strings.ToLower(names[i]) < strings.ToLower(names[j]) })
	return names
}

// SSLFunctionSignatures contains the canonical function signature inventory:
// the generated reference signatures with functionOverrides applied.
var SSLFunctionSignatures = buildCanonicalFunctionSignatures()

func buildCanonicalFunctionSignatures() map[string]FunctionSignature {
	signatures := make(map[string]FunctionSignature, len(SSLFunctionNames))
	for _, name := range SSLFunctionNames {
		lower := strings.ToLower(name)
		sig, ok := GeneratedFunctionSignatures[lower]
		if !ok {
			sig = FunctionSignature{Name: name}
		}
		if o, ok := functionOverrides[lower]; ok {
			sig = o.apply(sig)
		}
		sig.Name = name
		signatures[lower] = sig
	}
	return signatures
}

// GetFunctionSignature returns the signature for a function name (case-insensitive).
func GetFunctionSignature(name string) (FunctionSignature, bool) {
	sig, ok := SSLFunctionSignatures[strings.ToLower(name)]
	return sig, ok
}

// ConstructorTakes reports whether the reference lists a constructor of
// a built-in class that takes n arguments: the curly form `Class{…}`
// with n of them is one the class has.
func ConstructorTakes(class string, n int) bool {
	for _, k := range GeneratedClassDetails[strings.ToLower(class)].Constructors {
		required := 0
		for _, p := range k.Parameters {
			if p.Required {
				required++
			}
		}
		if required <= n && n <= len(k.Parameters) {
			return true
		}
	}
	return false
}

// CanonicalClassName returns a built-in class's name as the reference
// writes it, whatever the case of name.
func CanonicalClassName(name string) (string, bool) {
	c, ok := GeneratedClassDetails[strings.ToLower(name)]
	return c.Title, ok
}
