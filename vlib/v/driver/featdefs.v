module driver

import os
import v.pref

const featdef_directive_prefix = '$featdef'

// collect_featdef_declarations scans the program sources for `$featdef`
// directives before parallel parsing, so declared and derived features are
// visible consistently to every file without shared mutable state during parse.
fn collect_featdef_declarations(files []string, mut prefs &pref.Preferences) {
	if prefs.featdefs.len == 0 {
		prefs.featdefs = map[string]string{}
	}
	if prefs.featdef_values.len == 0 {
		prefs.featdef_values = map[string]bool{}
	}
	for file in files {
		content := os.read_file(file) or { continue }
		for raw_line in content.split('\n') {
			line := raw_line.trim_space()
			if !line.starts_with(featdef_directive_prefix) {
				continue
			}
			parse_featdef_line(line, mut prefs)
		}
	}
}

fn parse_featdef_line(line string, mut prefs &pref.Preferences) {
	mut rest := line[featdef_directive_prefix.len..].trim_space()
	if rest.ends_with(';') {
		rest = rest[..rest.len - 1].trim_space()
	}
	if rest.len == 0 {
		return
	}
	mut idx := 0
	for idx < rest.len && (rest[idx].is_letter() || rest[idx].is_digit() || rest[idx] == `_`) {
		idx++
	}
	if idx == 0 {
		return
	}
	name := rest[..idx]
	rest = rest[idx..].trim_space()
	if name in prefs.featdefs {
		return
	}
	if rest.starts_with('=') {
		expr := rest[1..].trim_space()
		if expr.len == 0 {
			return
		}
		prefs.featdefs[name] = expr
		prefs.featdef_values[name] = pref.eval_feature_condition(prefs, expr)
	} else {
		prefs.featdefs[name] = ''
		prefs.featdef_values[name] = name in prefs.user_defines
	}
	if prefs.featdef_values[name] && name !in prefs.user_defines {
		prefs.user_defines << name
	}
	prefs.compile_values[name] = prefs.featdef_values[name].str()
}
