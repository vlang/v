module parser

import v.pref

fn test_anonymous_function_bindings_keep_their_scopes() {
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('uncaptured_outer_bindings.v', 'fn outer(item int) {
	local := 1
	callback := fn () {
		mut values := [1, 2]
		for mut item in values {
			item++
			nested := fn () {
				for item in [3, 4] {
					_ = item
				}
			}
			nested()
		}
		for local in values {
			_ = local
		}
	}
	callback()
}')
	assert p.diagnostics.len == 0, p.diagnostics.str()

	redefinition := 'redefinition of value iteration variable `item`'
	for i, signature in ['fn (item int)', 'fn [item] ()'] {
		start := p.diagnostics.len
		p.parse_text('invalid_loop_binding_${i}.v', 'fn outer(item int) {
		callback := ${signature} {
			for item in [1, 2] {}
		}
	}')
		assert p.diagnostics.len == start + 1, p.diagnostics.str()
		assert p.diagnostics[start].message.contains(redefinition)
	}

	restored := p.diagnostics.len
	p.parse_text('restored_enclosing_bindings.v', 'fn outer(item int) {
	callback := fn () {
		for item in [1, 2] {}
	}
	for item in [3, 4] {}
}')
	assert p.diagnostics.len == restored + 1, p.diagnostics.str()
	assert p.diagnostics[restored].message.contains(redefinition)
	assert p.diagnostics[restored].line == 5

	capture := p.diagnostics.len
	p.parse_text('invalid_nested_capture.v', 'fn outer(item int) {
	callback := fn () {
		nested := fn [item] () {}
	}
}')
	assert p.diagnostics.len == capture + 1, p.diagnostics.str()
	assert p.diagnostics[capture].message == 'undefined ident: `item`'
}
