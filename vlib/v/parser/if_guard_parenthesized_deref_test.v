module parser

import os
import v.pref

fn test_if_guard_accepts_parenthesized_optional_dereferences() {
	path := os.join_path(os.vtmp_dir(), 'if_guard_parenthesized_deref_${os.getpid()}.v')
	defer { os.rm(path) or {} }
	for expr in ['*value', '(*value)', '(((*value)))', '(*holder.get())'] {
		os.write_file(path, 'fn main() { if item := ${expr} { _ = item } }\n')!
		mut p := Parser.new(pref.new_preferences())
		p.parse_file(path)
		assert p.diagnostics.len == 0, '${expr}: ${p.diagnostics}'
	}
}

fn test_if_guard_rejects_other_parenthesized_expression_shapes() {
	mut cases := []string{cap: 5}
	for expr in ['(values[0])', '(maybe())', '(value)', '(!value)', '(&value)'] {
		cases << 'fn check_${cases.len}() { if item := ${expr} { _ = item } }\n'
	}
	mut p := Parser.new(pref.new_preferences())
	p.parse_text('if_guard_parenthesized_invalid.v', cases.join(''))
	message := 'if guard condition expression is illegal, it should return an Option'
	mut offset := 0
	for source in cases {
		next_offset := offset + source.len
		assert p.diagnostics.any(it.message == message && it.pos.offset >= offset
			&& it.pos.offset < next_offset), '${source}: ${p.diagnostics}'
		offset = next_offset
	}
}
