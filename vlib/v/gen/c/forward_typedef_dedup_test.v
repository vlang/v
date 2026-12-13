module c

import os
import v.parser
import v.pref
import v.types

fn test_forward_typedefs_are_emitted_once() {
	source_path := os.join_path(os.vtmp_dir(), 'forward_typedef_dedup_${os.getpid()}.v')
	os.write_file(source_path, 'module main

struct DedupProbe {
	value int
}

fn main() {
	p := DedupProbe{ value: 1 }
	println(p.value)
}
') or { panic(err) }
	defer {
		os.rm(source_path) or {}
	}
	mut p := parser.Parser.new(pref.new_preferences())
	mut a := p.parse_file(source_path)
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	mut g := FlatGen.new()
	g.a = &a
	g.tc = &tc
	g.gen_type_declaration_block()
	output := g.sb.str()
	assert output.count('typedef struct main__DedupProbe main__DedupProbe;') == 1, output
	// The incremental program-body path has no earlier forward-decl pass, so it
	// must still emit the typedef itself.
	mut body_g := FlatGen.new()
	body_g.a = &a
	body_g.tc = &tc
	body_g.set_program_body_only(true)
	body_g.struct_decls()
	body_output := body_g.sb.str()
	assert body_output.count('typedef struct main__DedupProbe main__DedupProbe;') == 1, body_output
}
