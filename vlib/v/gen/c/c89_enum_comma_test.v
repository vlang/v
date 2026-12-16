module c

import os
import v.parser
import v.pref
import v.types

fn c89_enum_comma_test_gen(program string) FlatGen {
	root := os.join_path(os.vtmp_dir(), 'c89_enum_commas_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, program) or { panic(err) }
	mut prefs := pref.new_preferences()
	mut p := parser.Parser.new(prefs)
	p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	mut tc := types.TypeChecker.new(p.a)
	tc.collect(p.a)
	mut g := FlatGen.new()
	g.a = p.a
	g.tc = &tc
	return g
}

fn test_c89_plain_enum_omits_last_enumerator_comma() {
	mut g := c89_enum_comma_test_gen('enum Mode {\n\ta\n\tb\n\tc\n}\nfn main() {}\n')
	g.enum_decls()
	generated := g.sb.str()
	assert generated.contains('typedef enum {'), generated
	assert generated.contains('\tMode__a = 0,\n\tMode__b = 1,\n\tMode__c = 2\n}'), generated
	assert !generated.contains('Mode__c = 2,\n}'), generated
}

fn test_c89_flag_enum_omits_last_enumerator_comma() {
	mut g := c89_enum_comma_test_gen('@[flag]\nenum Bits {\n\ta\n\tb\n\tc\n}\nfn main() {}\n')
	g.enum_decls()
	generated := g.sb.str()
	assert generated.contains('typedef enum {'), generated
	assert generated.contains('\tBits__a = 1,\n\tBits__b = 2,\n\tBits__c = 4\n}'), generated
	assert !generated.contains('Bits__c = 4,\n}'), generated
}
