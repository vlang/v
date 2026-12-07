module parser

import os
import v.pref

fn test_sizeof_integer_types_do_not_index_sibling_declarations() {
	names := ['i8', 'i16', 'i32', 'int', 'i64', 'u8', 'u16', 'u32', 'u64', 'uint']
	mut source := 'module main\nfn main() {\n'
	for name in names {
		source += '\t_ = sizeof(${name})\n'
	}
	source += '}\n'
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('sizeof_integer_types.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == names.len
	for i, size in sizes {
		assert size.value_text() == names[i]
		assert size.children_count == 0
	}
	assert p.translated_sizeof_scanned_modules.len == 0
}

fn test_sizeof_reserved_types_do_not_index_sibling_declarations() {
	root := os.join_path(os.vtmp_dir(), 'sizeof_reserved_types_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	names := ['bool', 'char', 'f32', 'f64', 'string', 'rune', 'voidptr']
	expressions := names.map('\t_ = sizeof(${it})').join('\n')
	os.write_file(path, 'module main\nfn main() {\n${expressions}\n}\n')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == names.len
	for i, size in sizes {
		assert size.value_text() == names[i]
		assert size.children_count == 0
	}
	// These calls must not trigger a second scan of every file in their module.
	assert p.translated_sizeof_scanned_modules.len == 0
}

fn test_sizeof_types_of_the_module_do_not_index_sibling_declarations() {
	root := os.join_path(os.vtmp_dir(), 'sizeof_module_types_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	// Like `array` in `builtin`: a type that is not spelled as ordinary V types are.
	types_path := os.join_path(root, 'a_types.v')
	os.write_file(types_path, 'module main\nstruct lower_type {\n\tx int\n}\nfn first() { _ = sizeof(lower_type) }\n')!
	use_path := os.join_path(root, 'b_use.v')
	os.write_file(use_path, 'module main\nfn second() { _ = sizeof(lower_type) }\n')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_files([types_path, use_path])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 2
	for size in sizes {
		assert size.value_text() == 'lower_type'
		assert size.children_count == 0
	}
	// The declaration that the parser already read settles both without a second
	// scan of every file in the module.
	assert p.translated_sizeof_scanned_modules.len == 0
}

fn test_sizeof_types_of_another_module_do_not_hide_a_constant() {
	root := os.join_path(os.vtmp_dir(), 'sizeof_other_module_types_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'one'))!
	os.mkdir_all(os.join_path(root, 'two'))!
	defer { os.rmdir_all(root) or {} }
	type_path := os.join_path(root, 'one', 'one.v')
	os.write_file(type_path, 'module one\nstruct lower_type {\n\tx int\n}\n')!
	const_path := os.join_path(root, 'two', 'two.v')
	os.write_file(const_path, 'module two\nconst lower_type = u8(1)\nfn use() { _ = sizeof(lower_type) }\n')!
	// The same name in the same directory is another module's as well.
	sibling_path := os.join_path(root, 'two', 'other.v')
	os.write_file(sibling_path, 'module other\nstruct lower_type {\n\tx int\n}\n')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_files([type_path, sibling_path, const_path])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == 1
	assert sizes[0].value_text() == ''
	assert sizes[0].children_count == 1
	operand := p.a.node(p.a.child(&sizes[0], 0))
	assert operand.kind == .ident
	assert operand.value == 'lower_type'
}

fn test_sizeof_of_a_builtin_type_does_not_index_builtin() {
	root := os.join_path(os.vtmp_dir(), 'sizeof_builtin_types_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'array.v')
	// `builtin` declares these names as types, so none of them is a const there,
	// and its directory, which every program parses, is not read once more for them.
	names := ['array', 'mapnode', 'charptr', 'byteptr', 'i128', 'u128']
	expressions := names.map('\t_ = sizeof(${it})').join('\n')
	os.write_file(path, 'module builtin\nfn check() {\n${expressions}\n}\n')!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == names.len
	for i, size in sizes {
		assert size.value_text() == names[i]
		assert size.children_count == 0
	}
	assert p.translated_sizeof_scanned_modules.len == 0
	// Another module can have a const of such a name, and is indexed for it.
	os.write_file(path, 'module main\nfn main() { _ = sizeof(array) }\n')!
	mut other_module_parser := Parser.new(pref.new_preferences())
	other_module_parser.parse_file(path)
	assert other_module_parser.translated_sizeof_scanned_modules.len == 1
}

fn test_sizeof_ordinary_constants_keep_expression_operands() {
	names := ['byte', 'array', 'charptr', 'i128', 'narrow']
	mut source := 'module main\nfn main() {\n'
	for name in names {
		source += '\t_ = sizeof(${name})\n'
	}
	source += '}\n'
	// byte and array are valid const names, including when declared after use.
	for name in names {
		source += 'const ${name} = u8(1)\n'
	}
	mut p := Parser.new(pref.new_preferences())
	a := p.parse_text('sizeof_const_operands.v', source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := a.nodes.filter(it.kind == .sizeof_expr)
	assert sizes.len == names.len
	for i, size in sizes {
		assert size.value_text() == ''
		assert size.children_count == 1
		operand := a.node(a.child(&size, 0))
		assert operand.kind == .ident
		assert operand.value == names[i]
	}
}

fn test_sizeof_translated_names_keep_expression_operands() {
	root := os.join_path(os.vtmp_dir(), 'sizeof_translated_operand_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	source := '@[translated]
module main
const Item = u8(1)
fn check(int string) { _ = sizeof(int) }
fn main() { _ = sizeof(Item) }
'
	os.write_file(path, source)!
	mut p := Parser.new(pref.new_preferences())
	p.parse_file(path)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	sizes := p.a.nodes.filter(it.kind == .sizeof_expr)
	names := ['int', 'Item']
	assert sizes.len == names.len
	for i, size in sizes {
		assert size.children_count == 1
		operand := p.a.node(p.a.child(&size, 0))
		assert operand.kind == .ident
		assert operand.value == names[i]
	}
}
