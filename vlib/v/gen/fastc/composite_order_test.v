module fastc

import v.flat

fn test_fastc_composite_dependencies_preserve_packed_blocks_and_intervening_text() {
	head := '/* head */\n'
	first := 'struct A { B value; };\n\n'
	between := '/* between */\n'
	second := '#pragma pack(push, 1)\nstruct B { C value; };\n#pragma pack(pop)\n'
	third := 'struct C { int value; };\n'
	tail := '/* tail */\n'
	mut first_fields := flat.TypeTextBindings{}
	first_fields.set('value', 'Alias_B')
	mut second_fields := flat.TypeTextBindings{}
	second_fields.set('value', 'C')
	mut third_fields := flat.TypeTextBindings{}
	third_fields.set('value', 'int')
	mut aliases := flat.TypeTextBindings{}
	aliases.set('Alias_B', 'B')
	fields := {
		'A': first_fields
		'B': second_fields
		'C': third_fields
	}
	names := {
		'A': true
		'B': true
		'C': true
	}
	source := head + first + between + second + third + tail
	ordered := fastc_order_c_composite_definitions(source, fields, names, aliases)
	assert ordered == head + third + second + first + between + tail
	assert fastc_order_c_composite_definitions(ordered, fields, names, aliases) == ordered
}

fn test_fastc_composite_order_keeps_nested_definitions_and_noncomposite_text() {
	source := 'typedef int Number;\nstruct A { struct B { Number n; } value; };\n'
	assert fastc_order_c_composite_definitions(source, map[string]flat.TypeTextBindings{},
		map[string]bool{}, flat.TypeTextBindings{}) == source
}

// A one-line definition (every interface's) ends at its own `};`. Ending it at the next
// definition's `\n};` made a move carry the following struct along without updating its
// index, and a later move then spliced `struct os__File` into the middle of another struct.
fn test_fastc_one_line_composite_definition_ends_at_its_own_brace() {
	one_line := 'struct io__Writer { void *_object; uintptr_t _typ; };'
	source := one_line + '\n\nstruct io__Impl {\n\tio__Writer w;\n};\n'
	end := fastc_c_composite_definition_end(source, 0) or { panic('no end') }
	assert source[..end] == one_line
	nested := 'struct Outer {\n\tunion {\n\t\tint a;\n\t} u;\n};\nstruct Next {\n\tint b;\n};\n'
	nested_end := fastc_c_composite_definition_end(nested, 0) or { panic('no end') }
	assert nested[..nested_end] == 'struct Outer {\n\tunion {\n\t\tint a;\n\t} u;\n};'
	ordered := fastc_order_c_composite_definitions('struct A { void *_object; uintptr_t _typ; };\n\nstruct B {\n\tA a;\n\tF f;\n};\n\nstruct F {\n\tint x;\n};\n',
		{
			'B': flat.TypeTextBindings.from_names({
				'a': 'A'
				'f': 'F'
			})
		}, {
			'A': true
			'F': true
		}, flat.TypeTextBindings{})
	assert ordered.index('struct F {') or { -1 } < ordered.index('struct B {') or { -1 }, ordered
	assert ordered.count('};') == 3, ordered
}

// Reordering definitions moves a packed definition together with its `#pragma pack` lines,
// so the pragmas keep surrounding the struct they belong to.
fn test_fastc_ordering_moves_a_packed_definition_with_its_pragmas() {
	source := 'struct B {\n\tP p;\n};\n\n' + fastc_pack_push_line + 'struct P {\n\tu8 a;\n\tu32 b;\n};\n' +
		fastc_pack_pop_line + '\nstruct C {\n\tint c;\n};\n'
	ordered := fastc_order_c_composite_definitions(source, {
		'B': flat.TypeTextBindings.from_names({
			'p': 'P'
		})
	}, {
		'P': true
	}, flat.TypeTextBindings{})
	packed := fastc_pack_push_line + 'struct P {\n\tu8 a;\n\tu32 b;\n};\n' + fastc_pack_pop_line
	assert ordered.contains(packed), ordered
	assert ordered.index(packed) or { -1 } < ordered.index('struct B {') or { -1 }, ordered
	assert ordered.count('#pragma pack(push, 1)') == 1 && ordered.count('#pragma pack(pop)') == 1, ordered
}
