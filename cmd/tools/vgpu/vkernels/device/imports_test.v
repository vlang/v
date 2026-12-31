module device

fn import_tokens(input string) ([]u8, []Token) {
	mut src := input.bytes()
	src << [u8(0), 0, 0, 0]
	mut tokens := []Token{len: src.len}
	tokenize(src, mut tokens, 0, u32(input.len))
	return src, tokens
}

fn test_selected_names_and_qualifiers_share_the_original_path() {
	src, tokens := import_tokens('@[has_globals] module main
import v.gen.c.naming { sum_field_name, type_name_part, }
import v.types { unalias_type }
import lib.maths as numbers
fn main() {}')
	begin := imports_start(src, tokens, 0)
	first := read_import(src, tokens, begin + 1)
	assert src[tokens[begin + 1].start..tokens[first.last].end].bytestr() == 'v.gen.c.naming'
	assert spelling(src, tokens[first.qualifier], 'naming')
	assert spelling(src, tokens[first.next], 'import')
	second := read_import(src, tokens, first.next + 1)
	third := read_import(src, tokens, second.next + 1)
	assert spelling(src, tokens[third.next], 'fn')
	assert find_import(src, tokens, 0, tokens[first.items + 2], true).first == begin + 1
	assert find_import(src, tokens, 0, tokens[second.items], true).first == first.next + 1
	assert find_import(src, tokens, 0, tokens[second.last], false).first == first.next + 1
	assert find_import(src, tokens, 0, tokens[third.last], false).first == 0
	assert find_import(src, tokens, 0, tokens[third.qualifier], false).first == second.next + 1
	assert find_import(src, tokens, 0, tokens[first.last], true).first == 0
}

fn test_import_rejects_malformed_lists() {
	for input in ['import', 'import x {', 'import x { a', 'import x { ,a }', 'import x { a,,b }',
		'import x { a, 1 }', 'import x as'] {
		src, tokens := import_tokens(input)
		assert read_import(src, tokens, 1).next == 0, input
	}
}
