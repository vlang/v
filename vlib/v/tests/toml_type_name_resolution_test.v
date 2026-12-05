import toml

// The program's alias is named like the `Parser` struct of `toml.parser`, which toml's own
// `parser.new_parser()` returns; that call used to get the program's alias as its type.
type Parser = fn (string) int

fn test_program_alias_named_like_a_module_type() {
	doc := toml.parse_text('name = "John"') or { panic(err) }
	assert doc.value('name').string() == 'John'
	count := Parser(fn (s string) int {
		return s.len
	})
	assert count('abc') == 3
}

// toml has a sum type `Any` and calls `a.str()` on it in its own code; this
// program's interface `Any` does not change what `Any` means there.
interface Any {}

fn test_module_code_keeps_its_own_sum_type_named_like_a_program_interface() {
	doc := toml.parse_text('a = 1')!
	assert doc.value('a').string().contains('1')
	assert doc.value('a').int() == 1
	held := Any(1)
	assert held is int
}
