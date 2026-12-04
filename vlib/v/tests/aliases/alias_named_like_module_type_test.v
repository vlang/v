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
