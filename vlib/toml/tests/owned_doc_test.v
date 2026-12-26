// vtest ownership
// vtest vflags: -ownership -gc none
module main

import toml
import toml.ast

fn test_document_owns_root_and_keeps_input_alive() {
	input := '# first\nname = "value"\n[web]\nport = 9009\nlist = [1,2,3]\ntls.enabled = true\n'.to_owned()
	for _ in 0 .. 4 {
		doc := toml.parse_text(input) or { panic(err) }
		// Ownership cleanup recursively drops a root stored by value, while
		// an ordinary pointer field would leave the entire tree alive.
		assert typeof(doc.ast).name == typeof(ast.Root{}).name
		assert doc.ast.comments.len == 1
		assert doc.value('name').string() == 'value'
		assert doc.value('web.port').int() == 9009
		assert doc.value('web.list[1]').int() == 2
		assert doc.value('web.tls.enabled').bool()
	}
	assert input.starts_with('# first')
}
