module toml

import toml.ast

// Doc is a representation of a TOML document.
// A document can be constructed from a `string` buffer or from a file path
pub struct Doc {
pub:
	ast &ast.Root = unsafe { nil }
}

fn parsed_doc(root &ast.Root) Doc {
	return Doc{
		ast: root
	}
}
