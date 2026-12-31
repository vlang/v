module toml

import toml.ast

// Doc stores the parsed root by value so ownership cleanup reaches the table,
// nested arrays and comments when the document goes out of scope.
pub struct Doc {
pub:
	ast ast.Root
}

@[manualfree]
fn parsed_doc(root &ast.Root) Doc {
	// The parser has transferred its only root to the document. Release the
	// original heap header after moving its contents into their new owner.
	doc := Doc{
		ast: unsafe { *root }
	}
	unsafe { free(root) }
	return doc
}
