import os

fn test_btree_ownership_diagnostic() {
	message := 'warning: datatypes.BTree and BTreeSet nodes, keys and values are not released automatically'
	for code in [
		'import datatypes; mut t := datatypes.new_btree[int, int](); t.set(1, 2)',
		'import datatypes; mut t := datatypes.new_btree_with_page_size[int, int](512)!; t.set(1, 2)',
		'import datatypes; mut s := datatypes.new_btree_set[int](); s.add(7)',
	] {
		managed := os.exec([@VEXE, '-ownership', '-gc', 'none', '-check', '-e', code])
		assert managed.exit_code == 0, managed.output
		assert managed.output.contains(message), managed.output
		manual := os.exec([@VEXE, '-gc', 'none', '-check', '-e', code])
		assert manual.exit_code == 0, manual.output
		assert !manual.output.contains(message), manual.output
	}
}
