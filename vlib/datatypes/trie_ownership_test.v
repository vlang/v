import os

fn test_trie_ownership_diagnostic() {
	message := 'warning: datatypes.Trie nodes and values are not released automatically'
	code := 'import datatypes; mut t := datatypes.new_trie[int](); t.set("x", 7)'
	managed := os.exec([@VEXE, '-ownership', '-gc', 'none', '-check', '-e', code])
	assert managed.exit_code == 0, managed.output
	assert managed.output.contains(message), managed.output
	manual := os.exec([@VEXE, '-gc', 'none', '-check', '-e', code])
	assert manual.exit_code == 0, manual.output
	assert !manual.output.contains(message), manual.output
}
