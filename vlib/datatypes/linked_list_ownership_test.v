import os

fn test_linked_list_ownership_diagnostic() {
	message := 'warning: datatypes.LinkedList nodes and elements are not released automatically'
	for code in [
		'import datatypes; mut l := datatypes.LinkedList[int]{}; l.push(1)',
		'import datatypes; mut l := datatypes.LinkedList[int]{}; l.prepend(1)',
		'import datatypes; mut l := datatypes.LinkedList[int]{}; l.push_many([1])',
	] {
		managed := os.exec([@VEXE, '-ownership', '-gc', 'none', '-check', '-e', code])
		assert managed.exit_code == 0, managed.output
		assert managed.output.contains(message), managed.output
		manual := os.exec([@VEXE, '-gc', 'none', '-check', '-e', code])
		assert manual.exit_code == 0, manual.output
		assert !manual.output.contains(message), manual.output
	}
}
