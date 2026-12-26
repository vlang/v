import os

fn test_doubly_linked_list_ownership_diagnostic() {
	message := 'error: datatypes.DoublyLinkedList nodes and elements are not released automatically'
	for code in [
		'import datatypes; mut l := datatypes.DoublyLinkedList[int]{}; l.push_back(1)',
		'import datatypes; mut l := datatypes.DoublyLinkedList[int]{}; l.push_front(1)',
		'import datatypes; mut l := datatypes.DoublyLinkedList[int]{}; l.insert(0, 1)!',
	] {
		managed := os.exec([@VEXE, '-ownership', '-gc', 'none', '-check', '-e', code])
		assert managed.exit_code != 0, managed.output
		assert managed.output.contains(message), managed.output
		manual := os.exec([@VEXE, '-gc', 'none', '-check', '-e', code])
		assert manual.exit_code == 0, manual.output
		assert !manual.output.contains(message), manual.output
	}
}
