type OperandId = int
type ElementId = int

fn optional_operands(n int) ?(OperandId, ElementId, u32) {
	if n == 0 {
		return none
	}
	return OperandId(n), ElementId(7), u32(12)
}

fn propagated_element(n int) ?int {
	operand, element, size := optional_operands(n)?
	assert int(operand) == n
	assert size == 12
	return int(element)
}

fn test_option_multi_return_alias_layout() {
	assert propagated_element(123456)? == 7
	assert propagated_element(0) == none
}
