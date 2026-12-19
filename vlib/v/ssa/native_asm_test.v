module ssa

fn test_native_inline_asm_operand_aliases() {
	spec := parse_native_inline_asm('asm amd64 {
		mov rax, first
		addq rax, second
		mov result, rax
		; =r (out) as result
		; r (a) as first
		  r (b) as second
		  r (plain)
	}') or { panic('failed to parse inline asm') }
	assert spec.ios.len == 4
	assert spec.ios.map(it.alias) == ['result', 'first', 'second', 'plain']
	assert spec.ios.map(it.constraint) == ['=r', 'r', 'r', 'r']
	assert spec.ios.map(it.child_index) == [0, 1, 2, 3]
	assert spec.asm_input_count() == 3
}
