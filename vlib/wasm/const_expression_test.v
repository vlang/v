module wasm

// Tests for the `ConstExpression` helpers: each method appends a spec opcode
// and, for `ref.func`, records a patch resolved when the module is compiled.

fn test_constexpr_ref_null_emits_opcode_and_reftype() {
	assert constexpr_ref_null(.funcref_t).code == [u8(0xd0), u8(RefType.funcref_t)]
	assert constexpr_ref_null(.externref_t).code == [u8(0xd0), u8(RefType.externref_t)]
}

fn test_constexpr_value_zero_for_externref() {
	assert constexpr_value_zero(.externref_t).code == [u8(0xd0), u8(RefType.externref_t)]
}

fn test_constexpr_value_for_f32() {
	expr := constexpr_value(f32(0.5))
	// f32.const, then 0.5 = 0x3F000000 as little-endian bytes.
	assert expr.code == [u8(0x43), 0x00, 0x00, 0x00, 0x3f]
}

fn test_const_expression_arithmetic_opcodes() {
	mut expr := ConstExpression{}
	expr.add(.i32_t)
	expr.add(.i64_t)
	expr.sub(.i32_t)
	expr.sub(.i64_t)
	expr.mul(.i32_t)
	expr.mul(.i64_t)
	// i32.add, i64.add, i32.sub, i64.sub, i32.mul, i64.mul.
	assert expr.code == [u8(0x6a), 0x7c, 0x6b, 0x7d, 0x6c, 0x7e]
}

fn test_const_expression_global_get_encodes_the_index() {
	mut expr := ConstExpression{}
	expr.global_get(2)
	assert expr.code == [u8(0x23), 0x02]
}

fn test_const_expression_ref_func_records_a_local_patch() {
	mut expr := ConstExpression{}
	expr.ref_func('target')
	assert expr.code == [u8(0xd2)]
	assert expr.call_patches.len == 1
	match expr.call_patches[0] {
		FunctionCallPatch {
			assert expr.call_patches[0].name == 'target'
			// The index is written where the patch position points.
			assert expr.call_patches[0].pos == 1
		}
		ImportCallPatch {
			assert false, 'ref_func must record a local patch'
		}
	}
}

fn test_const_expression_ref_func_import_records_an_import_patch() {
	mut expr := ConstExpression{}
	expr.ref_func_import('env', 'fn')
	assert expr.code == [u8(0xd2)]
	assert expr.call_patches.len == 1
	match expr.call_patches[0] {
		FunctionCallPatch {
			assert false, 'ref_func_import must record an import patch'
		}
		ImportCallPatch {
			assert expr.call_patches[0].mod == 'env'
			assert expr.call_patches[0].name == 'fn'
			assert expr.call_patches[0].pos == 1
		}
	}
}

// NOTE: `constexpr_value_zero(.v128_t)` panics by design, and V tests cannot
// catch a panic, so that branch has no test here.
