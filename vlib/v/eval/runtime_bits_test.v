module eval

import os
import v.parser

fn test_eval_native_bit_intrinsics_preserve_integer_widths() {
	mut e := create()
	e.run_text('
fn C.__builtin_clz(x u32) i32
fn C.__builtin_clzll(x u64) i32
fn C.__builtin_ctz(x u32) i32
fn C.__builtin_ctzll(x u64) i32
fn C.__builtin_popcount(x u32) i32
fn C.__builtin_popcountll(x u64) i32
fn main() {
	for shift in 0..64 {
		value := u64(1) << shift
		assert C.__builtin_ctzll(value) == shift
		assert C.__builtin_clzll(value) == 63 - shift
		assert C.__builtin_popcountll(value) == 1
	}
	for shift in 0..32 {
		value := u32(1) << shift
		assert C.__builtin_ctz(value) == shift
		assert C.__builtin_clz(value) == 31 - shift
		assert C.__builtin_popcount(value) == 1
	}
	assert C.__builtin_popcount(0) == 0
	assert C.__builtin_popcountll(0) == 0
	assert C.__builtin_popcount(u32(0xffffffff)) == 32
	assert C.__builtin_popcountll(u64(0xffffffffffffffff)) == 64
	assert C.__builtin_ctzll(u64(0x8000000000000000)) == 63
	assert C.__builtin_clzll(u64(0x8000000000000000)) == 0
	assert C.__builtin_clzll(u64(0xffffffff)) == 32
}
') or { panic(err) }
}

fn test_eval_math_bits_wrappers_match_checked_native_execution() {
	dir := os.join_path(os.vtmp_dir(), 'eval_runtime_bits_${os.getpid()}')
	os.mkdir_all(dir) or { panic(err) }
	defer { os.rmdir_all(dir) or {} }
	source := os.join_path(dir, 'runtime_bits.v')
	os.write_file(source, '
import math.bits
fn main() {
	for value in [u64(0), 1, 0x80, 0x8000, 0x80000000, 0x8000000000000000,
		0xffffffffffffffff, 0x0123456789abcdef] {
		println(bits.leading_zeros_8(u8(value)))
		println(bits.trailing_zeros_8(u8(value)))
		println(bits.ones_count_8(u8(value)))
		println(bits.leading_zeros_16(u16(value)))
		println(bits.trailing_zeros_16(u16(value)))
		println(bits.ones_count_16(u16(value)))
		println(bits.leading_zeros_32(u32(value)))
		println(bits.trailing_zeros_32(u32(value)))
		println(bits.ones_count_32(u32(value)))
		println(bits.leading_zeros_64(value))
		println(bits.trailing_zeros_64(value))
		println(bits.ones_count_64(value))
	}
}
') or { panic(err) }
	compiled := os.exec([@VEXE, '-no-parallel', '-cc', @CCOMPILER, '-gc', 'none', 'run', source])
	assert compiled.exit_code == 0, compiled.output
	mut e := create()
	mut p := parser.Parser.new(&e.prefs)
	p.parse_file(os.join_path(os.dir(@VEXE), 'vlib', 'math', 'bits', 'bits.c.v'))
	a := p.parse_file(source)
	assert p.diagnostics.len == 0, p.diagnostics.str()
	e.run_files(a) or { panic(err.msg() + '\n' + e.stdout()) }
	assert e.stdout() == compiled.output
}

fn test_eval_native_bit_intrinsics_reject_undefined_zero_inputs() {
	mut e := create()
	for name in ['__builtin_clz', '__builtin_clzll', '__builtin_ctz', '__builtin_ctzll'] {
		// Native unsigned-int arguments discard high bits before counting.
		inputs := if name.ends_with('ll') { [i64(0)] } else { [i64(0), 0x100000000] }
		for input in inputs {
			mut rejected := false
			e.maybe_call_runtime_bits_builtin(name, [Value(input)]) or {
				assert err.msg().contains('requires a nonzero argument')
				rejected = true
			}
			assert rejected, name
		}
	}
	count := e.maybe_call_runtime_bits_builtin('__builtin_popcount', [Value(i64(0x100000001))]) or {
		panic(err)
	}
	assert count.found && count.value == Value(i64(1))
}

fn test_eval_native_bit_intrinsics_reject_comptime_and_unknown_names() {
	mut e := create()
	unknown := e.maybe_call_runtime_bits_builtin('__builtin_ctzl', [Value(i64(1))]) or {
		panic(err)
	}
	assert !unknown.found
	e.comptime_mode = true
	e.maybe_call_runtime_bits_builtin('__builtin_popcountll', [Value(i64(0))]) or {
		assert err.msg().contains('not available at compile time')
		return
	}
	assert false
}
