module runtime

import math
import os
import v.cmdexec

const sqrt_source = 'import math

pub fn sqrt64(x f64) f64 {
	return math.sqrt(x)
}

pub fn sqrt32(x f32) f32 {
	return math.sqrtf(x)
}

pub fn discard(x f64) f64 {
	math.sqrt(x)
	math.sqrtf(f32(x))
	return x
}
'

fn test_wasm_math_sqrt_uses_native_instruction() ! {
	root := os.join_path(os.vtmp_dir(), 'wasm_sqrt_intrinsic_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'roots.v')
	os.write_file(source, sqrt_source)!
	wasm_file := os.join_path(root, 'roots.wasm')
	for flags in [['-b', 'wasm'], ['-b', 'wasm', '-prod']] {
		mut args := flags.clone()
		args << ['-o', wasm_file, source]
		build := cmdexec.run(@VEXE, args)
		assert build.exit_code == 0, build.output
		check_sqrt_module(os.read_bytes(wasm_file)!)!
	}
}

fn check_sqrt_module(bytes []u8) ! {
	mod := load(bytes)!
	mut instance := instantiate(mod, [], Config{})!
	for name, opcode in {
		'sqrt64': u16(0x9f)
		'sqrt32': u16(0x91)
	} {
		exports := mod.exports.filter(it.name == name)
		assert exports.len == 1
		code := mod.functions[exports[0].index].code
		assert code.any(it.op == opcode), name
	}
	for x in [4.0, 2.0, 0.0, math.copysign(0, -1), math.inf(1), math.inf(-1), -1.0, math.nan()] {
		r64 := instance.call('sqrt64', [Value.f64(x)])![0]
		r32 := instance.call('sqrt32', [Value.f32(f32(x))])![0]
		if x < 0 || math.is_nan(x) {
			assert math.is_nan(r64.as_f64())
			assert math.is_nan(r32.as_f32())
		} else {
			// Compare bits so that a lost negative zero fails the test.
			assert r64.bits == Value.f64(math.sqrt(x)).bits
			assert r32.bits == Value.f32(math.sqrtf(f32(x))).bits
		}
	}
	assert instance.call('discard', [Value.f64(9)])![0].as_f64() == 9
}
