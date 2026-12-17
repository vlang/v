module verify

import os

fn test_actual_math_bits_functions_generate_width_and_bounds_proofs() ! {
	directory := os.real_path(os.join_path(os.dir(@FILE), '..', '..', 'math', 'bits'))
	mut sources := []SourceFile{}
	for name in ['bits.v', 'bits_tables.v'] {
		file := os.join_path(directory, name)
		sources << SourceFile{ file: file, source: os.read_file(file)!, module_name: 'math.bits' }
	}
	program := generate_sources(sources, 64)!
	assert program.functions > 0
	// Every function of the portable implementation is translated, including
	// multiple returns, panics and expanded loops.
	assert program.skipped.len == 0, '${program.skipped}'
	// Check original, unmodified library bodies.
	names := ['math.bits.reverse_bytes_16', 'math.bits.ones_count_8_default', 'math.bits.len_8']
	for name in names {
		assert !program.skipped.any(it.function_name == name), '${program.skipped}'
		assert program.obligations.any(it.function_name == name), name
	}
	kind := if os.getenv('VVERIFY_TEST_SOLVER') == 'cvc5' { SolverKind.cvc5 } else { SolverKind.z3 }
	executable := os.getenv(if kind == .cvc5 { 'CVC5_EXE' } else { 'Z3_EXE' })
	if executable == '' { return }
	config := SolverConfig{ kind: kind, executable: executable }
	for obligation in program.obligations {
		if obligation.function_name in names {
			assert check(obligation, config)!.status == .proved, '${obligation.function_name}: ${obligation.description}'
		}
	}
}
