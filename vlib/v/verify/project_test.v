module verify

import os

fn test_fp_contract_attribute_is_neutral_for_verification() {
	assert is_neutral_module_attribute('fp_contract: off')
	assert is_neutral_module_attribute('fp_contract: on')
	assert is_neutral_function_attribute('fp_contract: off')
	assert is_neutral_function_attribute('fp_contract: on')
}

fn test_partial_verification_keeps_unrelated_imports_and_structs() ! {
	program := generate_partial('mixed.v', 'module mixed
import os
struct Box { value int }
fn scalar(x int) int { assert x == x; return x }
fn object(x Box) int { return x.value }
fn looping(x int) { again: assert x > 0; unsafe { goto again } }
', 64)!
	assert program.functions == 2
	assert program.obligations.len == 1
	assert program.obligations[0].function_name == 'scalar'
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == 'looping'
}

fn test_partial_generation_discards_partial_queries_and_abstracts_dependents() ! {
	program := generate_partial('dependencies.v', 'fn good() { assert true }
fn unsupported() { assert false; again: unsafe { goto again } }
fn caller() { unsupported(); assert true }
fn caller_again() { caller(); assert true }
', 64)!
	// `caller` makes an abstract call to the skipped function. `caller` promises
	// nothing, so `caller_again` does not rely on its proof either.
	assert program.functions == 3
	assert program.obligations.len == 3
	assert !program.obligations.any(it.function_name == 'unsupported')
	assert program.obligations.filter(it.function_name == 'caller').all(it.dependencies.len == 0)
	assert program.obligations.filter(it.function_name == 'caller_again').all(it.dependencies.len == 0)
	assert program.skipped.len == 1
	assert program.skipped[0].function_name == 'unsupported'
}

fn test_partial_generation_does_not_certify_erased_or_conditional_bodies() ! {
	program := generate_partial('conditional.v', r'@[inline]
fn visible() { assert true }
@[if disabled ?]
fn disabled() { assert false }
fn hidden_statement() { $if debug == true { assert false }; assert true }
fn pruned_statement() { $if false { assert false }; assert true }
$if false { fn conditional() { assert false } }
', 64)!
	// A declaration inside a top-level `$if` is checked whichever branch the
	// target selects, so its failing assertion is reported rather than erased.
	assert program.functions == 5
	assert program.skipped.len == 0
	assert program.obligations.any(it.function_name == 'disabled')
	// Both assertions are goals: the build can select the branch.
	assert program.obligations.filter(it.function_name == 'hidden_statement').len == 2
	assert program.obligations.len == 6
	assert program.obligations.any(it.function_name == 'conditional')
	translated := generate_partial('translated.v', '@[translated]\nmodule main\nfn x() { assert true }', 64)!
	assert translated.functions == 0
	assert translated.skipped.len == 1
}

fn test_partial_generation_checks_mutual_recursion_by_signatures() ! {
	program := generate_partial('recursive.v', 'fn a() { b() }
fn b() { a() }
fn safe() { assert true }
', 64)!
	// One call of the cycle is abstract.
	assert program.functions == 3
	assert program.obligations.len == 1
	assert program.skipped.len == 0
}

fn test_project_contracts_cross_files_and_imported_public_functions() ! {
	program := generate_sources([
		SourceFile{
			file:        'client.v'
			source:      'module main\nimport limits as lim\nfn client(x u32) u32\nensures result == x\n{ return helper(lim.identity(x)) }'
			module_name: 'main'
			imports:     {
				'lim': 'limits'
			}
		},
		SourceFile{
			file:        'helper.v'
			source:      'module main\nfn helper(x u32) u32\nensures result == x\n{ return x }'
			module_name: 'main'
		},
		SourceFile{
			file:          'limits/lib.v'
			source:        'module limits\npub fn identity(x u32) u32\nensures result == x\n{ return x }\nfn unused() { for {} }'
			module_name:   'limits'
			is_dependency: true
		},
	], 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.functions == 3
	assert program.obligations.len == 3
	assert program.obligations.last().function_name == 'client'
	assert 'limits.identity' in program.obligations.last().dependencies
	assert 'helper' in program.obligations.last().dependencies
	assert program.obligations.any(it.file == 'limits/lib.v')
	assert program.obligations[0].description.contains('result == x')
}

fn test_project_does_not_use_private_imported_contracts() ! {
	program := generate_sources([
		SourceFile{
			file:    'client.v'
			source:  'import secret\nfn client(x int) int { return secret.value(x) }\nfn safe() { assert true }'
			imports: {
				'secret': 'secret'
			}
		},
		SourceFile{
			file:          'secret/lib.v'
			source:        'module secret\nfn value(x int) int\nensures result == x\n{ return x }'
			is_dependency: true
		},
	], 64)!
	assert program.functions == 1
	assert program.skipped.len == 1
	assert program.skipped[0].reason.contains('not public')
}

fn test_source_imports_preserve_aliases_and_report_only_direct_calls() ! {
	imports := source_imports('imports.v', 'import math.bits as b\nimport os\nfn f(x u32) u32 { return b.rotate_left_32(x, 1) }')!
	assert imports.len == 2
	assert imports[0].module_name == 'math.bits'
	assert imports[0].alias == 'b'
	assert imports[0].functions == ['rotate_left_32']
	assert imports[1].functions.len == 0
}

fn test_requires_generate_a_feasibility_query_before_body_proofs() ! {
	program := generate_partial('vacuity.v', 'fn impossible(x int) int\nrequires x > 0\nx < 0\nensures result > x\n{ return x }', 64)!
	assert program.skipped.len == 0
	assert program.obligations.len == 2
	assert program.obligations[0].kind == .precondition_satisfiable
	assert program.obligations[0].description == 'preconditions are satisfiable'
	assert !program.obligations[0].query().contains('(assert (not ')
	assert program.obligations[1].kind == .proof
}

fn test_unsupported_declarations_cannot_fall_back_to_builtin_bounds() ! {
	// A global or a conditional constant shadowing a builtin bound is read as a
	// fresh value, never as the builtin's 255.
	for declaration in ['__global max_u8 u8', r'$if custom ? { const max_u8 = u8(0) }'] {
		program := generate_partial('shadowed.v', '${declaration}\nfn bad() { assert max_u8 == u8(255) }\nfn good() { assert true }', 64)!
		assert program.skipped.len == 0, declaration
		bad_goals := program.obligations.filter(it.function_name == 'bad'
			&& it.description.starts_with('assertion'))
		assert bad_goals.len == 1, declaration
		if solver := os.find_abs_path_of_executable(os.getenv_opt('Z3_EXE') or { 'z3' }) {
			config := SolverConfig{
				kind:       .z3
				executable: solver
				timeout_ms: 5000
			}
			assert check(bad_goals[0], config)!.status == .disproved, declaration
		}
	}
}
