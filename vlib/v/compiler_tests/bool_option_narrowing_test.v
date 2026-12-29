// Regression corpus for H SPEC 3.3 style nil-safety narrowing of `?bool`:
// present `false` must never be confused with `none`, `or { ... }` is the
// null-coalescing fallback, and `&&` / early-return guards narrow ?bool to bool.
// Fixtures live under testdata/bool_option_narrowing/ and are compiled by @VEXE.
import os
import v.cmdexec
import v.tempname

const bool_option_fixtures_dir = os.join_path(os.dir(@FILE), 'testdata', 'bool_option_narrowing')

const bool_option_clean_env = {
	'VFLAGS':               ''
	'VTOOLS_CACHE_VERBOSE': ''
}

fn run_bool_option_fixture(name string) os.Result {
	source := os.join_path(bool_option_fixtures_dir, '${name}.v')
	return cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-silent', 'run',
		source], '', bool_option_clean_env)
}

fn check_bool_option_fixture(name string) os.Result {
	source := os.join_path(bool_option_fixtures_dir, '${name}.v')
	return cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-nocolor', '-check',
		source], '', bool_option_clean_env)
}

fn test_bool_option_present_false_and_narrowing_runtime() {
	for name in ['present_false_fallback', 'explicit_none_and_guard', 'narrowing_and_or'] {
		out := run_bool_option_fixture(name)
		assert out.exit_code == 0, '${name}: ${out.output}'
		assert out.output.trim_space() == 'ok', '${name}: ${out.output}'
	}
}

struct BoolOptionRejection {
	name       string
	diagnostic string
}

fn test_bool_option_rejected_in_uncovered_bool_contexts() {
	cases := [
		BoolOptionRejection{
			name:       'reject_bare_if'
			diagnostic: 'non-bool type `?bool` used as if condition'
		}
		BoolOptionRejection{
			name:       'reject_eq_true'
			diagnostic: '`?bool` cannot be used as `bool`, unwrap the option first'
		}
		BoolOptionRejection{
			name:       'reject_eq_false'
			diagnostic: '`?bool` cannot be used as `bool`, unwrap the option first'
		}
		BoolOptionRejection{
			name:       'reject_not'
			diagnostic: 'operator `!` can only be used with bool types, but the value after `!` is of type `?bool` instead'
		}
		BoolOptionRejection{
			name:       'reject_logical_and'
			diagnostic: '`?bool` cannot be used as `bool`, unwrap the option first'
		}
		BoolOptionRejection{
			name:       'reject_logical_or'
			diagnostic: '`?bool` cannot be used as `bool`, unwrap the option first'
		}
		BoolOptionRejection{
			name:       'reject_null_coalesce'
			diagnostic: 'expression evaluated but not used'
		}
		BoolOptionRejection{
			name:       'reject_or_condition_narrowing'
			diagnostic: '`?bool` cannot be used as `bool`, unwrap the option first'
		}
		BoolOptionRejection{
			name:       'reject_none_else_narrowing'
			diagnostic: 'non-bool type `?bool` used as if condition'
		}
		BoolOptionRejection{
			name:       'reject_or_early_return_narrowing'
			diagnostic: 'non-bool type `?bool` used as if condition'
		}
	]
	for c in cases {
		out := check_bool_option_fixture(c.name)
		assert out.exit_code != 0, '${c.name}: expected a compile error\n${out.output}'
		assert out.output.contains(c.diagnostic), '${c.name}: expected `${c.diagnostic}`\n${out.output}'
	}
}

// `or` fallback in V is a braced block (`x or { false }`), not `x or false`.
// The invalid spelling is checked from a generated source so it cannot break
// formatting of the fixture corpus.
fn test_bool_option_or_requires_braced_block() {
	root := os.join_path(os.vtmp_dir(), 'v_bool_option_or_${tempname.unique_token()}')
	os.mkdir(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	os.write_file(source,
		'fn main() {\n\tx := ?bool(false)\n\tvalue := x or false\n\tassert value == false\n}\n')!
	out := cmdexec.run_in_merged_with_env(@VEXE, ['-nocache', '-gc', 'none', '-nocolor', '-check',
		source], '', bool_option_clean_env)
	assert out.exit_code != 0, out.output
	assert out.output.contains('unexpected eof, expecting `}`'), out.output
}
