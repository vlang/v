module vtest

import os

// ownership_test_directive marks a test file that exercises the ownership or autofree mode in a
// way that its path and its `// vtest vflags:` line do not show, for example by building the
// ownership compiler or by passing `-ownership` to a compiler that it runs.
const ownership_test_directive = '// vtest ownership'

// compiler_unit_test_own_runner_prefixes are the folders of vlib/v whose tests do not run
// with the compiler's unit tests (vlib/v/test_all.vsh, the V3 unit tests of compiler_ci):
// `v test-self` and other jobs run them, or they have runners of their own.
const compiler_unit_test_own_runner_prefixes = [
	'vlib/v/build_constraint/',
	'vlib/v/checker/tests/',
	'vlib/v/debug/',
	'vlib/v/embed_file/',
	'vlib/v/live/',
	'vlib/v/parser/tests/',
	'vlib/v/profile/',
	'vlib/v/reflection/',
	'vlib/v/scanner/tests/',
	'vlib/v/slow_tests/',
	'vlib/v/tests/',
	'vlib/v/trace_calls/',
	'vlib/v/vmod/',
]

// is_compiler_unit_test reports whether the test file at `relative_path`, a path from the root
// of the V repository with `/` separators, is one of the compiler's unit tests: the tests of
// the compiler's modules in vlib/v, which vlib/v/test_all.vsh runs (compiler_errors_test.v
// has a job of its own). It selects them with this function, so those that `v test-self` leaves
// out run there. Tests of a backend or an architecture (`x_test.c.v`) are not among them.
pub fn is_compiler_unit_test(relative_path string) bool {
	return relative_path.starts_with('vlib/v/') && relative_path.ends_with('_test.v')
		&& relative_path != 'vlib/v/compiler_errors_test.v'
		&& !compiler_unit_test_own_runner_prefixes.any(relative_path.starts_with(it))
}

// skip_compiler_unit_tests reports whether `v test-self` leaves out the compiler's unit tests
// (is_compiler_unit_test), with VTEST_SKIP_COMPILER_UNIT_TESTS=1: CI jobs that run the rest of
// vlib, where another job runs those already.
pub fn skip_compiler_unit_tests() bool {
	return os.getenv('VTEST_SKIP_COMPILER_UNIT_TESTS') == '1'
}

// skip_ownership_autofree_tests reports whether ownership/autofree test coverage is disabled.
// GitHub Actions disables it globally; local and other CI runs can opt in explicitly.
pub fn skip_ownership_autofree_tests() bool {
	return os.getenv('GITHUB_ACTIONS') == 'true' || os.getenv('VTEST_SKIP_OWNERSHIP') == '1'
}

// is_ownership_autofree_test reports whether a test file exercises ownership or autofree.
// That is the case when the file is in an `ownership` folder, its name contains `ownership` or
// `autofree`, its `// vtest vflags:` line enables one of these modes, or it has a
// `// vtest ownership` line. Like the other `// vtest` directives, both lines must start at
// the beginning of a line. Flags elsewhere in the source do not count: many tests pass them
// to a compiler only to check how they are parsed or rejected.
pub fn is_ownership_autofree_test(path string) bool {
	normalized_path := path.replace('\\', '/').to_lower()
	name := os.file_name(normalized_path)
	if 'ownership' in normalized_path.split('/') || name.contains('ownership')
		|| name.contains('autofree') {
		return true
	}
	source := os.read_file(path) or { return false }
	for line in source.split_into_lines() {
		if is_ownership_test_directive(line) {
			return true
		}
		if line.starts_with('// vtest vflags:')
			&& flags_enable_ownership_autofree(line.all_after(':').fields()) {
			return true
		}
	}
	return false
}

fn is_ownership_test_directive(line string) bool {
	if !line.starts_with(ownership_test_directive) {
		return false
	}
	rest := line[ownership_test_directive.len..]
	return rest == '' || rest[0] in [` `, `\t`]
}

// flags_enable_ownership_autofree reports whether compiler arguments select the ownership
// compiler, the same way `ownership_compiler_is_required` in cmd/v/v.v does.
fn flags_enable_ownership_autofree(args []string) bool {
	mut define_follows := false
	for arg in args {
		if define_follows {
			if arg.all_before('=') == 'ownership' {
				return true
			}
			define_follows = false
			continue
		}
		if arg in ['-ownership', '--ownership', '-autofree', '-downership'] {
			return true
		}
		define_follows = arg in ['-d', '-define']
	}
	return false
}

@[params]
pub struct FilterVTestConfig {
pub:
	basepath    string
	fix_slashes bool = true
}

// if VTEST_ONLY env var is set, returns tests that match the query
pub fn filter_vtest_only(paths []string, config FilterVTestConfig) []string {
	mut res := []string{}
	patterns := os.getenv('VTEST_ONLY').split(',')
	for relative_path in paths {
		mut file := relative_path
		if config.basepath != '' {
			file = os.join_path_single(config.basepath, file)
		}
		if config.fix_slashes {
			file = file.replace('\\', '/')
		}
		if patterns.len > 0 && patterns.any(file.contains(it)) {
			res << file
		}
	}
	return res
}
