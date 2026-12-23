module amd64

import os
import v.util.vtest.native_fixture

const bounds_test_compiler = os.join_path(os.vtmp_dir(), 'amd64_bounds_compiler_${os.getpid()}')

fn testsuite_end() {
	os.rm(bounds_test_compiler) or {}
}

fn test_amd64_bounds_checks() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_bounds_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'bounds.v')
		binary := os.join_path(root, 'bounds')
		cases := [
			['a := [10, 20, 30]', 'println(a[idx(5)])', 'array.get: index out of range (i,a.len):5, 3'],
			['a := [10, 20, 30]!', 'println(a[idx(3)])',
				'fixed array index out of range (index: 3, len: 3)'],
			["a := 'abc'", 'println(a[idx(3)])', 'string index out of range(idx,s.len):3, 3'],
		]
		for i, c in cases {
			os.write_file(source, '@[noinline]\nfn idx(x int) int { return x }\nfn main() {\n\t${c[0]}\n\t${c[1]}\n}\n')!
			mut args := [@VEXE, '-gc', 'none', '-nocache', '-b', 'amd64']
			if i == 0 {
				args << '-prod'
			}
			args << ['-o', binary, source]
			compiled := native_fixture.run('amd64', @VEXE, bounds_test_compiler, args)
			assert compiled.exit_code == 0, compiled.output
			result := os.exec([binary])
			assert result.exit_code == 1, result.output
			assert result.output.contains(c[2]), result.output
		}
	}
}

fn test_amd64_checked_unsafe_bounds_checks() {
	$if linux && amd64 {
		root := os.join_path(os.vtmp_dir(), 'amd64_checked_bounds_${os.getpid()}')
		os.mkdir_all(root)!
		defer {
			os.rmdir_all(root) or {}
		}
		source := os.join_path(root, 'checked_bounds.v')
		binary := os.join_path(root, 'checked_bounds')
		plain := os.join_path(root, 'checked_bounds_plain')
		cases := [
			['a := [10, 20, 30]', 'println(unsafe { a[idx(5)] })',
				'array.get: index out of range (i,a.len):5, 3'],
			['a := [10, 20, 30]!', 'println(unsafe { a[idx(3)] })',
				'fixed array index out of range (index: 3, len: 3)'],
			["a := 'abc'", 'println(unsafe { a[idx(3)] })', 'string index out of range(idx,s.len):3, 3'],
		]
		for c in cases {
			os.write_file(source, '@[noinline]\nfn idx(x int) int { return x }\nfn main() {\n\t${c[0]}\n\t${c[1]}\n}\n')!
			args := [@VEXE, '-gc', 'none', '-nocache', '-b', 'amd64']
			mut checked_args := args.clone()
			checked_args << ['-checked-unsafe', '-o', binary, source]
			compiled := native_fixture.run('amd64', @VEXE, bounds_test_compiler, checked_args)
			assert compiled.exit_code == 0, compiled.output
			result := os.exec([binary])
			assert result.exit_code == 1, result.output
			assert result.output.contains(c[2]), result.output
			// Without the flag the same program runs: the check is what fails.
			mut plain_args := args.clone()
			plain_args << ['-o', plain, source]
			plain_compiled := native_fixture.run('amd64', @VEXE, bounds_test_compiler, plain_args)
			assert plain_compiled.exit_code == 0, plain_compiled.output
			plain_result := os.exec([plain])
			assert plain_result.exit_code == 0, plain_result.output
		}
	}
}
