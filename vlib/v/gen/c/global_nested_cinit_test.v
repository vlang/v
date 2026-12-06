module main

import os

fn test_static_nested_struct_initializers_use_braces() {
	root := os.join_path(os.vtmp_dir(), 'nested_cinit_${os.getpid()}')
	os.mkdir_all(root)!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	c_file := os.join_path(root, 'main.c')
	os.write_file(source, 'struct Inner {
	number int
}

struct Outer {
	inner Inner = Inner{number: 7}
	count int
}

@[cinit]
__global (
	named = Outer{inner: Inner{number: 5}, count: 1}
	positional = Outer{Inner{number: 6}, 2}
	defaulted = Outer{}
)

fn make_value() Outer {
	return Outer{inner: Inner{number: 9}}
}

fn main() {
	assert named.inner.number == 5
	assert named.count == 1
	assert positional.inner.number == 6
	assert positional.count == 2
	assert defaulted.inner.number == 7
	assert make_value().inner.number == 9
}
')!
	generated := os.exec([@VEXE, '-enable-globals', '-cc', 'gcc', '-o', c_file, source])
	assert generated.exit_code == 0, generated.output
	code := os.read_file(c_file)!
	for global_name in ['named', 'positional', 'defaulted'] {
		line := code.split_into_lines().filter(it.contains(' ${global_name} = ')).first()
		assert line.contains(' = {'), line
		assert !line.contains('(main__Inner){'), line
	}
	assert code.contains('(main__Outer){'), 'ordinary struct expressions must keep their type'
	$if linux {
		for cc in ['gcc', 'clang'] {
			result := os.exec([@VEXE, '-enable-globals', '-cc', cc, 'run', source])
			assert result.exit_code == 0, result.output
		}
	}
}
