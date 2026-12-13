module main

import os

fn static_method_compiler_args() []string {
	mut args := [@VEXE, '-no-retry-compilation']
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-memory-clang' {
			args << ['-d', 'glibc']
		}
	}
	return args
}

fn static_instance_method_project(name string) !string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root)!
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: '${name}' }\n")!
	return root
}

fn write_static_instance_methods(root string, static_first bool, static_public bool, offset int) ! {
	static_visibility := if static_public { 'pub ' } else { '' }
	instance_visibility := if static_public { '' } else { 'pub ' }
	adjustment := if offset == 0 { '' } else { ' + ${offset}' }
	static_method := '${static_visibility}fn MyComponent.draw(value int, label string) int {
	return value + label.len${adjustment}
}
'
	instance_method := '${instance_visibility}fn (w &MyComponent) draw(label string) string {
	return MyComponent.draw(w.value, label).str()
}
'
	methods := if static_first {
		static_method + instance_method
	} else {
		instance_method + static_method
	}
	directory := os.join_path(root, 'src', 'components')
	os.mkdir_all(directory)!
	os.write_file(os.join_path(directory, 'component.v'), 'module components
pub struct MyComponent {
	value int
}
${methods}
pub fn draw_instance() string {
	return MyComponent{value: 10}.draw("instance")
}
')!
}

fn test_imported_static_method_keeps_its_own_signature_and_visibility() {
	root := static_instance_method_project('static_instance_method_public')!
	defer { os.rmdir_all(root) or {} }
	run_flags := $if windows { ['-gc', 'none'] } $else { ['-cc', 'clang', '-gc', 'none'] }
	mut calls := []string{cap: 6}
	for static_first in [false, true] {
		order := if static_first { 'static_first' } else { 'instance_first' }
		order_root := os.join_path(root, order)
		// Give the two packages distinct results so calls through the wrong
		// declaration order fail even when both packages are in the same build.
		offset := if static_first { 100 } else { 0 }
		write_static_instance_methods(order_root, static_first, true, offset)!
		module_path := '${order}.src.components'
		variants := {
			'import ${module_path}':                 'components.MyComponent'
			'import ${module_path} as preview':      'preview.MyComponent'
			'import ${module_path} { MyComponent }': 'MyComponent'
		}
		for i, import_line in variants.keys() {
			type_name := variants[import_line]
			module_name := if import_line.contains(' as ') { 'preview' } else { 'components' }
			case_name := 'check_${order}_${i}'
			calls << '${case_name}()'
			os.write_file(os.join_path(root, '${case_name}.v'), 'module main
${import_line}
fn ${case_name}() {
	assert ${type_name}.draw(10, "preview") == ${17 + offset}
	draw := ${type_name}.draw
	assert draw(20, "callback") == ${28 + offset}
	assert ${module_name}.draw_instance() == "${18 + offset}"
	task := spawn ${type_name}.draw(30, "spawn")
	assert task.wait() == ${35 + offset}
}
')!
		}
	}
	os.write_file(os.join_path(root, 'main.v'), 'module main\nfn main() { ${calls.join('; ')} }\n')!
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...static_method_compiler_args(), ...run_flags, ...flags, 'run', root])
		assert result.exit_code == 0, result.output
	}
}

fn test_static_and_instance_method_privacy_remain_independent() {
	root := static_instance_method_project('static_instance_method_private')!
	defer { os.rmdir_all(root) or {} }
	mut calls := []string{cap: 4}
	mut expected := map[string]string{}
	for static_first in [false, true] {
		order := if static_first { 'static_first' } else { 'instance_first' }
		for static_public in [false, true] {
			member := if static_public { 'instance' } else { 'static' }
			case := '${order}_${member}'
			write_static_instance_methods(os.join_path(root, case), static_first, static_public,
				0)!
			body := if static_public {
				'println(components.MyComponent{}.draw("private"))'
			} else {
				'println(components.MyComponent.draw(10, "private"))'
			}
			os.write_file(os.join_path(root, 'case_${case}.v'), 'module main
import ${case}.src.components
fn check_${case}() {
	${body}
}
')!
			calls << 'check_${case}()'
			expected[case] = if static_public { 'method' } else { 'function' }
		}
	}
	os.write_file(os.join_path(root, 'main.v'), 'fn main() { ${calls.join('; ')} }\n')!
	mut compiler := static_method_compiler_args()
	$if linux && glibc ? {
		if os.getenv('GITHUB_JOB') == 'sanitize-address-clang-without-gc' {
			compiler << '-glibc'
		}
	}
	for flags in [[]string{}, ['-no-parallel']] {
		result := os.exec([...compiler, ...flags, '-check', root])
		assert result.exit_code != 0, result.output
		diagnostics := result.output.split_into_lines().filter(it.contains(': error: '))
		for case, kind in expected {
			assert diagnostics.any(it.contains('case_${case}.v:') && it.contains('error: ${kind} `')
				&& it.contains('components.MyComponent.draw` is private')), '${case}: ${result.output}'
		}
	}
}
