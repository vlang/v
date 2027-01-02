import os

// A function that reads an element of a by-value parameter leaves the caller's
// container intact, also when the caller passes a global.
const ownership_param_element_global_map = "__global g_lists map[string][]int

fn size(lists map[string][]int) int {
	list := lists['k'] or { [0] }
	return list.len
}

fn main() {
	g_lists['k'] = [1, 2, 3]
	println(size(g_lists))
	println(g_lists)
}
"

const ownership_param_element_global_array = "__global g_names []string

fn first_len(names []string) int {
	first := names[0]
	return first.len
}

fn main() {
	g_names = ['a'.repeat(3), 'b'.repeat(3)]
	n := first_len(g_names)
	println(n)
	println(g_names)
}
"

const ownership_param_element_global_return = "__global g_names []string

fn first(names []string) string {
	return names[0]
}

fn main() {
	g_names = ['a'.repeat(3), 'b'.repeat(3)]
	r := first(g_names)
	println(r)
	println(g_names)
}
"

const ownership_param_struct_deref_source = 'struct Box {
	nums []int
}

fn size(b Box) int {
	c := b
	return c.nums.len
}

fn main() {
	box := &Box{[1, 2, 3]}
	println(size(unsafe { *box }))
	other := [7, 7, 7]
	println(box.nums)
	println(other)
}
'

fn test_ownership_by_value_param_element_read() {
	root := os.join_path(os.vtmp_dir(), 'ownership_param_element_global_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	cases := {
		'map':          ownership_param_element_global_map
		'array':        ownership_param_element_global_array
		'array_return': ownership_param_element_global_return
		'struct_deref': ownership_param_struct_deref_source
	}
	expected := {
		'map':          "3\n{'k': [1, 2, 3]}"
		'array':        "3\n['aaa', 'bbb']"
		'array_return': "aaa\n['aaa', 'bbb']"
		'struct_deref': '3\n[1, 2, 3]\n[7, 7, 7]'
	}
	for name, source in cases {
		path := os.join_path(root, '${name}.v')
		os.write_file(path, source)!
		mut args := [@VEXE, '-no-retry-compilation', '-no-memory-limit', '-ownership', '-gc', 'none']
		if name != 'struct_deref' {
			args << '-enable-globals'
		}
		args << 'run'
		args << path
		out := os.exec(args)
		assert out.exit_code == 0, '${name}: ${out.output}'
		assert out.output.trim_space() == expected[name], '${name}: ${out.output}'
	}
}
