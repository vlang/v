import arrays.parallel
import os

const clone_value_receiver_source = 'struct Page {
mut:
 data []u8
}
struct Envelope {
 page Page
}
fn (p Page) dup() Page {
 return Page{data: p.data.clone()}
}
fn nested_copy(e Envelope) []u8 {
 return e.page.data.clone()
}
fn retained_header(p Page) &[]u8 {
 return &p.data
}
fn cloned_pointers(value int) []&int {
 local := value
 pointers := [&local]
 return pointers.clone()
}
fn main() {
 page := Page{data: [u8(1), 2, 3]}
 mut copy := page.dup()
 copy.data[0] = 9
 assert page.data[0] == 1
 assert copy.data == [u8(9), 2, 3]
 assert nested_copy(Envelope{page: page}) == page.data
 header := retained_header(page)
 assert header.len == 3
 pointers := cloned_pointers(23)
 assert *pointers[0] == 23
 println("clone receiver ok")
}
'

fn clone_receiver_function_body(code string, headers []string, name string) string {
	marker := '${name}('
	for line in headers {
		if line.contains(marker) {
			return code.all_after(line).all_before('\n}')
		}
	}
	assert false, 'missing generated function ${name}'
	return ''
}

fn test_autofree_builtin_array_clone_does_not_heap_copy_the_receiver() {
	root := os.join_path(os.vtmp_dir(), 'autofree_clone_value_receiver_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, clone_value_receiver_source)!
	modes := [['-no-parallel'], []string{}]
	mut commands := [][]string{}
	mut generated := []string{}
	for i, mode in modes {
		flags := ['-no-retry-compilation', '-autofree', '-gc', 'none', ...mode]
		c_path := os.join_path(root, 'generated_${i}.c')
		output := os.join_path(root, 'program_${i}')
		generated << c_path
		commands << [@VEXE, ...flags, '-o', c_path, source]
		commands << [@VEXE, ...flags, '-o', output, 'run', source]
	}
	results := parallel.amap(commands, fn (args []string) os.Result {
		return os.exec(args)
	}, workers: 4)
	for i, mode in modes {
		built := results[2 * i]
		assert built.exit_code == 0, built.output
		code := os.read_file(generated[i])!
		headers := code.split_into_lines().filter(!it.starts_with('\t') && it.ends_with(' {'))
		for name in ['Page_dup', 'nested_copy'] {
			body := clone_receiver_function_body(code, headers, name)
			assert !body.contains('memdup('), '${mode} ${name}: ${body}'
			assert !body.contains('__heap_value_param'), '${mode} ${name}: ${body}'
		}
		for name in ['retained_header', 'cloned_pointers'] {
			body := clone_receiver_function_body(code, headers, name)
			assert body.contains('memdup('), '${mode} ${name}: ${body}'
		}
		ran := results[2 * i + 1]
		assert ran.exit_code == 0, ran.output
		assert ran.output.contains('clone receiver ok'), ran.output
	}
}
