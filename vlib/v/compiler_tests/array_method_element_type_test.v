import os

const array_method_root = os.join_path(os.vtmp_dir(), 'array_method_elements_${os.getpid()}')

fn testsuite_begin() {
	os.mkdir(array_method_root) or { panic(err) }
}

fn testsuite_end() {
	os.rmdir_all(array_method_root) or {}
}

fn build_array_method_program(name string, source string) !os.Result {
	file := os.join_path(array_method_root, '${name}.v')
	os.write_file(file, source)!
	return os.exec([@VEXE, '-o', os.join_path(array_method_root, name), file])
}

fn run_array_method_program(name string, source string) !string {
	result := build_array_method_program(name, source)!
	assert result.exit_code == 0, result.output
	binary := os.join_path(array_method_root, name + $if windows { '.exe' } $else { '' })
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
	return run.output.trim_space()
}

fn test_bytestr_and_join_need_their_element_type() {
	// Direct errors stop the checker before it reaches generic instantiations.
	direct := build_array_method_program('direct', 'fn main() {
	println([`a`, `b`].bytestr())
	println([true].map(if it { `1` } else { `0` }).bytestr())
	println([1, 2].join(","))
}
')!
	assert direct.exit_code != 0, direct.output
	assert !direct.output.contains('C compilation error'), direct.output
	errors := direct.output.split_into_lines().filter(it.contains(': error: '))
	for i, method in ['bytestr', 'bytestr', 'join'] {
		assert errors.any(it.contains('direct.v:${i + 2}:') && it.all_after(': error: ').contains(method)), direct.output
	}

	// Distinct receiver names identify the two generic join errors without source spans.
	generic := build_array_method_program('generic', 'fn pick_bytes[T](a []T) string {
	return a.bytestr()
}

fn pick_strings[T](items []T) string {
	return items.join(",")
}

fn pick_array[T](values T) string {
	return values.join(",")
}

struct S[T] {
	items []T
}

fn (s S[T]) all() string {
	return s.items.join(",")
}

fn main() {
	println(pick_bytes([1]))
	println(pick_strings([1]))
	println(pick_array([1, 2]))
	println(S[int]{
		items: [1]
	}.all())
}
')!
	assert generic.exit_code != 0, generic.output
	assert !generic.output.contains('C compilation error'), generic.output
	for method in ['a.bytestr', 'items.join', 'values.join', '[]int.join'] {
		assert generic.output.contains('`${method}`'), generic.output
	}
}

fn test_bytestr_and_join_keep_working_on_their_element_type() {
	output := run_array_method_program('valid', 'type Byte = u8
type Str = string

fn pick_bytes[T](a []T) string {
	return a.bytestr()
}

fn pick_strings[T](a []T) string {
	return a.join(",")
}

fn pick_alias[T](a []T) string {
	return a.join(",")
}

fn main() {
	println([u8(97)].bytestr())
	println(["a", "b"].join(","))
	println([Byte(97)].map(u8(it)).bytestr())
	println(pick_bytes([u8(97)]))
	println(pick_strings(["a"]))
	println(pick_alias([Str("a")]))
}
')!
	assert output.split_into_lines() == ['a', 'a,b', 'a', 'a', 'a', 'a'], output
}

fn test_generic_join_calls_the_method_of_an_array_alias() {
	source := 'type Ints = []int\n\nfn (a Ints) join(sep string) string {\n\treturn "ints" + sep\n}\n\nfn pick[T](a T) string {\n\treturn a.join(",")\n}\n\nfn main() {\n\tprintln(pick(Ints([1])))\n}\n'
	output := run_array_method_program('generic_alias_method', source)!
	assert output == 'ints,'
}

type JoinValue = f64 | int | string

fn join_identity[T](a []T) string {
	return a.map(it).join('')
}

fn join_identity_variadic[T](args ...T) string {
	return args.map(it).join('')
}

fn join_strings[T](a []T) string {
	return a.map(it.str()).join(',')
}

fn join_strings_variadic[T](args ...T) string {
	return args.map(it.str()).join(',')
}

fn test_generic_map_join_uses_the_mapped_element_type() {
	assert join_identity(['a', 'b']) == 'ab'
	assert join_identity_variadic('a', 'b') == 'ab'
	assert join_strings([1, 2]) == '1,2'
	assert join_strings([1.5, 2.5]) == '1.5,2.5'
	assert join_strings(['a', 'b']) == 'a,b'
	assert join_strings([JoinValue(1), JoinValue(1.5), JoinValue('a')]) == "JoinValue(1),JoinValue(1.5),JoinValue('a')"
	assert join_strings_variadic(1, 2) == '1,2'
	assert join_strings_variadic(1.5, 2.5) == '1.5,2.5'
	assert join_strings_variadic('a', 'b') == 'a,b'
	assert join_strings_variadic[JoinValue](1, 1.5, 'a') == "JoinValue(1),JoinValue(1.5),JoinValue('a')"
}
