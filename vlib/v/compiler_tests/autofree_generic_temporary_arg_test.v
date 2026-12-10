import os

const autofree_generic_temporary_arg_source = 'import strings
struct Name { a string }
struct Store { mut: names []Name }
fn (mut store Store) keep[T](value T) int {
 store.names << Name{a: value.a.clone()}
 return store.names.len
}
fn (mut store Store) keep_name(value Name) int {
 store.names << Name{a: value.a.clone()}
 return store.names.len
}
fn make(value string) Name { return Name{value.repeat(2)} }
fn exercise_generic() {
 mut store := Store{}
 assert store.keep(make("a")) == 1
 assert store.names[0].a == "aa"
}
fn ordinary() {
 mut store := Store{}
 assert store.keep_name(make("b")) == 1
 assert store.names[0].a == "bb"
}
fn named() {
 mut store := Store{}
 value := make("c")
 assert store.keep(value) == 1
 assert value.a == "cc"
 assert store.names[0].a == "cc"
}
fn identity(value Name) Name { return value }
fn returned() {
 value := identity(make("d"))
 assert value.a == "dd"
}
struct Retained { mut: text string }
fn retain(value Name, mut destination Retained) {
 unsafe { destination.text = value.a }
}
fn retained() {
 mut destination := Retained{}
 retain(make("f"), mut destination)
 assert destination.text == "ff"
}
fn left_argument() int { eprintln("LEFT"); return 1 }
fn right_argument() Name { eprintln("RIGHT"); return make("g") }
fn (mut store Store) keep_ordered[T](index int, value T) int {
 store.names << Name{a: value.a.clone()}
 return index + store.names.len
}
fn ordered() {
 mut store := Store{}
 assert store.keep_ordered(left_argument(), right_argument()) == 2
 assert store.names[0].a == "gg"
}
fn skipped() {
 mut store := Store{}
 if false && store.keep(make("e")) == 1 { assert false }
 assert store.names.len == 0
}
fn string_length(value string) int { return value.len }
fn read_length() {
 assert string_length("length".clone()) == 6
}
fn builtin_borrow() {
 mut builder := strings.new_builder(32)
 builder.write_string("borrow".clone())
 builder.write_string2("one".clone(), "two".clone())
 assert builder.len == 12
 unsafe { builder.free() }
}
fn callback(value []int) []int { return value.clone() }
fn identity_array(value []int) []int { return value }
fn array_length(value []int) int { return value.len }
fn argument_callback(callback fn ([]int) []int) {
 values := [1, 2]
 assert array_length(callback(values)) == 2
 assert values[0] == 1
}
fn sink(value string) string { return value.clone() }
fn identity_string(value string) string { return value }
fn callee_callback(sink fn (string) string) {
 value := sink("shadow".clone())
 assert value == "shadow"
}
fn main() {
 eprintln("BEGIN argument_callback")
 argument_callback(identity_array)
 eprintln("END argument_callback")
 eprintln("BEGIN callee_callback")
 callee_callback(identity_string)
 eprintln("END callee_callback")
 eprintln("BEGIN generic")
 exercise_generic()
 eprintln("END generic")
 eprintln("BEGIN ordinary")
 ordinary()
 eprintln("END ordinary")
 eprintln("BEGIN named")
 named()
 eprintln("END named")
 eprintln("BEGIN returned")
 returned()
 eprintln("END returned")
 eprintln("BEGIN retained")
 retained()
 eprintln("END retained")
 eprintln("BEGIN ordered")
 ordered()
 eprintln("END ordered")
 eprintln("BEGIN read")
 read_length()
 eprintln("END read")
 eprintln("BEGIN builtin")
 builtin_borrow()
 eprintln("END builtin")
 eprintln("BEGIN skipped")
 skipped()
 eprintln("END skipped")
}
'

fn test_autofree_releases_borrowed_fresh_arguments_after_generic_calls() {
	root := os.join_path(os.vtmp_dir(), 'autofree_generic_arg_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_generic_temporary_arg_source)!
	for mode in [['-no-parallel'], []string{}] {
		out := os.exec([@VEXE, '-b', 'c', '-nocache', '-autofree', '-gc', 'none', '-d', 'trace_free',
			...mode, 'run', source])
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert out.output.contains('LEFT\nRIGHT\n'), out.output
		for region, expected in {
			'generic':           3
			'ordinary':          3
			'named':             3
			'returned':          1
			'skipped':           0
			'builtin':           4
			'read':              1
			'retained':          1
			'ordered':           3
			'argument_callback': 1
			'callee_callback':   1
		} {
			trace := out.output.all_after('BEGIN ${region}\n').all_before('END ${region}\n')
			assert trace.count('free ptr:') == expected, '${mode} ${region}: ${out.output}'
		}
	}
}
