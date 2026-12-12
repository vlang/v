import os
import v.cmdexec

const vexe = @VEXE

fn test_skip_unused_prunes_generic_instantiations_and_keeps_runtime_dependencies() {
	root := os.join_path(os.vtmp_dir(), 'v_skip_unused_generic_instantiations_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'route'))!
	defer {
		os.rmdir_all(root) or {}
	}
	source := os.join_path(root, 'main.v')
	pruning_program := 'module main

import route

fn new[T]() map[u8]T {
	x := map[u8]T{}
	return x
}

fn not_used_fn() map[u8]int {
	x := new[int]()
	return x
}

fn main() {
	println(route.used())
	x := new[u32]()
	assert x.len == 0
}
'
	decoder := os.join_path(root, 'route', 'decoder.v')
	os.write_file(decoder, 'module route
import json2
struct Unused { value int }
pub fn decode_unused(raw string) {
	_ := json2.decode[Unused](raw) or { return }
}
')!
	os.write_file(os.join_path(root, 'route', 'route.v'), 'module route
fn identity[T](value T) T { return value }
pub fn used() u32 {
	callback := identity[u32]
	return callback(42)
}
pub fn unused() string {
	callback := identity[string]
	return callback("unused")
}
')!
	// Keep the route decoder unreachable while exercising a different decoder.
	program := pruning_program.replace_once('import route\n',
		'import route\nimport crypto.subtle\nimport json2\nimport math.big\nimport time\n').replace_once('fn main() {\n',
		'fn main() {\n\tif arguments().len > 1 {\n\t\tcheck_generic_dependencies()\n\t\treturn\n\t}\n').replace_once('assert x.len == 0\n}',
		'assert x.len == 0\n\tcheck_runtime_dependencies()\n}') + '\n' +
		runtime_dependency_functions() + '\n' + generic_dependency_functions()
	os.write_file(source, program)!
	binary := os.join_path(root, 'app' + $if windows { '.exe' } $else { '' })
	mut build_args := ['-w', '-d', 'no_backtrace', '-keepc']
	$if linux {
		job := os.getenv('GITHUB_JOB')
		if job == 'sanitize-memory-clang' {
			// Use the Ubuntu shard's GC mode and libc and omit the signal handler.
			build_args << ['-gc', 'none', '-d', 'glibc', '-d', 'no_segfault_handler']
		} else if job == 'sanitize-address-clang-without-gc' {
			build_args << ['-gc', 'none']
			$if glibc ? {
				build_args << '-glibc'
			}
		}
	}
	build_args << ['-o', binary, source]
	build := cmdexec.run_in_merged_with_env(vexe, build_args,
		os.getwd(), {
			'VTMP': root
		})
	assert build.exit_code == 0, build.output
	run := os.exec([binary])
	assert run.exit_code == 0, run.output
	assert run.output.replace('\r\n', '\n').trim_space() == '42\ntrue\nx 2024\nt', run.output
	compiled := read_retained_c(root)!
	// The interface extension and struct method have the same name. The embedded
	// optional payload's decoder is reached through comptime `$for field`.
	assert compiled.contains('Elem__equal(')
	assert compiled.contains('json2__decode_struct_key_T_')
	assert compiled.contains('json2__check_required_struct_fields_T_')
	os.write_file(source, pruning_program)!
	serial := os.exec([vexe, '-w', '-no-parallel', '-o', '-', source])
	assert serial.exit_code == 0, serial.output
	for generated in [compiled, serial.output] {
		// Match the specialization suffix so backend-specific prefixes can vary.
		assert generated.contains('new_T_u32('), generated
		assert !generated.contains('new_T_int('), generated
		assert generated.contains('route__used('), generated
		assert !generated.contains('route__decode_unused('), generated
		assert !generated.contains('json2__decode_T_route__Unused('), generated
	}
	assert compiled.contains('route__identity_T_u32(')
	assert !compiled.contains('route__unused(')
	assert !compiled.contains('route__identity_T_string(')

	// The unpruned comparison exercises the imported function values.
	os.rm(decoder)!
	unpruned := os.exec([vexe, '-w', '-no-skip-unused', '-o', '-', source])
	assert unpruned.exit_code == 0, unpruned.output
	assert unpruned.output.contains('route__identity_T_u32(')
	assert unpruned.output.contains('route__unused(')
	assert unpruned.output.contains('route__identity_T_string(')
}

fn read_retained_c(root string) !string {
	kept := os.ls(root)!.filter(it.ends_with('.tmp.c'))
	assert kept.len == 1, 'expected one retained C file in ${root}, got ${kept}'
	return os.read_file(os.join_path(root, kept[0]))
}

fn runtime_dependency_functions() string {
	return [
		'interface Elem {}',
		'',
		'struct Thing {}',
		'',
		'struct Holder {',
		'\titems []Elem',
		'}',
		'',
		'fn (el Elem) equal(_ Elem) bool {',
		'\treturn true',
		'}',
		'',
		'fn (t Thing) equal(_ Thing) bool {',
		'\treturn subtle.constant_time_compare([u8(1)], [u8(1)]) == 1',
		'}',
		'',
		'fn (h Holder) ok() bool {',
		'\tfor i, item in h.items {',
		'\t\tfor j, obj in h.items {',
		'\t\t\tif i == j {',
		'\t\t\t\treturn item.equal(obj)',
		'\t\t\t}',
		'\t\t}',
		'\t}',
		'\treturn false',
		'}',
		'',
		'fn check_interface_extension() {',
		'\th := Holder{items: [Elem(Thing{}), Elem(Thing{})]}',
		'\tprintln(h.ok())',
		'}',
		'',
		'// The mutable interface call must keep the method and its helper (#27404).',
		'interface Visitor {',
		'\tvisit()',
		'}',
		'',
		'struct Han {',
		'mut:',
		'\tn int',
		'}',
		'',
		'fn helper(s string) {',
		'\tprintln(s)',
		'}',
		'',
		'fn (mut h Han) visit() {',
		"\thelper('t')",
		'}',
		'',
		'fn run(mut v Visitor) {',
		'\tv.visit()',
		'}',
		'',
		'fn check_mutable_interface_dispatch() {',
		'\tmut h := Han{}',
		'\trun(mut h)',
		'}',
		'',
		'struct Meta {',
		'\tcreated_at ?time.Time',
		'}',
		'',
		'struct Req {',
		'\tMeta',
		'\tname string',
		'}',
		'',
		'fn check_embedded_decode() {',
		'\tmissing := json2.decode[Req](\'{"name":"x"}\') or { panic(err) }',
		'\tassert missing.name == "x"',
		'\tassert missing.created_at == none',
		'\tr := json2.decode[Req](\'{"name":"x","created_at":"2024-01-02T03:04:05.000Z"}\') or { panic(err) }',
		"\tcreated := r.created_at or { panic('created_at was not decoded') }",
		"\tprintln('\${r.name} \${created.year}')",
		'}',
		'',
		'fn check_runtime_dependencies() {',
		'\tcheck_interface_extension()',
		'\tcheck_embedded_decode()',
		'\tcheck_mutable_interface_dispatch()',
		'}',
	].join('\n')
}

// The shared executable links these compile-only probes. Its usual run covers
// the runtime dependency checks above.
fn generic_dependency_functions() string {
	// The offsetof expressions keep the referenced layouts (#27283).
	// The big-integer iterator needs its own next despite the direct int call (#27147).
	return [
		'struct GenericHolder[T] {',
		'\tdata []T',
		'}',
		'',
		'fn (h &GenericHolder[T]) nmap[T](others []&GenericHolder[T], f fn ([]T) T) T {',
		'\treturn f([h.data[0], others[0].data[0]])',
		'}',
		'',
		'fn (a &GenericHolder[T]) subtract[T](b &GenericHolder[T]) T {',
		'\treturn a.nmap([b], fn [T] (xs []T) T {',
		'\t\tx := xs[0]',
		'\t\ty := xs[1]',
		'\t\t$if T is string {',
		"\t\t\treturn x.replace(y, '')",
		'\t\t} $else {',
		'\t\t\treturn x - y',
		'\t\t}',
		'\t})',
		'}',
		'',
		'fn unused_string() {',
		"\ta := &GenericHolder[string]{data: ['abc']}",
		"\tb := &GenericHolder[string]{data: ['b']}",
		'\tprintln(a.subtract(b))',
		'}',
		'',
		'struct Box[T] {',
		'\ta int',
		'\tb T',
		'}',
		'',
		'fn off[T]() u32 {',
		'\treturn __offsetof(Box[T], b)',
		'}',
		'',
		'struct Range[T] {',
		'\tstart T',
		'\tend   T',
		'\tstep  T',
		'mut:',
		'\tcur T',
		'}',
		'',
		'pub fn (mut r Range[T]) next() ?T {',
		'\tif r.cur > r.end {',
		'\t\treturn none',
		'\t}',
		'\tdefer { r.cur += r.step }',
		'\treturn r.cur',
		'}',
		'',
		'pub fn (mut r Range[T]) reset() {',
		'\tr.cur = r.start',
		'}',
		'',
		'pub fn range[T](start T, end T, step T) Range[T] {',
		'\treturn Range[T]{start: start, end: end, step: step, cur: start}',
		'}',
		'',
		'fn check_generic_dependencies() {',
		'\ta := &GenericHolder[int]{data: [1]}',
		'\tb := &GenericHolder[int]{data: [2]}',
		'\tprintln(a.subtract(b))',
		'\tprintln(off[int]())',
		'\tprintln(off[string]())',
		'\tmut iter := range(0, 5, 1)',
		'\titer.reset()',
		'\titer.next()',
		'\tend := big.integer_from_int(3)',
		'\tfor i in range[big.Integer](big.zero_int, end, big.one_int) {',
		'\t\tprintln(i)',
		'\t}',
		'}',
	].join('\n')
}
