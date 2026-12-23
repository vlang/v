import os
import v.cmdexec
import v.tempname

fn test_ownership_clone_specialization_and_moves() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_ownership_clone_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'main.v')
	out := os.join_path(root, 'program')
	os.write_file(src, 'module main

import sync.arc

// Arc.get() already returns &[]T, so cloning must not take its address again.
fn f() []string {
	a := arc.new(["x", "y"])
	return a.get().clone()
}

fn length(values []string) int {
	return values.len
}

fn check_arc_array_clone() {
	assert f().len == 2
	a := arc.new(["x", "y"])
	assert length(a.get()) == 2
}

// A Drop type that implements IClone can use structural cloning for cloneable fields.
struct Owned implements IClone, Drop {
mut:
	value string
}

fn (mut x Owned) drop() {
	x.value = ""
}

fn check_drop_type_clone() {
	first := Owned{
		value: "hello".to_owned()
	}
	second := first.clone()
	assert first.value == "hello"
	assert second.value == "hello"
}

struct Record implements IClone {
	name string
	arg  ?string
}

// The loop clones each element before binding it so the array keeps its storage.
fn check_array_iteration_clone() {
	records := [Record{
		name: "after-context".to_owned()
		arg:  "5".to_owned()
	}]
	for record in records {
		assert record.name == "after-context"
		assert record.arg or { "" } == "5"
	}
	assert records[0].name == "after-context"
	assert records[0].arg or { "" } == "5"
}

struct Item {
	value int
}

// Captured function literals retain their declared parameter types during checking, so
// generic builtin methods can validate them against the specialized element
// type instead of falling back to `fn (voidptr, voidptr)`.
fn check_captured_sort_compare() {
	reverse := true
	mut items := [Item{value: 1}, Item{value: 2}]
	items.sort_with_compare(fn [reverse] (a &Item, b &Item) int {
		if reverse {
			return b.value - a.value
		}
		return a.value - b.value
	})
	assert items[0].value == 2
}

// A concrete generic interface uses the base runtime box with specialized parameters.
interface CaptureFinder[T] {
	captures_at(mut caps T) bool
}

struct Captures {
mut:
	count int
}

struct Matcher {}

fn (m Matcher) captures_at(mut caps Captures) bool {
	_ = m
	caps.count++
	return true
}

fn captures[T](matcher &CaptureFinder[T], mut caps T) bool {
	return matcher.captures_at(mut caps)
}

fn check_generic_interface_box() {
	matcher := Matcher{}
	mut caps := Captures{}
	assert captures(matcher, mut caps)
	assert caps.count == 1
}

interface Reader {
	value() int
}

struct Borrowed[\'a] {
	value &\'a int
}

fn Borrowed.new[\'a](value &\'a int) Borrowed[\'a] {
	return Borrowed[\'a]{
		value: value
	}
}

fn (borrowed Borrowed[\'a]) value[\'a]() int {
	return *borrowed.value
}

struct Searcher {}

fn (searcher Searcher) search[\'a](reader &\'a Reader) int {
	_ = searcher
	return reader.value()
}

struct Worker[T] {
	value    T
	searcher Searcher
}

fn (worker Worker[T]) run(value &int) int {
	borrowed := Borrowed.new(value)
	return worker.searcher.search(borrowed)
}

// Specialization keeps the implicit reference conversion for borrowed interfaces.
fn check_borrowed_interface_parameter() {
	n := 42
	worker := Worker[int]{
		value: 1
		searcher: Searcher{}
	}
	assert worker.run(&n) == 42
}

struct Inner[T] {
mut:
	value T
}

fn (mut inner Inner[T]) get_mut() &T {
	return &inner.value
}

struct Outer[T] {
mut:
	inner Inner[T]
}

fn (mut outer Outer[T]) inner_mut() &Inner[T] {
	return &outer.inner
}

// Rebuilding local scopes after specialization must preserve mutability.
fn check_chained_mut_receiver() {
	mut outer := Outer[int]{
		inner: Inner[int]{
			value: 42
		}
	}
	value := outer.inner_mut().get_mut()
	assert *value == 42
}

// The drop-before-assign temporary keeps ?string storage after the smartcast.
fn assign_optional_string(input ?string) ?string {
	mut preprocessor := ?string(none)
	if value := input {
		preprocessor = value.clone()
	}
	return preprocessor
}

fn check_optional_assignment() {
	assert (assign_optional_string("hello") or { "none" }) == "hello"
}

struct FieldOwned implements Drop {
	drops &int
}

fn (mut value FieldOwned) drop() {
	unsafe {
		*value.drops += 1
	}
}

struct Holder {
mut:
	value FieldOwned
}

// A second transform of the synthetic store must still drop the replaced field once.
fn check_owned_field_assignment() {
	mut drops := 0
	mut holder := Holder{
		value: FieldOwned{
			drops: &drops
		}
	}
	holder.value = FieldOwned{
		drops: &drops
	}
	assert drops == 1
}

struct CallOwned implements Drop {
mut:
	value string
}

fn (mut value CallOwned) drop() {
	value.value = ""
}

struct Wrapper[T] {
	value T
}

fn wrap[T](value T) Wrapper[T] {
	return Wrapper[T]{
		value: value
	}
}

fn consume[T](first CallOwned, second Wrapper[T]) int {
	return first.value.len + second.value.value.len
}

// A consuming call transfers the aggregate and its owned descendants together.
fn check_consuming_call() {
	first := CallOwned{
		value: "a".to_owned()
	}
	second := CallOwned{
		value: "b".to_owned()
	}
	assert consume(first, wrap(second)) == 2
}

struct MovedValue implements Drop {
mut:
	value string
	drops &int
}

struct BorrowedAggregate {
	tag   rune
	value string
}

struct WrappedOwned {
	value MovedValue
}

fn (mut value MovedValue) drop() {
	unsafe {
		*value.drops += 1
	}
	value.value = ""
}

// Reassigning a moved-from aggregate initializes the source without a stale drop.
fn direct_move(drops &int) {
	mut current := MovedValue{
		value: "old".to_owned()
		drops: drops
	}
	saved := current
	current = MovedValue{
		value: "new".to_owned()
		drops: drops
	}
	unsafe {
		assert *drops == 0
	}
	assert saved.value == "old"
	assert current.value == "new"
}

fn optional_move(drops &int) {
	mut current := MovedValue{
		value: "old".to_owned()
		drops: drops
	}
	mut previous := ?MovedValue(none)
	previous = ?MovedValue(current)
	current = MovedValue{
		value: "new".to_owned()
		drops: drops
	}
	unsafe {
		assert *drops == 0
	}
	if saved := previous {
		assert saved.value == "old"
	}
	assert current.value == "new"
}

fn nested_array_append_move(drops &int) {
	mut outer := [][]MovedValue{}
	mut inner := [MovedValue{
		value: "nested".to_owned()
		drops: drops
	}]
	outer << inner
	inner = []MovedValue{}
	unsafe {
		assert *drops == 0
	}
	assert outer[0][0].value == "nested"
}

fn parse_number(text string) !u64 {
	if text == "" {
		return error("empty")
	}
	return text.u64()
}

fn scalar_result_is_copy(text string) {
	n := parse_number(text) or { 0 }
	copy := n
	assert n == copy
}

fn borrowed_scalar_field_is_copy(value &BorrowedAggregate) string {
	return unsafe { u8(value.tag).ascii_str() }
}

fn wrap_owned(value MovedValue) WrappedOwned {
	return WrappedOwned{
		value: value
	}
}

fn consume_wrapped(value WrappedOwned) bool {
	return value.value.value == "nested call"
}

fn nested_call_moves_source_once(drops &int) {
	value := MovedValue{
		value: "nested call".to_owned()
		drops: drops
	}
	assert consume_wrapped(wrap_owned(value))
}

fn check_moved_aggregate_reassignment() {
	mut direct_drops := 0
	direct_move(&direct_drops)
	assert direct_drops == 2
	mut optional_drops := 0
	optional_move(&optional_drops)
	assert optional_drops == 2
	mut nested_drops := 0
	nested_array_append_move(&nested_drops)
	assert nested_drops == 1
	scalar_result_is_copy("17")
	borrowed := BorrowedAggregate{
		tag: `A`
		value: "owned".to_owned()
	}
	assert borrowed_scalar_field_is_copy(&borrowed) == "A"
	mut nested_call_drops := 0
	nested_call_moves_source_once(&nested_call_drops)
	assert nested_call_drops == 1
}

fn main() {
	check_arc_array_clone()
	check_drop_type_clone()
	check_array_iteration_clone()
	check_captured_sort_compare()
	check_generic_interface_box()
	check_borrowed_interface_parameter()
	check_chained_mut_receiver()
	check_optional_assignment()
	check_owned_field_assignment()
	check_consuming_call()
	check_moved_aggregate_reassignment()
}
') or { panic(err) }
	compile := cmdexec.run_in_merged_with_env(compiler, [src, '-d', 'ownership', '-b', 'c', '-o',
		out], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	run := os.exec([out])
	assert run.exit_code == 0, run.output
}

const ownership_runtime_tests_dir = os.dir(@FILE)
const ownership_runtime_compiler_dir = os.dir(ownership_runtime_tests_dir)
const ownership_runtime_vlib_dir = os.dir(ownership_runtime_compiler_dir)

fn ownership_runtime_bootstrap(root string, suffix string) string {
	source := os.join_path(ownership_runtime_compiler_dir, 'v.v')
	// The runner's standalone driver can build the ownership-enabled overlay.
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3')
	if os.getenv('VFLAGS') == '' && os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(source) {
		return os.real_path(shared)
	}
	// Compile the optional ownership helpers with normal value semantics. The
	// bare frontend permits this bootstrap for either compiler entry point.
	bootstrap := os.join_path(root, 'bootstrap${suffix}')
	build := os.exec([@VEXE, '-no-retry-compilation', '-parallel-cc', '-cc', 'clang', '-gc', 'none',
		'-path', '${ownership_runtime_vlib_dir}|@vlib|@vmodules', '-o', bootstrap, source])
	assert build.exit_code == 0, build.output
	return bootstrap
}

fn test_ownership_checker_runtime_metadata_survives_arena_release() {
	root := os.join_path(os.vtmp_dir(), 'ownership_runtime_metadata_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	suffix := $if windows { '.exe' } $else { '' }
	bootstrap := ownership_runtime_bootstrap(root, suffix)

	overlay_vlib := os.join_path(root, 'vlib')
	overlay_types := os.join_path(overlay_vlib, 'v', 'types')
	os.mkdir_all(overlay_types)!
	os.cp_all(os.join_path(ownership_runtime_compiler_dir, 'types'), overlay_types, false)!
	fixtures := os.join_path(ownership_runtime_tests_dir, 'testdata', 'ownership_runtime_metadata')
	for name in ['drop_queries', 'scoped_metadata', 'storage_queries'] {
		os.write_file(os.join_path(overlay_types, '${name}_runtime.v'), os.read_file(os.join_path(fixtures, '${name}.vv'))!)!
	}
	os.write_file(os.join_path(overlay_types, 'ownership_runtime_runner.v'), 'module types

pub fn run_runtime_tests() {
	test_ownership_drop_queries_do_not_cache_cycle_truncated_children()
	test_ownership_drop_queries_distinguish_type_variants_and_generic_contexts()
	test_ownership_drop_queries_are_invalidated_after_collection()
	test_ownership_drop_queries_are_private_to_the_function_and_worker()
	test_ownership_drop_name_collection_keeps_all_destructors()
	test_ownership_observation_views_keep_parent_state_private()
	test_ownership_results_survive_batch_arena_release()
	test_storage_query_results_survive_nested_arena_release()
	test_storage_query_views_isolate_types_and_share_symbols()
	test_storage_query_views_preserve_cold_declaration_lookups()
	test_complete_empty_summaries_remove_only_their_own_guard()
	println("runtime metadata assertions passed")
}
')!
	entry := os.join_path(root, 'cmd', 'v', 'v.v')
	os.mkdir_all(os.dir(entry))!
	os.write_file(entry, 'module main

import v.types

fn main() { types.run_runtime_tests() }
')!
	executable := os.join_path(root, 'runtime_metadata${suffix}')
	compiled := os.exec([bootstrap, '-no-retry-compilation', '-parallel-cc', '-cc', 'clang', '-d',
		'ownership', '-prealloc', '-path',
		'${overlay_vlib}|${ownership_runtime_vlib_dir}|@vlib|@vmodules', '-o', executable, entry])
	assert compiled.exit_code == 0, compiled.output
	result := os.exec([executable])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space() == 'runtime metadata assertions passed', result.output
}

// Regression test for the `x = f(mut x)` use-after-free.
//
// When a call takes `x` by mutable reference, mutates its owned (heap) storage
// in place, and returns (a copy of) `x`, the assignment `x = f(mut x)` must NOT
// drop `x` before the assignment: the returned value aliases `x`'s heap buffer,
// so dropping first frees storage the result still points at. This reproduced as
// corrupted array contents (e.g. `2043 0 3 4` instead of `1 2 3 4`) and, in the
// ripgrep port's literal extractor (`seq = ex.cross(seq, ...)`), as a crash.

fn test_self_reassign_preserves_owned_storage() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_self_reassign_${tempname.unique_token()}')
	os.mkdir(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	src := os.join_path(root, 'v_self_reassign.v')
	os.write_file(src, 'struct Bag implements IClone {
mut:
	items []int
}

fn (b &Bag) clone() Bag {
	return Bag{ items: b.items.clone() }
}

fn combine(mut a Bag, mut b Bag) Bag {
	for x in b.items {
		a.items << x
	}
	return a
}

fn check_bag() {
	mut acc := Bag{ items: [1, 2] }
	mut other := Bag{ items: [3, 4] }
	acc = combine(mut acc, mut other)
	assert acc.items.len == 4
	assert acc.items[0] == 1
	assert acc.items[1] == 2
	assert acc.items[2] == 3
	assert acc.items[3] == 4
	println("bag")
}

struct Lit implements IClone {
mut:
	bytes []u8
}

fn (l &Lit) clone() Lit {
	return Lit{ bytes: l.bytes.clone() }
}

struct Seq implements IClone {
mut:
	lits []Lit
}

fn (s &Seq) clone() Seq {
	mut out := []Lit{cap: s.lits.len}
	for l in s.lits {
		out << l.clone()
	}
	return Seq{ lits: out }
}

fn grow(mut s Seq, b u8) Seq {
	mut fresh := []u8{}
	fresh << b
	s.lits << Lit{ bytes: fresh }
	return s
}

fn check_nested() {
	mut seq := Seq{ lits: [] }
	seq = grow(mut seq, `a`)
	seq = grow(mut seq, `b`)
	seq = grow(mut seq, `c`)
	assert seq.lits.len == 3
	assert seq.lits[0].bytes[0] == `a`
	assert seq.lits[1].bytes[0] == `b`
	assert seq.lits[2].bytes[0] == `c`
	println("nested")
}

fn main() {
	check_bag()
	check_nested()
}
') or { panic(err) }
	bin := os.join_path(root, 'v_self_reassign')
	compile := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-b',
		'c', '-o', bin, src], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert compile.exit_code == 0, compile.output
	assert !compile.output.contains('C compilation failed'), compile.output
	run := os.exec([bin])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space().split_into_lines() == ['bag', 'nested'], run.output
}

fn test_copyable_optional_can_be_read_and_assigned_repeatedly() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v3_ownership_optional_copy_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v3_ownership_optional_copy_input.v')
	os.write_file(source,
		"struct Cursor {\nmut:\n\tprevious ?rune\n}\n\nfn (mut cursor Cursor) replace(value ?rune) ?rune {\n\told := cursor.previous\n\tcursor.previous = value\n\treturn old\n}\n\nfn main() {\n\tmut cursor := Cursor{previous: rune(`a`)}\n\tfirst := cursor.previous\n\tassert first? == `a`\n\tassert cursor.previous? == `a`\n\tassert cursor.replace(rune(`b`))? == `a`\n\tassert cursor.previous? == `b`\n\tprintln('ok')\n}\n") or {
		panic(err)
	}
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}

fn test_owned_optional_array_overwrite_wraps_cloned_payload() {
	shared := os.getenv('V3_TEST_UNIT_SHARED_V3_OWNERSHIP')
	v_src := os.join_path(os.dir(@FILE), '../v.v')
	compiler := if os.is_file(shared) && os.is_executable(shared)
		&& os.real_path(os.getenv('V3_TEST_UNIT_V3_SRC')) == os.real_path(v_src) {
		os.real_path(shared)
	} else {
		@VEXE
	}
	root := os.join_path(os.vtmp_dir(), 'v_optional_array_overwrite_${tempname.unique_token()}')
	os.mkdir(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'v_optional_array_overwrite_input.v')
	os.write_file(source,
		"struct Holder {\nmut:\n\tvalue ?[]u8\n\tseparator_value ?[]u8\n}\n\nfn (mut holder Holder) set(value ?[]u8) {\n\tif bytes := value {\n\t\tholder.value = bytes.clone()\n\t} else {\n\t\tholder.value = none\n\t}\n}\n\nfn (mut holder Holder) separator(separator ?[]u8) {\n\tif sep := separator {\n\t\tholder.separator_value = sep.clone()\n\t} else {\n\t\tholder.separator_value = none\n\t}\n}\n\nfn main() {\n\tmut holder := Holder{}\n\tholder.set([u8(4), 2])\n\tassert holder.value? == [u8(4), 2]\n\tholder.separator([u8(5), 3])\n\tassert holder.separator_value? == [u8(5), 3]\n\tprintln('ok')\n}\n")!
	out := cmdexec.run_in_merged_with_env(compiler, ['-ownership', '-d', 'ownership', '-no-parallel',
		'run', source], '', {
		'VFLAGS':               ''
		'VTOOLS_CACHE_VERBOSE': ''
	})
	assert out.exit_code == 0, out.output
	assert out.output.trim_space() == 'ok', out.output
}

const ownership_filter_block_drop_source = "fn inner_block(words []string) int {
	mut total := 0
	{
		local := 'loc'.repeat(words.len)
		f := words.filter(it.contains('a'))
		total = f.len + local.len
	}
	return total
}

fn main() {
	words := ['abc'.clone(), 'de'.clone(), 'fah'.clone()]
	println(inner_block(words.clone()))
}
"

// The branch generated for `.filter()` must not take the scope-exit cleanup of the
// enclosing block, which would free `local` once per selected element.
fn test_ownership_filter_branch_keeps_block_cleanup_after_the_loop() {
	root := os.join_path(os.vtmp_dir(), 'ownership_filter_block_drop_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, ownership_filter_block_drop_source)!
	modes := [['-no-parallel'], []string{}]
	mut jobs := []thread os.Result{}
	for i, mode in modes {
		output := os.join_path(root, 'program_${i}')
		jobs << spawn os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-ownership', '-gc',
			'none', ...mode, '-o', output, 'run', source])
	}
	for i, out in jobs.wait() {
		mode := modes[i]
		assert out.exit_code == 0, '${mode}: ${out.output}'
		assert !out.output.contains('double string.free()'), '${mode}: ${out.output}'
		assert out.output.trim_space() == '11', '${mode}: ${out.output}'
	}
}
