import os
import v.cmdexec
import v.tempname

// An error in an earlier compiler phase can prevent later diagnostics.
enum AllocatorBatch {
	standalone
	declarations
	calls
	generic_calls
	allocations
}

struct MandatoryAllocatorCase {
	batch    AllocatorBatch
	name     string
	source   string
	accepted bool
	strict   bool = true
}

fn allocator_test_dir(name string) !string {
	root := os.join_path(os.vtmp_dir(), 'mandatory_allocator_${name}_${tempname.unique_token()}')
	os.mkdir_all(root)!
	return root
}

fn test_mandatory_allocator_contracts_in_build_and_check() {
	root := allocator_test_dir('contracts')!
	defer { os.rmdir_all(root) or {} }
	cases := [
		MandatoryAllocatorCase{
			name:     'scalar_recursion'
			accepted: true
			source:   'fn sum(n int) int { if n == 0 { return 0 }; return n + sum(n - 1) }
fn main() { if sum(5) != 15 { panic("wrong sum") } }
'
		},
		// Check the valid forwarding forms together.
		MandatoryAllocatorCase{
			name:     'allocator_forwarding'
			accepted: true
			source:   'import arena

@[allocator]
fn leaf(n int) int { assert allocator.is_current(); return [n, n + 1].len }
@[allocator]
fn middle(n int) int { return leaf(n) }
@[allocator]
fn outer(n int) int { return middle(n) }

@[allocator]
fn generic_leaf[T](value T) int { assert allocator.is_current(); return [value].len }
@[allocator]
fn generic_outer[T](value T) int { return generic_leaf[T](value) }

struct Writer { base int }
@[allocator]
fn (w Writer) leaf(n int) int { assert allocator.is_current(); return [w.base, n].len }
@[allocator]
fn (w Writer) outer(n int) int { return w.leaf(n) }

@[allocator]
fn override_leaf() int { assert allocator.is_current(); return [1].len }
@[allocator]
fn explicit_override() int { return override_leaf(arena.heap_allocator()) }

fn allocator_pair() (arena.Allocator, int) { return arena.heap_allocator(), 7 }
@[allocator]
fn pair_leaf(n int) int { return [n].len }
@[allocator]
fn explicit_allocator_from_multiple_return() { assert pair_leaf(allocator_pair()) == 1 }

struct Counter { mut: count int }
@[allocator]
fn (mut c Counter) leaf(n int) { c.count += [n].len }
@[allocator]
fn (mut c Counter) outer(n int) { c.leaf(n) }
@[allocator]
fn mutable_receiver() { mut c := Counter{}; c.outer(9); assert c.count == 1 }

@[allocator]
fn closure_leaf() int { return [1].len }
@[allocator]
fn explicit_closure_capture() {
	callback := fn [allocator] () int { return closure_leaf() }
	assert callback() == 1
}

struct Item { first int; second int }
@[allocator]
fn field_leaf() int { return [1].len }
@[allocator]
fn comptime_field_body_forwarding() {
	mut field_count := 0
	$for field in Item.fields { field_count += field_leaf() }
	assert field_count == 2
}

@[allocator]
fn count(values ...int) int { assert allocator.is_current(); return values.len }
@[allocator]
fn variadic_forwarding() int {
	assert count() == 0
	assert count(1) == 1
	assert count(1, 2, 3) == 3
	values := [4, 5]
	assert count(...values) == 2
	assert count(arena.heap_allocator(), 6, 7) == 2
	assert allocator.is_current()
	return count(8)
}

@[allocator]
fn (w Writer) count(values ...int) int { assert allocator.is_current(); return w.base + values.len }
@[allocator]
fn variadic_method_forwarding(w Writer) int { return w.count(1, 2) }

fn main() {
	if outer(arena.heap_allocator(), 7) != 2 { panic("wrong count") }
	if generic_outer[int](arena.heap_allocator(), 7) != 1 { panic("wrong count") }
	w := Writer{base: 3}
	if w.outer(arena.heap_allocator(), 7) != 2 { panic("wrong count") }
	if explicit_override(arena.heap_allocator()) != 1 { panic("wrong count") }
	explicit_allocator_from_multiple_return(arena.heap_allocator())
	mutable_receiver(arena.heap_allocator())
	explicit_closure_capture(arena.heap_allocator())
	comptime_field_body_forwarding(arena.heap_allocator())
	if variadic_forwarding(arena.heap_allocator()) != 1 { panic("wrong count") }
	if variadic_method_forwarding(arena.heap_allocator(), Writer{base: 1}) != 3 { panic("wrong count") }
}
'
		},
		// Neither specialization should make the allocator-dependent leaf reachable.
		MandatoryAllocatorCase{
			name:     'dead_generic_branches'
			accepted: true
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else { return leaf() }
}
fn choose_spawn[T](value T) int {
	$if T is int { return 0 } $else {
		task := spawn leaf()
		return task.wait()
	}
}
fn main() {
	_ = choose[int](1)
	_ = choose_spawn[int](1)
}
'
		},
		MandatoryAllocatorCase{
			name:     'missing_at_entry'
			batch:    .calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn main() { _ = leaf() }
'
		},
		MandatoryAllocatorCase{
			name:     'wrong_allocator_type'
			batch:    .calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf(n int) int { return n }
fn main() { _ = leaf(123, 7) }
'
		},
		MandatoryAllocatorCase{
			name:     'plain_helper_cannot_inherit_dynamically'
			batch:    .calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn middle() int { return leaf() }
@[allocator]
fn outer() int { return middle() }
fn main() { _ = outer(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'uncaptured_closure_cannot_inherit'
			batch:    .calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
@[allocator]
fn exercise() {
	callback := fn () int { return leaf() }
	_ = callback()
}
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'spawn_requires_explicit_allocator'
			batch:    .calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn worker() int { return [1].len }
@[allocator]
fn exercise() { task := spawn worker(); _ = task.wait() }
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'live_generic_branch_requires_context'
			batch:    .generic_calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else { return leaf() }
}
fn main() { _ = choose[string]("value") }
'
		},
		MandatoryAllocatorCase{
			name:     'live_generic_spawn_requires_allocator'
			batch:    .generic_calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn leaf() int { return [1].len }
fn choose[T](value T) int {
	$if T is int { return 0 } $else {
		task := spawn leaf()
		return task.wait()
	}
}
fn main() { _ = choose[string]("value") }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_array'
			batch:    .allocations
			accepted: false
			source:   'fn main() { values := [1, 2]; _ = values.len }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_map'
			batch:    .allocations
			accepted: false
			source:   'fn main() { values := {"answer": 42}; _ = values.len }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_string'
			batch:    .allocations
			accepted: false
			source:   'fn main() { n := 42; text := "answer: \${n}"; _ = text.len }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_heap_object'
			batch:    .allocations
			accepted: false
			source:   'struct Item { value int }
fn main() { item := &Item{value: 7}; _ = item.value }
'
		},
		MandatoryAllocatorCase{
			name:     'transitive_allocation'
			batch:    .allocations
			accepted: false
			source:   'fn leaf(n int) int { return n.str().len }
fn middle(n int) int { return leaf(n) }
fn main() { _ = middle(42) }
'
		},
		MandatoryAllocatorCase{
			name:     'unannotated_growth'
			batch:    .allocations
			accepted: false
			source:   'import arena
fn append(mut values []int) { values << 42 }
@[allocator]
fn exercise() { mut values := []int{}; append(mut values) }
fn main() { exercise(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'argument_allocates_before_context'
			batch:    .allocations
			accepted: false
			source:   'import arena
@[allocator]
fn count(values []int) int { return values.len }
fn main() { _ = count(arena.heap_allocator(), [1, 2]) }
'
		},
		MandatoryAllocatorCase{
			name:     'argument_boxing_before_context'
			batch:    .allocations
			accepted: false
			source:   'import arena
interface Value { number() int }
struct Item { n int }
fn (item Item) number() int { return item.n }
@[allocator]
fn consume(value Value) int { return value.number() }
fn main() { _ = consume(arena.heap_allocator(), Item{n: 7}) }
'
		},
		MandatoryAllocatorCase{
			name:     'noalloc_contract_still_applies'
			accepted: false
			strict:   false
			source:   'import arena
@[allocator; noalloc: strict]
fn leaf() int { return [1].len }
fn main() { _ = leaf(arena.heap_allocator()) }
'
		},
		MandatoryAllocatorCase{
			name:     'annotated_main'
			batch:    .declarations
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn main() {}
'
		},
		MandatoryAllocatorCase{
			name:     'missing_at_variadic_entry'
			batch:    .calls
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn count(values ...int) int { return values.len }
fn main() { _ = count(1, 2) }
'
		},
		MandatoryAllocatorCase{
			name:     'annotated_foreign_declaration'
			batch:    .declarations
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
fn C.foreign_allocate() voidptr
fn main() {}
'
		},
		MandatoryAllocatorCase{
			name:     'annotated_function_alias'
			batch:    .declarations
			accepted: false
			strict:   false
			source:   'import arena
@[allocator]
type Work = fn () int
fn main() {}
'
		},
		MandatoryAllocatorCase{
			name:     'operator_operand_cannot_spoof_allocator'
			batch:    .declarations
			accepted: false
			strict:   false
			source:   'import arena
struct Vec { x int }
@[allocator]
fn (v Vec) + (allocator Vec) Vec {
	values := [v.x, allocator.x]
	return Vec{x: values[0] + values[1]}
}
fn main() { _ = Vec{x: 1} + Vec{x: 2} }
'
		},
	]
	// Custom flags can limit diagnostics or change how the fixture modules resolve.
	batch_rejections := os.getenv('VFLAGS').trim_space() in ['', '-gc none']
	mut batches := map[AllocatorBatch][]MandatoryAllocatorCase{}
	for case in cases {
		if batch_rejections && case.batch != .standalone {
			batches[case.batch] << case
			continue
		}
		source := os.join_path(root, '${case.name}.v')
		os.write_file(source, case.source)!
		for check in [true, false] {
			result := run_allocator_contract(source, os.join_path(root, '${case.name}.c'), case.strict, check)
			assert (result.exit_code == 0) == case.accepted, '${case.name}, check=${check}: ${result.output}'
			if !case.accepted {
				diagnostics := result.output.to_lower().split_into_lines().filter(it.contains('error:')).map(it.all_after('error:')).join('\n')
				assert diagnostics.contains('allocator')
					|| (case.name == 'noalloc_contract_still_applies'
						&& diagnostics.contains('noalloc'))
					|| (case.batch == .generic_calls
						&& diagnostics.contains('expected 1 argument')
						&& result.output.contains('arena.Allocator')), '${case.name}: ${result.output}'
			}
		}
	}
	for batch, rejections in batches {
		check_allocator_rejections(root, batch, rejections)!
	}
}

fn run_allocator_contract(source string, output string, strict bool, check bool, flags ...string) os.Result {
	mut command := [@VEXE, '-gc', 'none', ...flags]
	if strict {
		command << '-explicit-alloc'
	}
	if check {
		command << '-check'
	} else {
		command << ['-o', output]
	}
	command << source
	return os.exec(command)
}

fn check_allocator_rejections(root string, batch AllocatorBatch, cases []MandatoryAllocatorCase) ! {
	project := os.join_path(root, batch.str())
	os.mkdir(project)!
	strict := cases[0].strict
	assert cases.all(!it.accepted && it.strict == strict)
	mut imports := []string{cap: cases.len}
	mut entry_point := '\nfn main() {}\n'
	for case in cases {
		// The annotated entry point must stay in module main.
		if case.name == 'annotated_main' {
			os.write_file(os.join_path(project, '${case.name}.v'), case.source)!
			entry_point = ''
			continue
		}
		module_name := 'fixture_${imports.len}'
		dir := os.join_path(project, module_name)
		os.mkdir_all(dir)!
		os.write_file(os.join_path(dir, '${case.name}.v'), 'module ${module_name}\n\n' + case.source)!
		imports << 'import ${module_name} as _'
	}
	os.write_file(os.join_path(project, 'main.v'), 'module main\n\n${imports.join('\n')}\n${entry_point}')!
	for check in [true, false] {
		result := run_allocator_contract(project, '${project}.c', strict, check, '-nocolor')
		assert result.exit_code != 0, '${batch}, check=${check}: expected rejection'
		mut rejected := map[string]bool{}
		mut missing_arg_file := ''
		for line in result.output.split_into_lines() {
			location, message := line.split_once(': error: ') or {
				// Generic calls can report the expected allocator type in the error details.
				if missing_arg_file != '' && line.contains('arena.Allocator') {
					rejected[missing_arg_file] = true
				}
				continue
			}
			file := os.file_name(location.all_before_last(':').all_before_last(':'))
			missing_arg_file = ''
			if message.to_lower().contains('allocator') {
				rejected[file] = true
			} else if batch == .generic_calls && message.contains('expected 1 argument') {
				missing_arg_file = file
			}
		}
		for case in cases {
			assert '${case.name}.v' in rejected, '${case.name}, check=${check}: ${result.output}'
		}
	}
}

fn test_allocator_context_routes_allocations_and_restores_nested_calls() {
	root := allocator_test_dir('runtime')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
import strings

struct Item { value int }
struct Recovery { mut: message string }
struct Output {
mut:
	bytes []u8
	text string
	values map[string]int
	item &Item = unsafe { nil }
}

@[allocator]
fn fill(mut output Output, n int) {
	assert allocator.is_current()
	output.bytes = []u8{len: 128, init: u8(index)}
	mut builder := strings.new_builder(8)
	builder.write_string("value:")
	builder.write_string(n.str())
	output.text = builder.str()
	output.values = map[string]int{}
	for i in 0 .. 128 { output.values["key\${i}"] = i }
	output.item = &Item{value: n}
}

@[allocator]
fn middle(mut output Output, n int) { fill(mut output, n) }

@[allocator]
fn choose(mut output Output, target arena.Allocator, n int) {
	outer := allocator
	middle(target, mut output, n)
	assert outer.is_current()
}

@[allocator]
fn early(n int) int {
	assert allocator.is_current()
	if n > 0 { return [n].len }
	return 0
}

@[allocator]
fn returned_values(n int) []int { return []int{len: n, init: index} }

@[allocator]
fn sum(values ...int) int {
	assert allocator.is_current()
	mut total := 0
	for value in values {
		total += value
	}
	return total
}

@[allocator]
fn fail() { assert allocator.is_current(); panic("allocator panic") }

@[allocator]
fn worker(value int) int { assert allocator.is_current(); return [value, value].len }

@[allocator]
fn catch_failure(target arena.Allocator, mut recovery Recovery) {
	defer {
		if recovered := recover() { assert allocator.is_current(); recovery.message = recovered }
	}
	fail(target)
}

@[allocator]
fn exercise() {
	mut caller := arena.new()
	mut target := arena.new()
	defer { caller.free(); target.free() }
	mut output := Output{}
	choose(caller.allocator(), mut output, target.allocator(), 42)
	assert allocator.is_current()
	assert target.owns(output.bytes.data)
	assert target.owns(output.text.str)
	assert target.owns(output.item)
	assert target.owns(unsafe { &output.values["key127"] or { panic("missing") } })
	assert output.bytes[127] == 127 && output.text == "value:42"
	assert output.values["key127"] == 127 && output.item.value == 42
	assert early(target.allocator(), 1) == 1 && allocator.is_current()
	returned := returned_values(target.allocator(), 5)
	assert target.owns(returned.data) && returned[4] == 4
	assert sum() == 0 && sum(1, 2, 3) == 6
	numbers := [4, 5]
	assert sum(...numbers) == 9
	assert sum(target.allocator(), 6, 7) == 13 && allocator.is_current()
	mut recovery := Recovery{}
	catch_failure(caller.allocator(), target.allocator(), mut recovery)
	assert recovery.message == "allocator panic"
	assert allocator.is_current()
	// A selected function must also override an already pushed unrelated arena.
	caller.push()
	choose(arena.heap_allocator(), mut output, target.allocator(), 43)
	assert caller.is_current() && target.owns(output.bytes.data)
	caller.pop()
	// Both selections have released their active state on every exit path.
	target.reset()
	caller.reset()
	task := spawn worker(arena.heap_allocator(), 7)
	result := task.wait()
	assert result == 2
}

fn main() { exercise(arena.heap_allocator()) }
')!
	for gc in ['none', 'boehm'] {
		program := os.join_path(root, 'program_${gc}')
		compiled := os.exec([@VEXE, '-gc', gc, '-explicit-alloc', '-o', program, source])
		assert compiled.exit_code == 0, compiled.output
		ran := os.exec([program])
		assert ran.exit_code == 0, ran.output
	}
}

const allocator_imports_dir = os.join_path(os.vtmp_dir(), 'mandatory_allocator_imports_${tempname.unique_token()}')

fn testsuite_end() {
	os.rmdir_all(allocator_imports_dir) or {}
}

fn write_allocator_import_sources(root string) ! {
	os.mkdir_all(os.join_path(root, 'helper'))!
	os.write_file(os.join_path(root, 'v.mod'), 'Module { name: "allocatorimports" }\n')!
	os.write_file(os.join_path(root, 'helper', 'helper.v'), 'module helper
import arena
@[allocator]
pub fn count[T](value T) int { assert allocator.is_current(); return [value].len }
@[allocator]
pub fn answer(n int) int { assert allocator.is_current(); return [n].len }
')!
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
import helper
@[allocator]
fn exercise() {
	assert helper.count[int](7) == 1
	callback := helper.answer
	assert callback(arena.heap_allocator(), 42) == 1
	assert allocator.is_current()
	println("imports")
}
@[allocator]
fn append(mut values []int, n int) { values << n }
@[allocator]
fn exercise_growth() {
	mut first := arena.new()
	mut second := arena.new()
	defer { first.free(); second.free() }
	mut values := []int{}
	append(first.allocator(), mut values, 1)
	assert first.owns(values.data)
	// Exhaust capacity so the next allocation is served by the second context.
	for values.len < values.cap { append(first.allocator(), mut values, 2) }
	append(second.allocator(), mut values, 3)
	assert second.owns(values.data) && !first.owns(values.data)
	assert values[0] == 1 && values.last() == 3
	first.reset()
	assert values[0] == 1 && values.last() == 3
	println("growth")
}

// Reading arguments needs a context, but each exercise starts directly from main.
@[allocator]
fn select_growth() bool {
	return match arguments()[1] {
		"imports" { false }
		"growth" { true }
		else { panic("unknown fixture") }
	}
}

fn main() {
	if select_growth(arena.heap_allocator()) {
		exercise_growth(arena.heap_allocator())
	} else {
		exercise(arena.heap_allocator())
	}
}
')!
}

fn allocator_imports_program(rebuild bool) !string {
	program := os.join_path(allocator_imports_dir, 'program') + $if windows { '.exe' } $else { '' }
	if !rebuild && os.is_file(program) {
		return program
	}
	source := os.join_path(allocator_imports_dir, 'main.v')
	if !os.is_file(source) {
		write_allocator_import_sources(allocator_imports_dir)!
	}
	compiled := os.exec([@VEXE, '-gc', 'none', '-explicit-alloc', '-o', program, source])
	assert compiled.exit_code == 0, compiled.output
	return program
}

fn test_allocator_context_imports_and_function_values_keep_explicit_abi() {
	// Keep the second build of the unchanged project even when growth runs first.
	for pass in 0 .. 2 {
		program := allocator_imports_program(pass == 1)!
		ran := os.exec([program, 'imports'])
		assert ran.exit_code == 0, ran.output
		assert ran.output.trim_space() == 'imports', ran.output
	}
}

fn test_allocator_context_cached_module_keeps_parameter_abi() {
	cc := os.find_abs_path_of_executable($if windows { 'gcc' } $else { 'cc' }) or { return }
	root := allocator_test_dir('cache')!
	defer { os.rmdir_all(root) or {} }
	app := os.join_path(root, 'app')
	modules := os.join_path(root, 'modules')
	cache := os.join_path(root, 'cache')
	os.mkdir_all(app)!
	os.mkdir_all(os.join_path(modules, 'contextdep'))!
	os.write_file(os.join_path(app, 'v.mod'), 'Module { name: "allocatorcache" }\n')!
	os.write_file(os.join_path(modules, 'contextdep', 'contextdep.v'), 'module contextdep
import arena
@[allocator]
pub fn answer(n int) int { assert allocator.is_current(); values := [n, n + 1]; return values[1] }
')!
	environment := {
		'VFLAGS':                              ''
		'VOSARGS':                             ''
		'VMODULES':                            modules
		'V3CACHE':                             cache
		'V3PROGRAM_CACHE':                     '0'
		'V3_INTERNAL_CACHE_FORCE_SOURCE':      ''
		'V3_CACHE_FORCE_SOURCE':               ''
		'V3_CACHE_DISABLE_PROGRAM_EXECUTABLE': '1'
		'V3_DISABLE_UNCHANGED_BUILD_CACHE':    '1'
	}
	source := os.join_path(app, 'main.v')
	program := os.join_path(root, 'program')
	for phase in ['cold', 'warm'] {
		os.write_file(source, 'import arena
import contextdep
@[allocator]
fn exercise() {
	assert contextdep.answer(41) == 42
	callback := contextdep.answer
	assert callback(arena.heap_allocator(), 42) == 43
}
fn main() { exercise(arena.heap_allocator()) }
// ${phase}
')!
		compiled := cmdexec.run_in_merged_with_env(@VEXE, ['-cc', cc, '-gc', 'none',
			'-no-retry-compilation', '-show-timings', '-path', '${modules}|@vlib', '-o', program,
			source], os.dir(@VEXE), environment)
		assert compiled.exit_code == 0, '${phase}: ${compiled.output}'
		assert os.walk_ext(cache, '.o').any(os.file_name(it).starts_with('contextdep_')), compiled.output
		if phase == 'warm' {
			headers := os.walk_ext(cache, '.vh').filter(os.file_name(it).starts_with('contextdep_'))
			assert headers.len > 0, compiled.output
			assert compiled.output.contains(os.file_name(headers[0])), compiled.output
			assert !compiled.output.contains('Caching module contextdep...'), compiled.output
		}
		ran := os.exec([program])
		assert ran.exit_code == 0, '${phase}: ${ran.output}'
	}
}

fn test_allocator_context_growth_uses_the_supplied_allocator() {
	program := allocator_imports_program(false)!
	ran := os.exec([program, 'growth'])
	assert ran.exit_code == 0, ran.output
	assert ran.output.trim_space() == 'growth', ran.output
}

fn test_allocator_context_rejects_unsupported_modes() {
	root := allocator_test_dir('unsupported')!
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, 'import arena
@[allocator]
fn exercise() { _ = [1, 2] }
fn main() { exercise(arena.heap_allocator()) }
')!
	for flags in [['-prealloc'], ['-gc', 'vgc'], ['-b', 'fastc']] {
		mut command := [@VEXE, '-explicit-alloc', '-o', os.join_path(root, 'unsupported.c')]
		command << flags
		command << source
		result := os.exec(command)
		assert result.exit_code != 0, '${flags}: ${result.output}'
		assert result.output.contains('allocator contexts') || result.output.contains('-explicit-alloc')
			|| result.output.contains('fastc support is not compiled'), '${flags}: ${result.output}'
	}
}
