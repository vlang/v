import arrays.parallel
import os
import v.cmdexec

struct CallbackInvocation {
	mode  string
	flags []string
}

const callback_invocations = [CallbackInvocation{'', ['-check']}, CallbackInvocation{'', []},
	CallbackInvocation{'process', ['-check']}, CallbackInvocation{'process', []}]

fn pointer_callback_results(name string, files map[string]string, invocations []CallbackInvocation) []os.Result {
	return parallel.amap(invocations, fn [name, files] (invocation CallbackInvocation) os.Result {
		return pointer_callback_program_in_mode(name, files, invocation.flags, invocation.mode)
	}, workers: 4)
}

fn pointer_callback_program_in_mode(name string, files map[string]string, flags []string, mode string) os.Result {
	// Give each invocation an independent source path so it checks
	// its own generic instances without sharing generated C.
	root := os.join_path(os.vtmp_dir(), 'generic_voidptr_callback_${name}_${mode}_${flags.join('_')}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	for file, source in files {
		os.write_file(os.join_path(root, file), source) or { panic(err) }
	}
	path := if files.len == 1 { os.join_path(root, 'main.v') } else { root }
	return cmdexec.run_in_merged_with_env(@VEXE, ['-nocolor', '-o', os.join_path(root, 'program'),
		...flags, path], '', {
		'VFLAGS':                     ''
		'V_CHECK_INSTANCES_IN_BUILD': mode
	})
}

fn array_pointer_callback(name string, access string) string {
	return 'fn ${name}[T](items []T, pred fn (T) bool) ?&T {
	for item in ${access} {
		if pred(item) {
			return item
		}
	}
	return none
}

fn check_${name}() {
	items := [Item{1}, Item{2}]
	if it := ${name}(items, fn (x Item) bool { return x.value == 2 }) {
		println(it.value)
	}
}
'
}

const invalid_pointer_callbacks = {
	'main.v':     'struct Item {
	value int
}

fn main() {
	check_find()
	check_guarded()
	check_declared()
	check_count()
}
'
	'find.v':     array_pointer_callback('find', 'items.pointers()')
	'guarded.v':  array_pointer_callback('guarded', 'unsafe { items.pointers() }')
	'declared.v': 'fn invoke[T](value voidptr, pred fn (T) bool) bool {
	return pred(value)
}

fn check_declared() {
	item := Item{2}
	println(invoke[Item](unsafe { voidptr(&item) }, fn (x Item) bool { return x.value == 2 }))
}
'
	'count.v':    'fn count_pointers[T](values []T) int {
	return values.pointers().len
}

fn check_count() {
	println(count_pointers([1, 2]))
	println(count_pointers(["a", "b"]))
}
'
}

enum CallbackModes {
	default_only
	include_process
}

struct CallbackBatch {
mut:
	results []os.Result
}

const callback_batch = &CallbackBatch{}

// Tests run sequentially. Start with the default check and build, adding the
// separate-process invocations only when a selected test needs them.
fn invalid_callback_results(modes CallbackModes) []os.Result {
	mut batch := callback_batch
	count := if modes == .default_only { 2 } else { callback_invocations.len }
	if batch.results.len < count {
		batch.results << pointer_callback_results('invalid', invalid_pointer_callbacks,
			callback_invocations[batch.results.len..count])
	}
	return batch.results[..count]
}

// Identical errors in different generic functions must be checked independently.
fn callback_diagnostics(result os.Result, file string) string {
	assert result.exit_code == 1, result.output
	assert !result.output.contains('[C Error]'), result.output
	return result.output.split_into_lines().filter(it.contains('${file}:')).join('\n')
}

const callback_type_error = 'error: cannot use `voidptr` as `Item` in argument 1 to `pred`'
const pointers_unsafe_error = 'method `array.pointers` must be called from an `unsafe` block'

fn test_generic_array_pointer_callback_is_rejected_before_c_compilation() {
	for result in invalid_callback_results(.include_process) {
		output := callback_diagnostics(result, 'find.v')
		assert output.contains(callback_type_error), result.output
		assert output.count(pointers_unsafe_error) == 1, result.output
	}
}

fn test_unsafe_array_pointer_access_does_not_convert_callback_argument() {
	for result in invalid_callback_results(.default_only) {
		output := callback_diagnostics(result, 'guarded.v')
		assert output.contains(callback_type_error), result.output
		assert !output.contains('must be called from an `unsafe` block'), result.output
	}
}

fn test_generic_declared_voidptr_callback_argument_is_rejected() {
	for result in invalid_callback_results(.default_only) {
		output := callback_diagnostics(result, 'declared.v')
		assert output.contains(callback_type_error), result.output
	}
}

fn test_generic_unsafe_call_error_is_retained_once_per_source_call() {
	for result in invalid_callback_results(.include_process) {
		output := callback_diagnostics(result, 'count.v')
		assert output.count('error: ${pointers_unsafe_error}') == 1, result.output
	}
}

fn test_generic_typed_pointer_and_voidptr_callbacks_remain_valid() {
	source := 'struct Item { value int }
fn find_value[T](items []T, pred fn (T) bool) bool {
	for raw in unsafe { items.pointers() } {
		typed := unsafe { &T(raw) }
		if pred(*typed) { return true }
	}
	return false
}
fn find_pointer[T](items []T, pred fn (voidptr) bool) bool {
	for raw in unsafe { items.pointers() } {
		if pred(raw) { return true }
	}
	return false
}
fn forward[T](items []T, pred fn (T) bool) bool {
	return find_value(items, pred)
}
struct Container[T] { values []T }
fn (c Container[T]) pointers() []T { return c.values }
fn use_same_named_method[T](c Container[T], pred fn (T) bool) bool {
	for value in c.pointers() {
		if pred(value) { return true }
	}
	return false
}
fn main() {
	items := [Item{1}, Item{2}]
	assert forward(items, fn (x Item) bool { return x.value == 2 })
	assert find_pointer(items, fn (p voidptr) bool { return unsafe { (&Item(p)).value == 2 } })
	assert use_same_named_method(Container[Item]{items}, fn (x Item) bool { return x.value == 2 })
}
'
	for result in pointer_callback_results('valid', {
		'main.v': source
	}, [
		CallbackInvocation{'', ['-check']},
		CallbackInvocation{'', ['run']},
	]) {
		assert result.exit_code == 0, result.output
		assert !result.output.contains('must be called from an `unsafe` block'), result.output
	}
}
