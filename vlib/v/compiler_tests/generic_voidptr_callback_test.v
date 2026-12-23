import arrays.parallel
import os
import v.cmdexec

struct CallbackInvocation {
	mode  string
	flags []string
}

const callback_checks = [CallbackInvocation{'', ['-check']}, CallbackInvocation{'', []}]
const callback_process_checks = [CallbackInvocation{'', ['-check']}, CallbackInvocation{'', []},
	CallbackInvocation{'process', ['-check']}, CallbackInvocation{'process', []}]

fn pointer_callback_results(name string, source string, invocations []CallbackInvocation) []os.Result {
	return parallel.amap(invocations, fn [name, source] (invocation CallbackInvocation) os.Result {
		return pointer_callback_program_in_mode(name, source, invocation.flags, invocation.mode)
	}, workers: 4)
}

fn pointer_callback_program_in_mode(name string, source string, flags []string, mode string) os.Result {
	// Give each invocation an independent source path so it checks
	// its own generic instances without sharing generated C.
	root := os.join_path(os.vtmp_dir(), 'generic_voidptr_callback_${name}_${mode}_${flags.join('_')}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	path := os.join_path(root, 'main.v')
	os.write_file(path, source) or { panic(err) }
	return cmdexec.run_in_merged_with_env(@VEXE, ['-nocolor', '-o', os.join_path(root, 'program'),
		...flags, path], '', {
		'VFLAGS':                     ''
		'V_CHECK_INSTANCES_IN_BUILD': mode
	})
}

const invalid_array_pointer_callback = 'struct Item {
	value int
}

fn find[T](items []T, pred fn (T) bool) ?&T {
	for item in items.pointers() {
		if pred(item) {
			return item
		}
	}
	return none
}

fn main() {
	items := [Item{1}, Item{2}]
	if it := find(items, fn (x Item) bool { return x.value == 2 }) {
		println(it.value)
	}
}
'

fn test_generic_array_pointer_callback_is_rejected_before_c_compilation() {
	for result in pointer_callback_results('array_pointer', invalid_array_pointer_callback, callback_process_checks) {
		assert result.exit_code == 1, result.output
		assert result.output.contains('cannot use `voidptr` as `Item` in argument 1 to `pred`'), result.output
		assert result.output.count('method `array.pointers` must be called from an `unsafe` block') == 1, result.output
		assert !result.output.contains('[C Error]'), result.output
	}
}

fn test_unsafe_array_pointer_access_does_not_convert_callback_argument() {
	source := invalid_array_pointer_callback.replace('in items.pointers()', 'in unsafe { items.pointers() }')
	for result in pointer_callback_results('unsafe_array_pointer', source, callback_checks) {
		assert result.exit_code == 1, result.output
		assert result.output.contains('cannot use `voidptr` as `Item` in argument 1 to `pred`'), result.output
		assert !result.output.contains('must be called from an `unsafe` block'), result.output
		assert !result.output.contains('[C Error]'), result.output
	}
}

fn test_generic_declared_voidptr_callback_argument_is_rejected() {
	source := 'struct Item { value int }
fn invoke[T](value voidptr, pred fn (T) bool) bool {
	return pred(value)
}
fn main() {
	item := Item{2}
	println(invoke[Item](unsafe { voidptr(&item) }, fn (x Item) bool { return x.value == 2 }))
}
'
	for result in pointer_callback_results('declared_pointer', source, callback_checks) {
		assert result.exit_code == 1, result.output
		assert result.output.contains('cannot use `voidptr` as `Item` in argument 1 to `pred`'), result.output
	}
}

fn test_generic_unsafe_call_error_is_retained_once_per_source_call() {
	source := 'fn count_pointers[T](values []T) int {
	return values.pointers().len
}
fn main() {
	println(count_pointers([1, 2]))
	println(count_pointers(["a", "b"]))
}
'
	for result in pointer_callback_results('unsafe_notice', source, callback_process_checks) {
		assert result.exit_code == 1, result.output
		assert result.output.count('error: method `array.pointers` must be called from an `unsafe` block') == 1, result.output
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
	for result in pointer_callback_results('valid', source, [
		CallbackInvocation{'', ['-check']},
		CallbackInvocation{'', ['run']},
	]) {
		assert result.exit_code == 0, result.output
		assert !result.output.contains('must be called from an `unsafe` block'), result.output
	}
}
