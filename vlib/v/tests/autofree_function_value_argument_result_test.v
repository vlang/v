import os

// The unwrapped result of a function value is copied if the function can return its argument.
const autofree_function_value_argument_result_source = "struct Hooks {
	change fn (map[string]string) !map[string]string = unsafe { nil }
}

fn same(values map[string]string) !map[string]string {
	return values
}

// The extra argument is not a receiver, so this cannot be passed to call_new.
fn unrelated(i int, numbers []string) ![]string {
	assert i >= 0
	return numbers
}

// same has this signature but cannot be the target of a direct fresh call.
fn fresh(values map[string]string) !map[string]string {
	return {'k': values['k'] + 'n'}
}

fn next(numbers []string) ![]string {
	return [numbers[0] + 'n']
}

fn failing(values map[string]string) !map[string]string {
	return error('failed for \${values.len}')
}

fn call_or(f fn (map[string]string) !map[string]string, values map[string]string) int {
	result := f(values) or { return -1 }
	return result.len
}

fn call_propagate(f fn (map[string]string) !map[string]string, values map[string]string) !int {
	result := f(values)!
	return result.len
}

fn call_returned(f fn (map[string]string) !map[string]string, values map[string]string) !map[string]string {
	return f(values)
}

fn (h Hooks) call_field(values map[string]string) !int {
	result := h.change(values)!
	return result.len
}

fn (h Hooks) call_field_returned(values map[string]string) !map[string]string {
	return h.change(values)
}

// No function with this signature returns its argument, so the result is freed.
fn call_new(f fn ([]string) ![]string, numbers []string) int {
	result := f(numbers) or { return -1 }
	return result[0].len
}

fn use_new(numbers []string) {
	values := {'k': numbers[0] + 'k'}
	copy := fresh(values) or { panic(err) }
	assert copy['k'].len == 5
	length := call_new(next, numbers)
	assert length == 4
}

fn use_same(values map[string]string) ! {
	hooks := Hooks{
		change: same
	}
	for _ in 0 .. 3 {
		assert call_or(same, values) == 1
		assert call_or(failing, values) == -1
		assert call_propagate(same, values)! == 1
		first := call_returned(same, values)!
		assert first['k'] == 'vvv'
		assert hooks.call_field(values)! == 1
		second := hooks.call_field_returned(values)!
		assert second['k'] == 'vvv'
		assert values['k'] == 'vvv'
	}
}

struct Item {
	name string
}

struct Options {
	pick fn (?Item) ?Item     = unsafe { nil }
	text fn (?string) ?string = unsafe { nil }
}

fn same_item(item Item) ?Item {
	return item
}

fn same_option(item ?Item) ?Item {
	return item
}

fn same_text(text ?string) ?string {
	return text
}

fn use_guard(item Item, option ?Item) {
	if result := same_item(item) {
		assert result.name == 'iii'
	}
	if result := same_option(option) {
		assert result.name == 'ooo'
	}
	name := if result := same_item(item) { result.name } else { '' }
	assert name == 'iii'
}

fn use_options(options Options, item Item, option ?Item, text string) {
	if result := options.pick(option) {
		assert result.name == 'ooo'
	}
	first := options.pick(item) or { Item{} }
	assert first.name == 'iii'
	second := options.text(text) or { '' }
	assert second == 'ttt'
}

fn same_plain(item Item) Item {
	return item
}

fn use_plain(item Item, f fn (Item) Item) {
	result := f(item)
	assert result.name == 'iii'
}

fn main() {
	// V makes a literal of 'n'.repeat(3), which is never freed.
	size := arguments().len + 2
	numbers := ['n'.repeat(size)]
	returned := unrelated(0, numbers)!
	assert returned[0] == 'nnn'
	eprintln('BEGIN new')
	use_new(numbers)
	eprintln('END new')
	values := {
		'k': 'v'.repeat(size)
	}
	use_same(values)!
	assert values['k'] == 'vvv'
	item := Item{'i'.repeat(size)}
	option := ?Item(Item{'o'.repeat(size)})
	text := 't'.repeat(size)
	eprintln('BEGIN guard')
	use_guard(item, option)
	use_guard(item, option)
	eprintln('END guard')
	eprintln('BEGIN options')
	use_options(Options{same_option, same_text}, item, option, text)
	use_options(Options{same_option, same_text}, item, option, text)
	eprintln('END options')
	eprintln('BEGIN plain')
	use_plain(item, same_plain)
	use_plain(item, same_plain)
	eprintln('END plain')
	assert item.name == 'iii' && text == 'ttt'
	if value := option {
		assert value.name == 'ooo'
	}
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_function_value_argument_result() {
	root := os.join_path(os.vtmp_dir(), 'autofree_function_value_argument_result_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_function_value_argument_result_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['new', 'guard', 'options', 'plain'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
