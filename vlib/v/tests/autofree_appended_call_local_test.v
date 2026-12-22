import os

// With -autofree, a function that appended a local set from a call
// (`x := f()` or `a, b := f()`) to a local array and returned the array was not
// recorded as returning a fresh array, so the caller never freed it. The append
// clones the local (or moves it out of it), so the array owns its elements.
const autofree_appended_call_local_source = "struct Obj {
	key []u8
}

struct Page {
	data []u8
}

fn parse(data []u8) (int, Obj) {
	return 1, Obj{data[..1].clone()}
}

fn parse_one(data []u8) Obj {
	return Obj{data[..1].clone()}
}

// objects appends a local set from a multi-return call.
fn (p Page) objects() []Obj {
	mut objects := []Obj{}
	mut n := 0
	for n < p.data.len {
		m, object := parse(p.data[n..])
		objects << object
		n += m
	}
	return objects
}

// keys appends a local set from a call.
fn (p Page) keys() []Obj {
	mut keys := []Obj{}
	for n in 0 .. p.data.len {
		key := parse_one(p.data[n..])
		keys << key
	}
	return keys
}

fn sum(objects []Obj) int {
	mut total := 0
	for o in objects {
		total += o.key[0]
	}
	return total
}

fn count_objects(p Page) int {
	objects := p.objects()
	return sum(objects)
}

fn count_keys(p Page) int {
	keys := p.keys()
	return sum(keys)
}

fn main() {
	p := Page{[u8(1), 2, 3]}
	mut total := 0
	eprintln('BEGIN multi')
	for _ in 0 .. 3 {
		total += count_objects(p)
	}
	eprintln('END multi')
	eprintln('BEGIN single')
	for _ in 0 .. 3 {
		total += count_keys(p)
	}
	eprintln('END single')
	println(total)
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_appended_call_local() {
	root := os.join_path(os.vtmp_dir(), 'autofree_appended_call_local_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_appended_call_local_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['multi', 'single'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
