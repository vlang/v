import os

// `return name` in `if name := m[key] {` copies the value, also if the function stored it in `m`.
const autofree_return_stored_guard_value_source = "import os

struct Entry {
	name string
	tags []string
}

struct Cache {
mut:
	entries map[string]Entry
	names   map[string]string
	last    ?Entry
}

fn new_entry(key string) Entry {
	return Entry{
		name: key.repeat(2)
		tags: [key.repeat(2)]
	}
}

// This reuses storage that was freed by mistake.
fn reuse(n int) {
	other := ['x'.repeat(n), 'y'.repeat(n), 'z'.repeat(n)]
	assert other.len == 3
}

fn (mut c Cache) get(key string) Entry {
	if key !in c.entries {
		c.entries[key] = new_entry(key)
	}
	if entry := c.entries[key] {
		return entry
	}
	return Entry{}
}

fn (mut c Cache) name(key string) !string {
	c.names[key] = key.repeat(2)
	if name := c.names[key] {
		return name
	}
	return error('no name')
}

fn (mut c Cache) replace_last(key string) (Entry, bool) {
	c.last = new_entry(key)
	if entry := c.last {
		return entry, true
	}
	return Entry{}, false
}

fn local_map(key string) string {
	mut names := map[string]string{}
	names[key] = key.repeat(2)
	if name := names[key] {
		return name
	}
	return ''
}

fn local_array(key string) string {
	mut names := [key]
	names[0] = key.repeat(2)
	if name := names[0] {
		return name
	}
	return ''
}

fn local_field(key string) Entry {
	mut c := Cache{}
	c.last = new_entry(key)
	if entry := c.last {
		return entry
	}
	return Entry{}
}

fn local_option(key string) Entry {
	option := ?Entry(new_entry(key))
	if entry := option {
		return entry
	}
	return Entry{}
}

fn param(mut names map[string]string, key string) string {
	names[key] = key.repeat(2)
	if name := names[key] {
		return name
	}
	return ''
}

fn check(n int) {
	key := 'a'.repeat(n)
	text := 'a'.repeat(2 * n)
	mut c := Cache{}
	mut names := map[string]string{}
	for _ in 0 .. 3 {
		a := c.get(key)
		b := c.name(key) or { '' }
		d, _ := c.replace_last(key)
		e := local_map(key)
		f := local_array(key)
		g := local_field(key)
		h := local_option(key)
		i := param(mut names, key)
		reuse(2 * n)
		for entry in [a, d, g, h] {
			assert entry.name == text
			assert entry.tags == [text]
		}
		for name in [b, e, f, i] {
			assert name == text
		}
	}
	reuse(2 * n)
	assert c.entries[key].name == text
	assert c.names[key] == text
	assert (c.last or { Entry{} }).tags == [text]
	assert names[key] == text
}

fn main() {
	n := os.args.len + 3
	for _ in 0 .. 3 {
		check(n)
	}
	println('ok')
}
"

fn test_autofree_return_stored_guard_value() {
	root := os.join_path(os.vtmp_dir(), 'autofree_return_stored_guard_value_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_return_stored_guard_value_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-nocache', '-autofree', '-gc', 'none',
			'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
	}
}
