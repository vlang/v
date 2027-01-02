import os

// A struct literal that outlives the function has its own copy of the values that it reads.
const autofree_kept_literal_parts_source = "struct Name {
	text string
}

struct Entry {
	name  Name
	parts []string
	text  string
}

struct Holder {
	entry Entry
}

fn double(text string) string {
	return text.repeat(2)
}

fn length(entry &Entry) int {
	return entry.text.len + entry.parts.len
}

fn free_entries(entries []&Entry) {
	for entry in entries {
		unsafe {
			entry.name.text.free()
			for part in entry.parts {
				part.free()
			}
			entry.parts.free()
			entry.text.free()
			free(entry)
		}
	}
	unsafe { entries.free() }
}

fn add_local(mut entries []&Entry) {
	name := Name{double('x')}
	entries << &Entry{
		text: name.text
	}
	entries << &Entry{
		name:  name
		parts: [name.text]
	}
	entries << &Entry{
		name: Name{name.text}
	}
}

fn add_param(mut entries []&Entry, name Name) {
	entries << &Entry{
		parts: [name.text, name.text]
	}
	entries << &Entry{
		name: Name{name.text}
	}
}

fn new_entry() &Entry {
	name := Name{double('x')}
	return &Entry{
		name:  name
		parts: [name.text]
	}
}

@[manualfree]
fn use_kept(name Name) {
	mut entries := []&Entry{}
	add_local(mut entries)
	add_param(mut entries, name)
	entries << new_entry()
	assert entries[0].text == 'xx'
	assert entries[1].name.text == 'xx' && entries[1].parts == ['xx']
	assert entries[2].name.text == 'xx'
	assert entries[3].parts == ['nn', 'nn']
	assert entries[4].name.text == 'nn'
	assert entries[5].name.text == 'xx' && entries[5].parts == ['xx']
	free_entries(entries)
}

fn use_borrowed() {
	name := Name{double('x')}
	assert length(&Entry{ text: name.text }) == 2
	entry := &Entry{
		text: name.text
	}
	assert length(entry) == 2
}

fn holder_of(entry &Entry) Holder {
	return Holder{
		entry: entry
	}
}

fn found_holder(entries map[string]&Entry) ?Holder {
	entry := entries['k'] or { return none }
	return Holder{
		entry: entry
	}
}

fn use_dereferenced(entry &Entry, entries map[string]&Entry) {
	holder := holder_of(entry)
	assert holder.entry.text == 'ee'
	found := found_holder(entries) or { Holder{} }
	assert found.entry.parts == ['pp']
}

fn main() {
	name := Name{double('n')}
	entry := Entry{
		text:  double('e')
		parts: [double('p')]
	}
	entries := {
		'k': &entry
	}
	eprintln('BEGIN kept')
	use_kept(name)
	use_kept(name)
	eprintln('END kept')
	eprintln('BEGIN dereferenced')
	use_dereferenced(&entry, entries)
	use_dereferenced(&entry, entries)
	eprintln('END dereferenced')
	use_borrowed()
	use_borrowed()
	assert name.text == 'nn'
	assert entry.text == 'ee' && entry.parts == ['pp']
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_kept_literal_parts() {
	root := os.join_path(os.vtmp_dir(), 'autofree_kept_literal_parts_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_kept_literal_parts_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['kept', 'dereferenced'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
