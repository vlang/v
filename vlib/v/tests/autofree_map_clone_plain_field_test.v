import os

// `a.map(it.clone())` with a custom clone() that copies a plain struct field
// (a struct of numbers) clones each element once, and the caller frees all it
// allocates: as much as for the same struct without the plain field.
const autofree_map_clone_plain_field_source = "struct PlainKind {
	size int
}

struct Id {
	name string
	kind string
	typ  PlainKind
}

// clone copies typ, which owns no storage, and clones the strings.
fn (i Id) clone() Id {
	return Id{
		name: i.name.clone()
		kind: i.kind.clone()
		typ:  i.typ
	}
}

struct StrId {
	name string
	kind string
}

fn (i StrId) clone() StrId {
	return StrId{
		name: i.name.clone()
		kind: i.kind.clone()
	}
}

struct Ids {
	ids []Id
}

struct StrIds {
	ids []StrId
}

fn cloned_ids(a []Id) Ids {
	return Ids{
		ids: a.map(it.clone())
	}
}

fn cloned_str_ids(a []StrId) StrIds {
	return StrIds{
		ids: a.map(it.clone())
	}
}

fn count(a []Id) int {
	h := cloned_ids(a)
	return h.ids.len + h.ids[0].typ.size
}

fn count_str(a []StrId) int {
	h := cloned_str_ids(a)
	return h.ids.len
}

fn main() {
	a := [Id{'x'.repeat(3), 'y'.repeat(2), PlainKind{7}}, Id{'z'.repeat(3), 'w'.repeat(2), PlainKind{1}}]
	b := [StrId{'x'.repeat(3), 'y'.repeat(2)}, StrId{'z'.repeat(3), 'w'.repeat(2)}]
	mut n := 0
	eprintln('BEGIN strings')
	for _ in 0 .. 3 {
		n += count_str(b)
	}
	eprintln('END strings')
	eprintln('BEGIN plain')
	for _ in 0 .. 3 {
		n += count(a)
	}
	eprintln('END plain')
	assert n == 3 * 2 + 3 * 9
	assert a[0].name == 'xxx'
	assert b[1].kind == 'ww'
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn allocs_in(output string, name string) int {
	return region(output, name).split_into_lines().filter(it.starts_with('_v_malloc')
		|| it.starts_with('malloc_noscan')).len
}

fn frees_in(output string, name string) int {
	return region(output, name).count('free ptr:')
}

fn run_traced(name string, src string) []string {
	root := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, src) or { panic(err) }
	mut outputs := []string{}
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', 'run', source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		outputs << out.output
	}
	return outputs
}

fn test_autofree_map_clone_with_plain_field() {
	for output in run_traced('autofree_map_clone_plain_field', autofree_map_clone_plain_field_source) {
		strings := allocs_in(output, 'strings')
		assert strings > 0, output
		assert frees_in(output, 'strings') == strings, output
		assert allocs_in(output, 'plain') == strings, output
		assert frees_in(output, 'plain') == strings, output
	}
}
