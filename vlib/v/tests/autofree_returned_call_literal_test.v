import os

// `return keep({'name': name})` gives the caller the map literal, as `return {'name': name}` does.
// With -autofree the caller frees the literal and its parts, so a part that a parameter or another
// value still owns is copied, and a local is moved into the literal.
const autofree_returned_call_literal_source = "module main

import os

type Value = []Value | map[string]Value | string

struct Item {
	name  string
	parts []string
}

struct Keeper {
	id int
}

fn keep(m map[string]string) map[string]string {
	return m
}

fn forward(m map[string]string) map[string]string {
	return keep(m)
}

fn checked(m map[string]string) !map[string]string {
	if m.len == 0 {
		return error('empty')
	}
	return m
}

fn (k Keeper) keep(m map[string]string) map[string]string {
	return m
}

fn same[T](value T) T {
	return value
}

fn list(items []string) []string {
	return items
}

fn item(it Item) Item {
	return it
}

fn nested(m map[string][]string) map[string][]string {
	return m
}

fn obj(m map[string]Value) Value {
	return Value(m)
}

fn arr(items []Value) Value {
	return Value(items)
}

fn text(s string) Value {
	return Value(s)
}

fn param(name string) map[string]string {
	return keep({
		'name': name
	})
}

fn twice(name string) map[string]string {
	return forward(keep({
		'a': name
		'b': name
	}))
}

fn method(name string) map[string]string {
	return Keeper{1}.keep({
		'name': name
	})
}

fn generic(name string) map[string]string {
	return same({
		'name': name
	})
}

fn result(name string) !map[string]string {
	return checked({
		'name': name
	})
}

fn field(it Item) map[string]string {
	return keep({
		'name': it.name
		'part': it.parts[0]
	})
}

fn local(n int) map[string]string {
	name := 'l'.repeat(n)
	return keep({
		'a': name
		'b': name
	})
}

fn strings(name string) []string {
	return list([name, 'x', name + '!'])
}

fn arrays(parts []string) map[string][]string {
	return nested({
		'parts': parts
	})
}

fn literal(name string, parts []string) Item {
	return item(Item{name, parts})
}

fn named(name string, parts []string) Item {
	return item(name: name, parts: parts)
}

fn json(name string, parts []string) Value {
	mut items := []Value{}
	for part in parts {
		items << text(part)
	}
	return obj({
		'name':  text(name)
		'items': arr(items)
		'inner': obj({
			'pair': arr([text(name), Value(parts[0])])
		})
	})
}

fn maps(name string, it Item) ! {
	a := param(name)
	b := twice(name)
	c := method(name)
	d := generic(name)
	e := result(name)!
	f := field(it)
	g := local(name.len)
	assert a['name'] == name && b['a'] == name && b['b'] == name
	assert c['name'] == name && d['name'] == name && e['name'] == name
	assert f['name'] == it.name && f['part'] == it.parts[0]
	assert g['a'].len == name.len && g['b'] == g['a']
}

fn others(name string, it Item) {
	a := strings(name)
	b := arrays(it.parts)
	c := literal(name, it.parts)
	d := named(name, it.parts)
	assert a[0] == name && a[1] == 'x' && a[2].len == name.len + 1
	assert b.len == 1 && c.name == name && c.parts == it.parts
	assert d.name == name && d.parts == it.parts
}

fn values(name string, it Item) {
	v := json(name, it.parts)
	assert v is map[string]Value
}

fn main() {
	n := os.args.len + 20
	name := 'n'.repeat(n)
	it := Item{'i'.repeat(n), ['a'.repeat(n), 'b'.repeat(n)]}
	eprintln('BEGIN maps')
	for _ in 0 .. 3 {
		maps(name, it)!
	}
	eprintln('END maps')
	eprintln('BEGIN others')
	for _ in 0 .. 3 {
		others(name, it)
	}
	eprintln('END others')
	eprintln('BEGIN values')
	for _ in 0 .. 3 {
		values(name, it)
	}
	eprintln('END values')
	shown := json(name, it.parts)
	println(shown)
	assert name == 'n'.repeat(n) && it.name == 'i'.repeat(n)
	assert it.parts == ['a'.repeat(n), 'b'.repeat(n)]
	println('ok')
}
"

fn region(output string, name string) string {
	assert output.contains('BEGIN ${name}\n'), output
	assert output.contains('END ${name}\n'), output
	return output.all_after('BEGIN ${name}\n').all_before('END ${name}\n')
}

fn test_autofree_returned_call_literal() {
	root := os.join_path(os.vtmp_dir(), 'autofree_returned_call_literal_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	source := os.join_path(root, 'main.v')
	os.write_file(source, autofree_returned_call_literal_source) or { panic(err) }
	for jobs in ['1', '4'] {
		os.setenv('VJOBS', jobs, true)
		out := os.exec([@VEXE, '-no-retry-compilation', '-no-memory-limit', '-nocache', '-autofree',
			'-gc', 'none', '-d', 'trace_free', '-d', 'trace_malloc', '-d', 'trace_vcalloc', 'run',
			source])
		assert out.exit_code == 0, '${jobs}: ${out.output}'
		assert out.output.contains('ok'), out.output
		for name in ['maps', 'others', 'values'] {
			r := region(out.output, name)
			allocs := r.split_into_lines().filter(it.starts_with('_v_malloc')
				|| it.starts_with('malloc_noscan') || it.starts_with('vcalloc ')).len
			assert allocs > 0, out.output
			assert r.count('free ptr:') == allocs, '${jobs} ${name}: ${out.output}'
		}
	}
}
