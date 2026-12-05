module fastc

import os
import time
import v.cmdexec
import v.pref

const fastc_storage_root = os.join_path(os.vtmp_dir(),
	'fastc_storage_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_storage_root) or {}
}

fn fastc_storage_program() !string {
	root := fastc_storage_root
	program := os.join_path(root, 'program')
	if os.is_executable(program) {
		return program
	}
	cases := {
		'map_alias':               fastc_storage_map_alias_source
		'map_compound_assignment': fastc_storage_map_compound_assignment_source
		'mut_reference_index':     fastc_storage_mut_reference_index_source
		'pointer_index_method':    fastc_storage_pointer_index_method_source
		'struct_array_defaults':   fastc_storage_struct_array_defaults_source
		'unsafe_block_value':      fastc_storage_unsafe_block_value_source
	}
	mut imports := []string{cap: cases.len}
	mut branches := []string{cap: cases.len}
	for name, fixture in cases {
		// Isolate the probe's declarations, including types with the same name.
		probe := 'probe_${name}'
		probe_dir := os.join_path(root, probe)
		os.mkdir_all(probe_dir)!
		assert fixture.starts_with('module main\n') && fixture.contains('\nfn main() {'), name
		source := fixture.replace_once('module main\n', 'module ${probe}\n').replace_once('\nfn main() {',
			'\npub fn exercise() {')
		os.write_file(os.join_path(probe_dir, '${probe}.v'), source)!
		imports << 'import ${probe}'
		branches << '"${name}" { ${probe}.exercise() }'
	}
	source := 'module main
${imports.join('\n')}

fn C.getenv(&char) &char

fn main() {
    selected := unsafe { C.getenv(c"FASTC_STORAGE_CASE") }
    if selected == unsafe { nil } { panic("missing FastC storage probe") }
    match unsafe { cstring_to_vstring(selected) } {
        ${branches.join('\n')}
        else { panic("unknown FastC storage probe") }
    }
}
'
	os.write_file(os.join_path(root, 'main.v'), source)!
	mut prefs := pref.new_preferences()
	prefs.vroot = @VEXEROOT
	prefs.building_v = true
	prefs.backend = 'fastc'
	prefs.ccompiler = 'clang'
	prefs.user_defines = ['gc_none', 'no_backtrace', 'v3_backend']
	prefs.exclude = [os.join_path(@VEXEROOT, 'vlib/builtin/backtraces_nix.c.v')]
	c_source := generate_files([root], prefs)!
	c_file := os.join_path(root, 'main.c')
	os.write_file(c_file, c_source)!
	build := cmdexec.run('cc', ['-std=gnu11', '-pthread', '-w', '-o', program, c_file])
	assert build.exit_code == 0, build.output
	return program
}

fn run_fastc_storage_case(name string) os.Result {
	program := fastc_storage_program() or { panic(err) }
	// Each probe starts with fresh runtime state.
	return cmdexec.run_in_merged_with_env(program, [], '', {
		'FASTC_STORAGE_CASE': name
	})
}

const fastc_storage_map_alias_source = 'module main

type Counts = map[string]int

type Grid = map[int]map[string]f64

type Board = Counts

struct Point {
mut:
	x int
	y int
}

type Points = map[string]Point

struct Tally {
mut:
	counts Counts
}

fn bump(mut c Counts, key string) {
	c[key] += 10
	c[key]++
}

fn total(c Counts) int {
	mut sum := 0
	for _, v in c {
		sum += v
	}
	return sum
}

fn (c Counts) sum() int {
	return total(c)
}

fn lookup(c Counts, key string) int {
	return c[key] or { -1 }
}

fn main() {
	mut c := Counts{}
	c["a"] = 1
	assert c["a"] == 1
	assert c["missing"] == 0
	c["a"] += 2
	c["a"] *= 3
	c["a"] -= 1
	assert c["a"] == 8
	c["b"]++
	c["b"]++
	c["b"]--
	assert c["b"] == 1
	assert "a" in c
	assert "z" !in c
	assert c.len == 2
	v := c["zz"] or { -1 }
	assert v == -1
	w := c["a"] or { -1 }
	assert w == 8
	assert lookup(c, "a") == 8
	assert lookup(c, "q") == -1
	bump(mut c, "a")
	bump(mut c, "n")
	assert c["a"] == 19
	assert c["n"] == 11
	assert total(c) == 31
	assert c.sum() == 31
	assert c.keys().len == 3
	c.delete("b")
	assert c.len == 2
	assert "b" !in c
	mut b := Board{}
	b["x"] += 4
	assert b["x"] == 4
	assert b.len == 1
	mut g := Grid{}
	g[1]["p"] += 1.5
	g[1]["p"] += 1.0
	assert g[1]["p"] == 2.5
	assert g.len == 1
	mut p := Points{}
	p["o"] = Point{
		x: 1
	}
	p["o"].x += 4
	p["o"].y = 7
	assert p["o"].x == 5
	assert p["o"].y == 7
	mut t := Tally{}
	t.counts["k"] += 2
	t.counts["k"] += 3
	assert t.counts["k"] == 5
	assert t.counts.len == 1
	println("ok")
}
'

// A map behind a type alias (`type Counts = map[string]int`) is still a map: `Counts{}`
// makes an empty map, indexing reads, writes or updates an entry, and `in`, `.len`,
// `.delete()`, `.keys()` and `or` reads use the map runtime, the same as for the map type
// itself. C has no `[]` on the map struct. Methods declared on the alias still apply.
fn test_fastc_map_operations_through_a_type_alias() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_storage_case('map_alias')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_storage_map_compound_assignment_source = 'module main

struct Point {
mut:
	x    int
	y    int
	name string
}

struct Counter {
mut:
	counts map[string]int
}

enum Color {
	red
	green
}

struct Vec {
	x int
	y int
}

fn (a Vec) + (b Vec) Vec {
	return Vec{a.x + b.x, a.y + b.y}
}

type Name = string

fn add(mut m map[string]int, key string, value int) {
	m[key] += value
	m[key] *= 2
}

fn next_key(mut calls int) string {
	calls++
	return "k" + calls.str()
}

fn maybe(ok bool) ?int {
	if ok {
		return 4
	}
	return none
}

fn add_maybe(mut m map[string]int, mut p map[string]Point, ok bool) {
	m["r"] += maybe(ok) or { return }
	p["r"].x -= maybe(ok) or { return }
	p["r"].y = maybe(ok) or { return }
}

fn main() {
	mut m := map[string]int{}
	m["a"] += 5
	m["a"] -= 2
	m["a"] *= 4
	m["a"] /= 3
	m["a"] %= 3
	assert m["a"] == 1
	m["b"] |= 6
	m["b"] &= 3
	m["b"] ^= 1
	m["b"] <<= 3
	m["b"] >>= 1
	assert m["b"] == 12
	m["c"] += m["b"] + m["a"]
	assert m["c"] == 13
	assert m.len == 3
	add(mut m, "d", 4)
	add(mut m, "d", 1)
	assert m["d"] == 18
	mut calls := 0
	m[next_key(mut calls)] += 7
	assert calls == 1
	assert m["k1"] == 7
	mut s := map[string]string{}
	s["k"] += "hello"
	s["k"] += " world"
	assert s["k"] == "hello world"
	mut f := map[int]f64{}
	f[1] += 1.5
	f[1] *= 2.0
	assert f[1] == 3.0
	mut vectors := map[string]Vec{}
	vectors["v"] += Vec{1, 2}
	vectors["v"] += Vec{3, 4}
	assert vectors["v"].x == 4 && vectors["v"].y == 6
	mut names := map[int]Name{}
	names[1] += "ab"
	names[1] += "c"
	assert names[1] == "abc"
	mut big := map[string]u64{}
	big["x"] += 9
	big["x"] >>>= 1
	assert big["x"] == 4
	mut colors := map[Color]u8{}
	colors[.green] += 200
	colors[.green] += 100
	assert colors[.green] == 44
	mut c := Counter{}
	c.counts["x"] += 3
	c.counts["x"] -= 1
	assert c.counts["x"] == 2
	mut nested := map[string]map[string]int{}
	nested["o"]["i"] += 9
	nested["o"]["i"] -= 1
	assert nested["o"]["i"] == 8
	mut p := map[string]Point{}
	p["z"] = Point{
		x: 1
	}
	p["z"].x += 7
	p["z"].y -= 2
	p["w"].x *= 5
	p["w"].x += 3
	p["z"].name += "ab"
	p["z"].name += "c"
	assert p["z"].x == 8
	assert p["z"].y == -2
	assert p["z"].name == "abc"
	assert p["w"].x == 3
	m["o"] += maybe(true) or { 1 }
	m["o"] += maybe(false) or { 10 }
	assert m["o"] == 14
	add_maybe(mut m, mut p, true)
	add_maybe(mut m, mut p, false)
	assert m["r"] == 4
	assert p["r"].x == -4
	assert p["r"].y == 4
	println("ok")
}
'

// A compound assignment on a map entry (`m[k] += v`, `m[k].x *= 2`) reads the entry,
// or the value type's zero when the key is absent, applies the operator and stores the
// result back. A map read is not a C lvalue, so it must not be emitted as the target of
// a C compound assignment (`({ ...map read... })+=v`).
fn test_fastc_compound_assignment_on_map_entries() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_storage_case('map_compound_assignment')
	c_source := os.read_file(os.join_path(fastc_storage_root, 'main.c'))!
	for rvalue_target in ['})+=', '})-=', '})*=', '})|=', '})<<=', '})=builtin__string_plus', '}).x+=',
		'}).x-=', '}).x*=', '}).y-=', '}).y=({', '}).name=builtin__string_plus'] {
		assert !c_source.contains(rvalue_target), rvalue_target
	}
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_storage_mut_reference_index_source = 'module main

type Name = string

type Value = int | string

fn word_parts(mut words []string) string {
	mut out := ""
	for mut word in words {
		first := word[0]
		out += first.ascii_str()
		out += word[1].ascii_str()
		part := word[0..2]
		out += part
		out += word[1..]
		if word[2] == `c` {
			out += "!"
		}
		word = word.to_upper()
	}
	return out
}

fn value_byte(mut v Value) u8 {
	if mut v is string {
		return v[0]
	}
	return 0
}

fn bump(mut uses map[string]int, name string) bool {
	uses[name]++
	uses[name]++
	uses[name]--
	return uses[name] == 1
}

fn main() {
	mut words := ["abc", "xyz"]
	assert word_parts(mut words) == "abab" + "bc!xyxyyz"
	assert words == ["ABC", "XYZ"]
	mut names := [Name("qwe")]
	for mut name in names {
		assert name[1] == `w`
		assert name[1..] == "we"
	}
	mut v := Value("hello")
	assert value_byte(mut v) == `h`
	mut uses := map[string]int{}
	assert bump(mut uses, "a")
	assert !bump(mut uses, "a")
	assert uses["a"] == 2
	println("ok")
}
'

// A `mut` reference local (`for mut word in words`, `if mut v is string`, a `mut`
// map parameter) is a C pointer to the value it names. Indexing it reads that value:
// a byte or a slice of the string, an entry of the map. It must not index the pointer
// as a C array (`((word)[1])`).
fn test_fastc_index_of_mut_reference_locals() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_storage_case('mut_reference_index')
	c_source := os.read_file(os.join_path(fastc_storage_root, 'main.c'))!
	for pointer_index in ['((word)[', '((v)[', '((name)[', '((uses)['] {
		assert !c_source.contains(pointer_index), pointer_index
	}
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_storage_pointer_index_method_source = 'module main

struct Point {
	x int
	y int
}

fn (p Point) sum(q Point) int {
	return p.x + p.y + q.x + q.y
}

fn (p &Point) psum() int {
	return p.x + p.y
}

fn point_methods(base &Point, n int) int {
	a := unsafe { base[0].sum(base[1]) }
	mut b := 0
	unsafe {
		b = base[n - 1].psum()
	}
	return a + b
}

fn string_methods(base &string, n int) string {
	first := unsafe { base[0].replace(base[1], base[2]) }
	mut last := ""
	unsafe {
		last = base[n - 1].to_upper()
	}
	return first + last + unsafe { base[1].repeat(2) }
}

fn mut_array_methods(mut names []string) string {
	return names[0].to_upper() + names[1][0].ascii_str()
}

fn main() {
	points := [Point{1, 2}, Point{3, 4}]
	assert point_methods(&points[0], 2) == 17
	words := ["abc", "b", "x"]
	assert string_methods(&words[0], 3) == "axcXbb"
	mut names := ["ab", "cd"]
	assert mut_array_methods(mut names) == "ABc"
	assert words[0][1].ascii_str() == "b"
	assert points[1].sum(points[0]) == 10
	fixed_points := [Point{5, 6}, Point{7, 8}]!
	assert fixed_points[0].sum(fixed_points[1]) == 26
	fixed_words := ["xy", "y"]!
	assert fixed_words[0].replace(fixed_words[1], "z") == "xz"
	println("ok")
}
'

// Indexing a pointer that is not an auto-deref `mut` local is pointer arithmetic:
// `base[i]` on `base &string` is a `string`, not a byte, so a method call on it must
// lower to the method function rather than to a C member access on the element.
fn test_fastc_method_calls_on_indexed_pointer_elements() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_storage_case('pointer_index_method')
	c_source := os.read_file(os.join_path(fastc_storage_root, 'main.c'))!
	for member_call in ['.plus_two(', '.sum(', '.psum(', '.replace(', '.to_upper(', '.repeat('] {
		assert !c_source.contains(member_call), member_call
	}
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_storage_struct_array_defaults_source = 'module main

struct Defs {
	idx int
mut:
	spawn    []string
	callback []string
	counts   map[string]int
	limit    int = 7
}

fn fill(n int) []Defs {
	mut defs := []Defs{len: n}
	for i in 0 .. n {
		defs[i].spawn << "spawn " + i.str()
		defs[i].spawn << "again"
		defs[i].callback << "cb"
		defs[i].counts["k"] = i
	}
	return defs
}

fn main() {
	defs := fill(3)
	assert defs.len == 3
	for i, d in defs {
		assert d.spawn == ["spawn " + i.str(), "again"]
		assert d.callback == ["cb"]
		assert d.counts["k"] == i
		assert d.limit == 7
	}
	mut more := []Defs{len: 2, cap: 4}
	more[1].spawn << "x"
	assert more[1].spawn == ["x"]
	assert more[0].limit == 7
	empty := []Defs{}
	assert empty.len == 0
	println("ok")
}
'

// `[]Struct{len: n}` gives every element the struct's default value. A zeroed element
// would hold dynamic array fields with element_size == 0, so appending to them copied
// no data (cmd/v's parallel cgen merge crashed on that), and maps without their hash
// functions.
fn test_fastc_struct_array_elements_get_struct_defaults() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_storage_case('struct_array_defaults')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}

const fastc_storage_unsafe_block_value_source = 'module main

fn joined_key(prefix string, name string) string {
	mut key_buf := [32]u8{}
	key_len := prefix.len + 1 + name.len
	key := if key_len <= key_buf.len {
		unsafe {
			key_start := &u8(&key_buf[0])
			vmemcpy(key_start, prefix.str, prefix.len)
			key_start[prefix.len] = `.`
			vmemcpy(key_start + prefix.len + 1, name.str, name.len)
			tos(key_start, key_len)
		}
	} else {
		prefix + "." + name
	}
	return key.clone()
}

fn block_values(n int) int {
	x := unsafe {
		mut a := n + 1
		a *= 2
		a
	}
	y := match n {
		1 {
			unsafe {
				b := n * 10
				b + 1
			}
		}
		else {
			7
		}
	}
	return x + y
}

fn main() {
	assert joined_key("mod", "name") == "mod.name"
	assert joined_key("m".repeat(40), "x").len == 42
	assert block_values(1) == 15
	assert block_values(2) == 13
	println("ok")
}
'

// An `unsafe { ... }` block used as a value may declare locals before its value, as
// the stack-buffer key in vlib/v/types/checker_tail.v does inside an if-expression.
// It is lowered as a statement expression rather than read transparently.
fn test_fastc_unsafe_block_with_statements_as_a_value() {
	$if !macos && !linux {
		return
	}
	run := run_fastc_storage_case('unsafe_block_value')
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok', run.output
}
