import os
import v.compiler_tests.testdir

fn test_each_module_resolves_a_bare_import_to_its_own_child() ! {
	directory := testdir.create('nested_imports')!
	defer { os.rmdir_all(directory) or {} }
	os.write_file(os.join_path(directory, 'v.mod'), "Module { name: 'probe' }")!
	for name, value in {
		'west': 11
		'east': 21
	} {
		parent := os.join_path(directory, name)
		child := os.join_path(parent, 'leaf')
		os.mkdir_all(child)!
		os.write_file(os.join_path(parent, '${name}.v'), 'module ${name}\nimport leaf\npub fn tag() int { return leaf.tag() }\n')!
		os.write_file(os.join_path(child, 'leaf.v'), 'module leaf\npub fn tag() int { return ${value} }\n')!
	}
	main_path := os.join_path(directory, 'main.v')
	for imports in ['import west\nimport east', 'import east\nimport west'] {
		os.write_file(main_path, '${imports}\nfn main() { println(west.tag()); println(east.tag()) }\n')!
		result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', main_path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '11\n21'
	}
	os.write_file(main_path, 'import east.leaf as east_leaf\nimport west\nimport east\nfn main() { println(west.tag()); println(east.tag()); println(east_leaf.tag()) }\n')!
	for _ in 0 .. 2 {
		result := os.exec([@VEXE, '-gc', 'none', 'run', main_path])
		assert result.exit_code == 0, result.output
		assert result.output.trim_space() == '11\n21\n21'
	}
}

// `lib.app.zone` imports `lib.zone`, and both declare symbols of the same names. The generic
// calls make the compiler annotate the lowered code again, where the types and the array
// lengths of a module must not be read through an import of its own name (issue #35936).
fn test_a_module_is_kept_apart_from_an_imported_module_of_its_name() ! {
	directory := testdir.create('own_name_import')!
	defer { os.rmdir_all(directory) or {} }
	for path, source in {
		'v.mod':                    "Module { name: 'probe' }"
		'lib/zone/zone.txt':        'ab'
		'lib/zone/zone.v':          "module zone

const text = \$embed_file('zone.txt').to_string()

pub const limit = 5

pub enum Level {
	low  = 2
	high = 4
}

struct State {
mut:
	label  string
	number ?int
}

pub struct Shared {
pub mut:
	label string
}

const state = &State{}

pub fn number() int {
	mut s := unsafe { state }
	return s.number or {
		s.number = text.len
		text.len
	}
}

pub fn shared_value() Shared {
	return Shared{'outer'}
}
"
		'lib/app/zone/zone.v':      "module zone

import lib.zone

pub const limit = 7

struct State {
mut:
	number ?int
	list   []int
}

pub struct Shared {
pub mut:
	total f64
}

pub struct Far {
pub:
	data [zone.limit]u8
}

const state = &State{}

pub fn next() int {
	mut s := unsafe { state }
	return s.number or {
		n := zone.number() + 1
		s.number = n
		s.list << n
		s.list[0]
	}
}

pub fn both() string {
	mut own := Shared{1.5}
	mut other := zone.shared_value()
	change := fn [mut own, mut other] () string {
		own.total += 1
		other.label += '!'
		return '\${own.total} \${other.label}'
	}
	return '\${change()} \${zone.limit + 1} \${limit}'
}

pub fn defaults() string {
	one := Defaults{}
	two := []Defaults{len: 2}
	other := '\${zone.limit} \${zone.number()} \${int(zone.Level.high)}'
	return '\${one.limit} \${one.number} \${int(one.level)} \${two[1].limit} \${two[1].number} \${int(two[1].level)} \${other}'
}
"
		'lib/app/zone/defaults.v':  'module zone

pub enum Level {
	low  = 3
	high = 9
}

// This file does not import `lib.zone`, so its defaults name its own module.
pub struct Defaults {
pub:
	limit  int   = zone.limit
	number int   = zone.number()
	level  Level = zone.Level.high
}

fn number() int {
	return 70
}
'
		'lib/app/zone/zone_test.v': 'module zone

fn same[T](value T) T {
	return value
}

fn test_next() {
	assert same(next()) == 3
}
'
		'third/zone/zone.v':        "module zone

pub struct Shared {
pub mut:
	name string
	n    int
}

pub fn shared_value() Shared {
	return Shared{'third', 8}
}
"
		'user/user.v':              'module user

import third.zone

pub fn value() zone.Shared {
	return zone.shared_value()
}
'
		'deep/deep.v':              "module deep

import user
import lib.app.zone

fn same[T](value T) T {
	return value
}

pub fn next() string {
	mut value := same(user.value())
	value.n++
	read := fn [value] () int {
		return value.n
	}
	return '\${read()} \${zone.next()}'
}
"
		'first.v':                  'module main

import user

fn main() {
	println(user.value().n)
}
'
		'second.v':                 "module main

import user
import lib.app.zone

struct Buffer {
	data [zone.limit]u8
}

fn size(row [zone.limit]int) int {
	return row.len
}

fn same[T](value T) T {
	return value
}

fn main() {
	println('\${same(zone.next())} \${same(zone.both())}')
	buffer := Buffer{}
	far := zone.Far{}
	println('\${buffer.data.len} \${sizeof(Buffer)} \${size([zone.limit]int{})} \${far.data.len}')
	mut value := same(user.value())
	value.n++
	read := fn [value] () int {
		return value.n
	}
	println('\${same(user.value()).name} \${read()}')
	println(zone.defaults())
	made := zone.Defaults{}
	println('\${made.limit} \${made.number} \${int(made.level)}')
}
"
		'lib/app/edge/edge.v':      'module edge

import lib.zone as edge

pub const limit = 7

pub struct Row {
pub:
	near [limit]u8
	far  [edge.limit]u8
}
'
		'alias.v':                  "module main

import lib.app.edge

fn main() {
	row := edge.Row{}
	println('\${row.near.len} \${row.far.len}')
}
"
		'last.v':                   'module main

import user
import deep

fn main() {
	println(deep.next())
	println(user.value().n)
}
'
	} {
		file := os.join_path(directory, path.replace('/', os.path_separator))
		os.mkdir_all(os.dir(file))!
		os.write_file(file, source)!
	}
	test_path := os.join_path(directory, 'lib', 'app', 'zone', 'zone_test.v')
	// The first program stores `third.zone` in the module cache under the short name, which the
	// others must not take. The last one names it before `lib.app.zone`, in the same wave of
	// imports. The last round reads what the round before stored.
	// `v run` writes the program beside its source: no source here can have the name of a folder.
	for flags in [['-nocache'], []string{}, []string{}] {
		mut arguments := [@VEXE, '-gc', 'none']
		arguments << flags
		for program, expected in {
			'first.v':  '8'
			'second.v': '3 2.5 outer! 6 7\n7 7 7 5\nthird 9\n7 70 9 7 70 9 5 2 4\n7 70 9'
			'alias.v':  '7 5'
			'last.v':   '9 3\n8'
		} {
			mut run_arguments := arguments.clone()
			run_arguments << ['run', os.join_path(directory, program)]
			result := os.exec(run_arguments)
			assert result.exit_code == 0, '${flags} ${program}: ${result.output}'
			assert result.output.trim_space().split_into_lines() == expected.split_into_lines(), '${flags} ${program}: ${result.output}'
		}
		arguments << test_path
		test_result := os.exec(arguments)
		assert test_result.exit_code == 0, '${flags}: ${test_result.output}'
	}
}

// A module that imports its own name is checked like any other one.
fn test_a_local_cannot_have_the_name_of_an_import_that_is_the_name_of_the_module() ! {
	directory := testdir.create('own_name_local')!
	defer { os.rmdir_all(directory) or {} }
	for path, source in {
		'v.mod':               "Module { name: 'probe' }"
		'main.v':              'module main

import lib.app.zone

fn main() {
	println(zone.next())
}
'
		'lib/zone/zone.v':     'module zone

pub fn number() int {
	return 2
}
'
		'lib/app/zone/zone.v': 'module zone

import lib.zone

fn before() int {
	return zone.number()
}

pub fn next() int {
	zone := before()
	return zone + 1
}
'
	} {
		file := os.join_path(directory, path.replace('/', os.path_separator))
		os.mkdir_all(os.dir(file))!
		os.write_file(file, source)!
	}
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(directory, 'main.v')])
	assert result.exit_code != 0, result.output
	assert result.output.contains('zone.v:10:2: error: duplicate of an import symbol `zone`'), result.output
}

// `main` and `dims` import different modules as `units`. One of them can have `units` as its full
// path: the length of an array still names the module that its own file imports, also where the
// other file uses the type.
fn test_an_array_length_names_the_import_of_its_own_file() ! {
	directory := testdir.create('array_length_imports')!
	defer { os.rmdir_all(directory) or {} }
	user := "
pub struct Holder {
pub:
	data [units.width]u8
	grid [units.width][units.width + 1]u8
}

pub fn ones() [units.width]int {
	return [units.width]int{init: 1}
}

pub fn lengths() string {
	one := [units.width]int{}
	sum := [units.width + 1]int{}
	product := [units.width * more.factor]int{}
	grid := [units.width][units.width * 2]int{}
	list := [][units.width]int{len: 1}
	level := [int(units.Level.high)]int{}
	mut steps := 0
	for _ in ones() {
		steps++
	}
	return '\${one.len} \${sum.len} \${product.len} \${grid.len} \${grid[0].len} \${list[0].len} \${level.len} \${steps} \${sizeof(Holder)}'
}
"
	main_body := '
fn main() {
	println(dims.lengths())
	println(lengths())
	theirs := dims.Holder{}
	println("\${theirs.data.len} \${theirs.grid.len} \${theirs.grid[0].len} \${dims.ones().len} \${ones().len}")
	println(dims.ones())
	println(units.own_width() + int(sizeof(units.Own)))
}
'
	mut sources := {
		'v.mod':       "Module { name: 'probe' }"
		'more/more.v': 'module more\n\npub const factor = 2\n'
	}
	for path, width in {
		'lib/units':   5
		'other/units': 6
		'units':       7
		'wide':        8
	} {
		name := path.all_after_last('/')
		sources['${path}/${name}.v'] = 'module ${name}

pub enum Level {
	low
	high = ${width - 3}
}

pub const width = ${width}

pub struct Own {
pub:
	data [${name}.width]u8
}

pub fn own_width() int {
	return [${name}.width]int{}.len
}
'
	}
	lengths := fn (width int) string {
		return '${width} ${width + 1} ${width * 2} ${width} ${width * 2} ${width} ${width - 3} ${width} ${width + width * (width + 1)}'
	}
	// The modules that `dims` and `main` import as `units`, and their widths.
	for case in [
		['lib.units', '5', 'other.units', '6'],
		['lib.units', '5', 'units', '7'],
		['units', '7', 'lib.units', '5'],
		['lib.units', '5', 'wide as units', '8'],
	] {
		theirs, ours := case[1].int(), case[3].int()
		sources['dims/dims.v'] = 'module dims\n\nimport ${case[0]}\nimport more\n' + user
		for imports in ['import dims\nimport ${case[2]}', 'import ${case[2]}\nimport dims'] {
			sources['main.v'] = 'module main\n\n${imports}\nimport more\n' + user + main_body
			for path, source in sources {
				file := os.join_path(directory, path.replace('/', os.path_separator))
				os.mkdir_all(os.dir(file))!
				os.write_file(file, source)!
			}
			result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run',
				os.join_path(directory, 'main.v')])
			assert result.exit_code == 0, '${case} ${imports}: ${result.output}'
			ones := []int{len: theirs, init: 1}
			assert result.output.trim_space().split_into_lines() == [
				lengths(theirs),
				lengths(ours),
				'${theirs} ${theirs} ${theirs + 1} ${theirs} ${ours}',
				'${ones}',
				'${ours * 2}',
			], '${case} ${imports}: ${result.output}'
		}
	}
}

// `units` is the full path of a module, and `foreign` imports `lib.units` under the same name.
// The type of a length keeps the text that the program without `foreign` has.
fn test_a_full_module_path_stays_the_text_of_an_array_length() ! {
	directory := testdir.create('array_length_text')!
	defer { os.rmdir_all(directory) or {} }
	units := 'module units

pub const width = WIDTH
pub const twice = width * 2
pub const half = width / 2
pub const small = u8(width)
pub const rest = -width + 20
'
	for path, source in {
		'v.mod':               "Module { name: 'probe' }"
		'units/units.v':       units.replace('WIDTH', '7')
		'lib/units/units.v':   units.replace('WIDTH', '5')
		'shapes/shapes.v':     'module shapes

import units

struct Held {
	a [units.width]int
}

pub struct Pair {
pub:
	grid [units.width][units.half]u8
	more ?[units.width]int
}

pub struct Box[T] {
pub:
	v T
}

pub type Row = [units.width]int
pub type Count = fn ([units.width]int) int
pub type Text = string | [units.width]int

pub const size = units.width + 1

pub fn make() [units.width]int {
	return Held{}.a
}

pub fn count(a [units.width]int) int {
	return a.len
}

pub fn show(s Text) string {
	return s.str()
}

pub fn box[T](v T) Box[T] {
	return Box[T]{v}
}

pub fn sized() int {
	return [size]int{}.len
}
'
		'foreign/foreign.v':   "module foreign

import lib.units
import shapes

const size = units.width + 1

pub fn texts() string {
	text := shapes.Text(shapes.make())
	row := shapes.Row(shapes.make())
	count := shapes.Count(shapes.count)
	return '\${shapes.show(text)} \${shapes.show(shapes.make())} \${row} \${count(shapes.make())} \${units.width} \${[size]int{}.len}'
}
"
		'main.v':              "module main

import units
import shapes
import foreign

struct Sizes {
	a [units.twice]u8
	b [units.half]u8
	c [units.small]u8
	d [units.rest]u8
}

struct Mine {
	x [units.width]int
}

fn mine() [units.width]int {
	return Mine{}.x
}

fn main() {
	sizes := Sizes{}
	println('\${sizes.a.len} \${sizes.b.len} \${sizes.c.len} \${sizes.d.len} \${sizeof(Sizes)}')
	println(shapes.make())
	println(foreign.texts())
	println(shapes.box(mine()).str().replace('\\n', ''))
	println(shapes.box(shapes.make()).str().replace('\\n', ''))
	println('\${typeof(shapes.make()).name} \${shapes.sized()}')
}
"
		'only_foreign/main.v': "module main

import shapes
import lib.units

fn main() {
	pair := shapes.Pair{}
	println('\${pair.grid.len} \${pair.grid[0].len} \${pair.more == none} \${shapes.count(shapes.make())}')
	for i, v in shapes.make() {
		print('\${i}\${v} ')
	}
	println(units.width)
	println(shapes.make()[..].map(it + 1))
	mut rows := []shapes.Row{}
	rows << shapes.make()
	println(rows)
}
"
	} {
		file := os.join_path(directory, path.replace('/', os.path_separator))
		os.mkdir_all(os.dir(file))!
		os.write_file(file, source)!
	}
	zeros := '[0, 0, 0, 0, 0, 0, 0]'
	for flags in [['-nocache'], []string{}, []string{}] {
		for program, expected in {
			'main.v':              '14 3 7 13 37
${zeros}
Text(${zeros}) Text(${zeros}) shapes.Row(${zeros}) 7 5 6
shapes.Box[[units.width]int]{    v: ${zeros}}
shapes.Box[[units.width]int]{    v: ${zeros}}
[units.width]int 8'
			'only_foreign/main.v': '7 3 true 7
00 10 20 30 40 50 60 5
[1, 1, 1, 1, 1, 1, 1]
[shapes.Row(${zeros})]'
		} {
			mut arguments := [@VEXE, '-gc', 'none']
			arguments << flags
			arguments << ['run', os.join_path(directory, program.replace('/', os.path_separator))]
			result := os.exec(arguments)
			assert result.exit_code == 0, '${flags} ${program}: ${result.output}'
			assert result.output.trim_space().split_into_lines() == expected.split_into_lines(), '${flags} ${program}: ${result.output}'
		}
	}
}

// The default of a field names the modules of the file that declares it, also in a file of the
// module where `zone` is another module.
fn test_a_field_default_uses_the_import_of_its_own_file() ! {
	directory := testdir.create('own_name_default')!
	defer { os.rmdir_all(directory) or {} }
	zone := 'module zone

pub const limit = LIMIT

pub enum Level {
	low  = LIMIT
	high = LIMIT0
}

pub struct Shared {
pub:
	n int = LIMIT
}

pub struct Box[T] {
pub:
	v T
}

pub fn Shared.make(n int) Shared {
	return Shared{
		n: n * LIMIT
	}
}

pub fn number() int {
	return LIMIT
}
'
	defaults := 'pub struct Defaults {
pub:
	limit   int  = zone.limit
	call    int  = zone.number()
	made    zone.Shared = zone.Shared.make(2)
	literal zone.Shared = zone.Shared{}
	list    []zone.Shared = [zone.Shared{}, zone.Shared.make(3)]
	many    []zone.Shared = []zone.Shared{len: 1}
	named   map[string]zone.Shared = {
		"a": zone.Shared{}
	}
	boxed   int = zone.Box[zone.Shared]{}.v.n
	text    string = zone.Level.high.str()
	level   int = int(zone.Level.high)
	row     [zone.limit]int = [zone.limit]int{}
	matched int = match zone.Level.low {
		.low { 11 }
		.high { 12 }
	}
}

// Created in `main`, which has other names for both modules.
pub struct Made {
pub:
	x zone.Shared = zone.Shared.make(2)
	y []zone.Shared = [zone.Shared.make(1)]
}
'
	maker := 'pub fn made() Defaults {
	return Defaults{}
}
'
	importing := 'module zone

import lib.zone

pub fn other() int {
	return zone.limit
}

'
	mut sources := {
		'v.mod':               "Module { name: 'probe' }"
		'lib/zone/zone.v':     zone.replace('LIMIT', '5')
		'lib/app/zone/zone.v': zone.replace('LIMIT', '7')
		'main.v':              "module main

import lib.app.zone as inner
import lib.zone as outer

fn main() {
	d := inner.made()
	made := inner.Made{}
	println('\${made.x.n} \${made.y.map(it.n)} \${outer.limit}')
	println('\${d.limit} \${d.call} \${d.made.n} \${d.literal.n} \${d.list.map(it.n)} \${d.many[0].n} \${d.named['a'].n} \${d.boxed} \${d.text} \${d.level} \${d.row.len} \${d.matched} \${inner.other()}')
}
"
	}
	for limit in [7, 5] {
		// The defaults are in the file without the import, and then in the one with it.
		sources['lib/app/zone/plain.v'] = 'module zone\n\n' + if limit == 7 {
			defaults
		} else {
			maker
		}
		sources['lib/app/zone/importing.v'] = importing + if limit == 7 { maker } else { defaults }
		for path, source in sources {
			file := os.join_path(directory, path.replace('/', os.path_separator))
			os.mkdir_all(os.dir(file))!
			os.write_file(file, source)!
		}
		n := limit
		for flags in [['-nocache'], []string{}, []string{}] {
			mut arguments := [@VEXE, '-gc', 'none']
			arguments << flags
			arguments << ['run', os.join_path(directory, 'main.v')]
			result := os.exec(arguments)
			assert result.exit_code == 0, '${flags} ${limit}: ${result.output}'
			assert result.output.trim_space() == '${2 * n} [${n}] 5\n${n} ${n} ${2 * n} ${n} [${n}, ${3 * n}] ${n} ${n} ${n} high ${n}0 ${n} 11 5', '${flags} ${limit}: ${result.output}'
		}
	}
}

// A file of `lib.app.zone` that does not import `lib.zone` means its own module by `zone`.
fn test_a_file_without_the_import_can_name_its_own_module() ! {
	directory := testdir.create('own_name_without_import')!
	defer { os.rmdir_all(directory) or {} }
	zone := 'module zone

pub const limit = LIMIT
pub const words = ["wLIMIT"]

pub enum Level {
	low  = LIMIT1
	high = LIMIT2
}

pub struct Shared {
pub:
	n int = LIMIT
}

pub struct Box[T] {
pub:
	v T
}

pub fn Shared.make(n int) Shared {
	return Shared{
		n: n * LIMIT
	}
}
'
	others := '
pub fn made() ?Shared {
	return none
}

pub fn doubled[T](value T) string {
	return "other"
}

pub fn empty[T]() string {
	return "other"
}
'
	for path, source in {
		'v.mod':                    "Module { name: 'probe' }"
		'main.v':                   'module main

import lib.app.zone

fn main() {
	println(zone.all().join("|"))
	println(zone.calls())
	println(zone.other())
}
'
		'lib/zone/zone.v':          zone.replace('LIMIT', '5') + others
		'lib/app/zone/zone.v':      zone.replace('LIMIT', '7')
		'lib/app/zone/importing.v': 'module zone

import lib.zone

pub fn other() int {
	return zone.limit
}
'
		'lib/app/zone/plain.v':     "module zone

pub interface Source {
	get() !zone.Shared
}

pub type Any = zone.Shared | zone.Level | []zone.Shared | zone.Box[int]
pub type Pick = fn (a zone.Shared, b ...zone.Level) ?zone.Shared

pub struct Holder {
	zone.Shared
pub mut:
	levels map[string][]zone.Level
	box    zone.Box[zone.Shared]
}

pub fn (s Shared) get() !zone.Shared {
	return s
}

fn name[T](_ T) string {
	return T.name
}

fn text(value zone.Any) string {
	return match value {
		zone.Shared { 'shared\${value.n}' }
		zone.Level { 'level\${int(value)}' }
		[]zone.Shared { 'list\${value.len}' }
		zone.Box[int] { 'box\${value.v}' }
	}
}

fn pick(a zone.Shared, b ...zone.Level) ?zone.Shared {
	return if b.len > 1 { a } else { none }
}

pub fn (zone Shared) receiver() int {
	return zone.n
}

fn made() ?zone.Shared {
	return zone.Shared.make(1)
}

fn doubled[T](value T) string {
	return '\${T.name}\${value}'
}

fn empty[T]() string {
	return T.name
}

struct Pair[T] {
	value T
	other zone.Shared
}

// These have the names of functions of `lib.zone`.
pub fn calls() string {
	return '\${zone.Level.high == .high} \${zone.Level.high in [.low, .high]} \${match zone.Level.high { .low { 1 } .high { 2 } }} \${zone.Level.high.str()} \${zone.doubled(1)} \${zone.doubled[int](2)} \${zone.empty[zone.Level]()} \${[1, 2].map(zone.doubled(it))} \${(zone.made() or { zone.Shared{ n: 3 } }).n} \${zone.Pair[zone.Shared]{}.other.n}'
}

fn parameter(zone Shared) int {
	return zone.n + zone.receiver()
}

fn locals() []int {
	mut list := []int{}
	for zone in [5, 2] {
		list << zone
	}
	list << [1, 2].map(|zone| zone + 1)
	if zone := made() {
		list << zone.n
	}
	return list
}

pub fn all() []string {
	source := zone.Source(zone.Shared{})
	picked := zone.Pick(zone.pick)
	mut holder := zone.Holder{}
	holder.levels['a'] << zone.Level.high
	return [text(zone.Shared{}), text(zone.Level.low), text([zone.Shared.make(2)]),
		text(zone.Box[int]{ v: 4 }), name(zone.Shared{}), name[zone.Shared](zone.Shared{}),
		name[[]zone.Level]([]), (source.get() or { zone.Shared{ n: 1 } }).n.str(),
		(source is zone.Shared).str(), (source as zone.Shared).n.str(),
		(picked(zone.Shared{}, .low, .high) or { zone.Shared{ n: 1 } }).n.str(),
		'\${holder.levels} \${holder.n} \${holder.box.v.n}', zone.words[0],
		[zone.limit]zone.Shared{}.len.str(), '\${parameter(zone.Shared{ n: 4 })} \${locals()}']
}
"
	} {
		file := os.join_path(directory, path.replace('/', os.path_separator))
		os.mkdir_all(os.dir(file))!
		os.write_file(file, source)!
	}
	result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(directory, 'main.v')])
	assert result.exit_code == 0, result.output
	assert result.output.trim_space().split_into_lines() == [
		"shared7|level71|list1|box4|lib.app.zone.Shared|lib.app.zone.Shared|[]lib.app.zone.Level|7|true|7|7|{'a': [high]} 7 7|w7|7|8 [5, 2, 2, 3, 7]",
		"true true 2 high int1 int2 lib.app.zone.Level ['int1', 'int2'] 7 7",
		'5',
	], result.output
}

// An import in a `$if` branch gives its name to the module too. Only the branch that the build
// uses counts.
fn test_an_array_length_uses_an_import_of_a_compile_time_branch() ! {
	directory := testdir.create('compile_time_imports')!
	defer { os.rmdir_all(directory) or {} }
	mut sources := {
		'v.mod':  "Module { name: 'probe' }"
		'main.v': "module main

import other
import units

struct Mine {
	x [units.width]int
}

fn main() {
	a := other.Held{}
	println('\${other.length()} \${a.x.len} \${a.y.len} \${Mine{}.x.len} \${units.width}')
}
"
	}
	for path, width in {
		'units':       7
		'lib/units':   5
		'third/units': 3
	} {
		sources['${path}/units.v'] = 'module units\n\npub const width = ${width}\n'
	}
	for branches in [
		'$if !never ? {\n\timport lib.units\n}',
		'$if never ? {\n\timport third.units\n} $else {\n\timport lib.units\n}',
		'$if never ? {\n\timport third.units\n} $else $if !never ? {\n\t$if !never ? {\n\t\timport lib.units\n\t}\n}',
		'$if threads {\n\timport third.units\n} $else {\n\timport lib.units\n}',
	] {
		sources['other/other.v'] = 'module other

${branches}

pub struct Held {
pub:
	x [units.width]int
	y [units.width * 2]u8
}

pub fn length() int {
	return [units.width]int{}.len
}
'
		for path, source in sources {
			file := os.join_path(directory, path.replace('/', os.path_separator))
			os.mkdir_all(os.dir(file))!
			os.write_file(file, source)!
		}
		result := os.exec([@VEXE, '-nocache', '-gc', 'none', 'run', os.join_path(directory, 'main.v')])
		assert result.exit_code == 0, '${branches}: ${result.output}'
		assert result.output.trim_space() == '5 5 10 7 7', '${branches}: ${result.output}'
	}
}

// The full path of a module in a message does not move or stretch the underline.
fn test_an_error_in_an_array_length_is_shown_at_the_text_of_the_file() ! {
	directory := testdir.create('array_length_errors')!
	defer { os.rmdir_all(directory) or {} }
	for path, source in {
		'v.mod':             "Module { name: 'probe' }"
		'units/units.v':     'module units\n\npub const width = 7\n'
		'lib/units/units.v': 'module units\n\npub const width = 5\n'
		'foreign/foreign.v': 'module foreign\n\nimport units\n\npub fn width() int {\n\treturn units.width\n}\n'
		'main.v':            'module main

import lib.units
import foreign

fn main() {
	println(foreign.width())
	println([units.nope]int{})
	println([2][units.nope]int{})
	println([units.width][units.nope]int{})
}
'
	} {
		file := os.join_path(directory, path.replace('/', os.path_separator))
		os.mkdir_all(os.dir(file))!
		os.write_file(file, source)!
	}
	result := os.exec([@VEXE, '-nocache', '-check', os.join_path(directory, 'main.v')])
	assert result.exit_code != 0, result.output
	for part in ['main.v:8:11: error: non-constant array bound `lib.units.nope`',
		'\n      |              ~~~~~~~~~~\n', 'main.v:9:20: error:',
		'\n      |                       ~~~~\n', 'main.v:10:30: error:'] {
		assert result.output.contains(part), '${part}: ${result.output}'
	}
}

// A local variable, a parameter or a receiver can have the last name of the module in a file that
// does not import another module of that name. It comes before the functions of the module.
fn test_a_local_value_comes_before_the_own_module_of_its_name() ! {
	directory := testdir.create('own_name_values')!
	defer { os.rmdir_all(directory) or {} }
	for path, source in {
		'v.mod':                "Module { name: 'probe' }"
		'lib/zone/zone.v':      'module zone\n\npub const limit = 5\n'
		'lib/app/zone/far.v':   'module zone\n\nimport lib.zone\n\npub fn far() int {\n\treturn zone.limit\n}\n'
		'lib/app/zone/zone.v':  'module zone

// Each of them also is a field, a method or a method of a builtin type below.
pub fn direct(n int) int {
	return -1
}

pub fn option(n int) ?int {
	return -1
}

pub fn result(n int) !int {
	return -1
}

pub fn many(n ...int) int {
	return -1
}

pub fn method(n int) int {
	return -1
}

pub fn generic[T](value T) string {
	return "-"
}

pub fn first() int {
	return -1
}

pub fn last() int {
	return -1
}

pub fn contains(n int) bool {
	return false
}

pub fn index[T](n T) int {
	return -1
}

pub fn to_upper() string {
	return "-"
}

pub fn keys() []string {
	return ["-"]
}

pub fn wait() int {
	return -1
}

pub const total = -1
'
		'lib/app/zone/local.v': "module zone

fn double(n int) int {
	return n * 2
}

fn maybe(n int) ?int {
	return n * 3
}

fn attempt(n int) !int {
	return n * 4
}

fn amount(n ...int) int {
	return n.len
}

pub struct State {
pub mut:
	direct fn (int) int    = double
	option fn (int) ?int   = maybe
	result fn (int) !int   = attempt
	many   fn (...int) int = amount
	total  int             = 7
}

fn (s State) method(n int) int {
	return s.total + n
}

fn (s State) generic[T](value T) string {
	return '\${T.name}\${value}'
}

fn (zone State) receiver() string {
	return '\${zone.direct(3)} \${zone.method(1)} \${zone.generic(4)} \${zone.total}'
}

fn parameter(zone State) string {
	return '\${zone.direct(3)} \${zone.option(3) or { 0 }} \${zone.result(3) or { 0 }} \${zone.many(1, 2)} \${zone.method(1)} \${zone.generic(4)} \${zone.total}'
}

fn reference(zone &State) string {
	return '\${zone.direct(3)} \${zone.many()} \${zone.method(1)}'
}

fn changed(mut zone State) string {
	zone.total++
	return '\${zone.direct(zone.total)} \${zone.method(1)}'
}

fn list(zone []int) string {
	return '\${zone.first()} \${zone.last()} \${zone.contains(2)}'
}

fn texts(zone []string) string {
	return zone.first() + zone.last()
}

fn fixed(zone [2]int) string {
	return '\${zone.index(8)}'
}

fn state() ?State {
	return State{}
}

fn task() int {
	zone := spawn double(4)
	return zone.wait()
}

fn others() string {
	mut out := []string{}
	{
		zone := State{}
		out << zone.direct(1).str()
	}
	for zone in [State{}] {
		out << zone.direct(2).str()
	}
	if zone := state() {
		out << zone.direct(3).str()
	}
	{
		zone := State{}
		captured := fn [zone] () int {
			return zone.direct(4)
		}
		out << captured().str()
		out << (spawn zone.direct(5)).wait().str()
	}
	passed := fn (zone State) int {
		return zone.direct(6)
	}
	out << passed(State{}).str()
	out << [State{}].map(|zone| zone.direct(7)).str()
	{
		zone := {
			'k': 1
		}
		names := zone.keys()
		out << names
	}
	{
		zone := 'ab'
		out << zone.to_upper()
	}
	out << task().str()
	// Here the name is the module again.
	out << '\${zone.direct(1)} \${zone.first()} \${zone.total}'
	return out.join(' ')
}

pub fn all() []string {
	mut value := State{}
	return [State{}.receiver(), parameter(State{}), reference(&State{}), changed(mut value),
		list([4, 2, 3]), texts(['a', 'b']), fixed([9, 8]!), others()]
}
"
		'main.v':               'module main

import lib.app.zone

fn main() {
	for line in zone.all() {
		println(line)
	}
	println(zone.far())
}
'
	} {
		file := os.join_path(directory, path.replace('/', os.path_separator))
		os.mkdir_all(os.dir(file))!
		os.write_file(file, source)!
	}
	for flags in [['-nocache'], []string{}, []string{}] {
		mut arguments := [@VEXE, '-w', '-gc', 'none']
		arguments << flags
		arguments << ['run', os.join_path(directory, 'main.v')]
		result := os.exec(arguments)
		assert result.exit_code == 0, '${flags}: ${result.output}'
		assert result.output.trim_space().split_into_lines() == [
			'6 8 int4 7',
			'6 9 12 2 8 int4 7',
			'6 0 8',
			'16 9',
			'4 3 true',
			'ab',
			'1',
			'2 4 6 8 10 12 [14] k AB 8 -1 -1 -1',
			'5',
		], '${flags}: ${result.output}'
	}
}
