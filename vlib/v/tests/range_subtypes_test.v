import os

fn test_range_subtypes() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_subtypes_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'ranges.v')
	source := 'type Percent = int in 0..100
fn identity(n int) int { return n }
fn main() {
 mut p := Percent(identity(0))
 p = identity(100)
 assert int(p) == Percent.max
 assert Percent.min == 0
}'
	os.write_file(path, source)!
	command := [@VEXE, 'run', path]
	good := os.exec(command)
	assert good.exit_code == 0, good.output
	for bad in [source.replace('identity(0)', 'identity(-1)'),
		source.replace('identity(100)', 'identity(101)')] {
		os.write_file(path, bad)!
		result := os.exec(command)
		assert result.exit_code != 0 && result.output.contains('outside integer range 0..100'), result.output
	}
	os.write_file(path, source.replace('identity(0)', '101'))!
	literal := os.exec(command)
	assert literal.exit_code != 0 && literal.output.contains('outside Percent range'), literal.output
	os.write_file(path, source.replace('0..100', '100..0'))!
	empty := os.exec(command)
	assert empty.exit_code != 0 && empty.output.contains('empty integer range'), empty.output
}

fn test_range_function_contexts() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_functions_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'functions.v')
	command := [@VEXE, 'run', path]
	source := 'type Percent = int in 0..100
struct Sample {}
fn take(p Percent) int { return int(p) }
fn (s Sample) take(n int) int { return n }
fn outer() Percent {
	f := fn () int { return 200 }
	assert f() == 200
	return Percent(42)
}
fn main() {
	mut x := 42
	read := fn (x Percent) int { return int(x) }
	x = 200
	assert x == 200
	assert read(Percent(11)) == 11
	assert int(outer()) == 42
	assert Sample{}.take(200) == 200
	assert take(100) == 100
	g := fn () Percent { return 99 }
	assert int(g()) == 99
}'
	os.write_file(path, source)!
	valid := os.exec(command)
	assert valid.exit_code == 0, valid.output
	for bad in [source.replace('take(100)', 'take(101)'), source.replace('return 99', 'return 102')] {
		os.write_file(path, bad)!
		rejected := os.exec(command)
		assert rejected.exit_code != 0 && rejected.output.contains('outside Percent range'), rejected.output
	}
}

fn test_range_container_storage() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_storage_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'storage.v')
	source := 'type Slot = int in 1..8
fn number(n int) int { return n }
fn update(mut slots []Slot, n int) { slots[0] = n }
fn main() {
 mut slots := []Slot{len: 1, init: 1}
 slots << 2
 slots << [Slot(3)]
 update(mut slots, 4)
 mut fixed := [2]Slot{init: 5}
 fixed[1] = 6
 mut table := map[string]Slot{}
 table["x"] = 7
 mut copy := [Slot(1), Slot(2), Slot(3)]
 copy[2] = 8
 assert int(slots[0]) == 4 && int(fixed[1]) == 6 && int(table["x"]) == 7
}'
	os.write_file(path, source)!
	ok := os.exec([@VEXE, 'run', path])
	assert ok.exit_code == 0, ok.output
	for before, after in {
		'map[string]Slot{}':  'map[string]Slot{"x": 9}'
		'[2]Slot{init: 5}':   '[2]Slot[1, 9]'
		'slots << 2':         'slots[0], slots[0] = 8, 9'
		'slots << [Slot(3)]': 'mut x := Slot(1) unsafe { ptr := &x\n *ptr = 9 }'
		'init: 1':            'init: 9'
		', init: 1':          ''
		'init: 5':            ''
		'<< 2':               '<< 9'
		'fixed[1] = 6':       'fixed[1] = 9'
		'table["x"] = 7':     'table["x"] = 9'
		'copy[2] = 8':        'copy[2] = 9'
		'[Slot(3)]':          '[Slot(3), 9]'
	} {
		os.write_file(path, source.replace(before, after))!
		bad := os.exec([@VEXE, '-check', path])
		assert bad.exit_code != 0 && bad.output.contains('outside Slot range'), '${before}: ${bad.output}'
	}
	for bad in [source.replace('slots, 4', 'slots, 9'), source.replace('<< 2', '<< number(9)'),
		source.replace('= 7\n', '= number(9)\n')] {
		os.write_file(path, bad)!
		result := os.exec([@VEXE, 'run', path])
		assert result.exit_code != 0 && result.output.contains('outside integer range'), result.output
	}
}

fn test_dynamic_range_array_transfers() ! {
	dir := os.join_path(os.vtmp_dir(), 'range_batch_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'main.v')
	source := 'type Slot = int in 1..8
fn batch(mut calls []int) []int {
 calls[0]++
 return [1, 2]
}
fn first(values []Slot) int { return int(values[0]) }
fn main() {
 mut calls := [0]
 mut slots := []Slot{}
 slots << batch(mut calls)
 values := [3, 4]
 slots << values
 assert calls[0] == 1
 assert slots.len == 4
 assert first(slots) == 1
}'
	os.write_file(path, source)!
	ok := os.exec([@VEXE, 'run', path])
	assert ok.exit_code == 0, ok.output
	for invalid in [source.replace('[1, 2]', '[1, 9]'), source.replace('[3, 4]', '[9, 4]'),
		source.replace('slots << values', 'slots = [Slot(2), Slot(3)]\n slots = values.clone()').replace('[3, 4]', '[9, 4]'),
		source.replace('slots << values', 'println(first(values))').replace('[3, 4]', '[9, 4]'),
		source.replace(') []int {', ') []Slot {').replace('return [1, 2]', 'return [1, 9]')] {
		os.write_file(path, invalid)!
		bad := os.exec([@VEXE, 'run', path])
		assert bad.exit_code != 0 && bad.output.contains('outside integer range'), '${invalid}\n${bad.output}'
	}
}
