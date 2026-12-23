import os

fn test_named_arguments_enum_indices_and_ranges() ! {
	dir := os.join_path(os.vtmp_dir(), 'assoc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	command := [@VEXE, 'run', src]
	associations := 'enum Color { red green blue }
fn move(x int, y int) int { return 10*x+y }
fn main() {
 mut counts := [Color]int{}
 counts[Color.green] = 7
 assert counts[.green] == 7
 key := Color.green
 assert counts[key] == 7
 assert counts.len == 3
 assert move(y: 2, x: 1) == 12
}
'
	ranges := 'type Percent = int in 0..100
fn level(p Percent) int {
 return match p {
  0...49 { 0 }
  50...100 { 1 }
 }
}
fn main(){
 assert level(Percent(51)) == 1
 mut next := Percent.min
 for i in Percent.range {
  assert i == next
  next++
 }
 assert next == Percent.max + 1
}
'
	for example in [associations, ranges] {
		os.write_file(src, example)!
		ok := os.exec(command)
		assert ok.exit_code == 0, ok.output
	}
	for bad, reason in {
		associations.replace('y: 2', 'x: 2'):     'repeated named argument'
		associations.replace('Color.green', '1'): 'expected a member'
		ranges.replace('50...', '51...'):         'does not cover 50'
	} {
		os.write_file(src, bad)!
		rejected := os.exec(command)
		assert rejected.exit_code != 0 && rejected.output.contains(reason), rejected.output
	}
}

fn test_enum_array_signatures_and_named_methods() ! {
	dir := os.join_path(os.vtmp_dir(), 'enum_signatures_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'palette.v'), 'module main
enum Color { red green blue }
enum Other { red green blue }
struct Palette {
mut:
 counts [Color]int
}
fn make_counts() [Color]int { return [Color]int{} }
fn read(counts [Color]int, key Color) int { return counts[key] }
fn move(y int, x int) int { return 10*y+x }
fn (p Palette) move(x int, y int) int { return 10*x+y+p.counts[.blue] }
')!
	os.write_file(os.join_path(dir, 'plain.v'), 'module main
fn first() int {
 counts := make_counts()
 return counts[.red]
}')!
	path := os.join_path(dir, 'main.v')
	source := 'module main
fn main(){
 mut p := Palette{}
 p.counts[.blue] = 4
 mut counts := make_counts()
 counts[.red] = 7
 assert read(counts, .red) == 7
 assert first() == 0
 assert p.move(y: 2, x: 1) == 16
 assert move(x: 2, y: 3) == 32
}'
	os.write_file(path, source)!
	ok := os.exec([@VEXE, 'run', dir])
	assert ok.exit_code == 0, ok.output
	for invalid, message in {
		source.replace('p.counts[.blue]', 'p.counts[Other.blue]'): 'expected a member of `Color`'
		source.replace('counts[.red]', 'counts[1]'):               'expected a member of `Color`'
		source.replace('y: 2', 'x: 2'):                            'repeated named argument'
	} {
		os.write_file(path, invalid)!
		bad := os.exec([@VEXE, '-check', dir])
		assert bad.exit_code != 0 && bad.output.contains(message), bad.output
	}
}

fn test_imported_enum_parameter_and_named_method() ! {
	dir := os.join_path(os.vtmp_dir(), 'enum_import_${os.getpid()}')
	lib := os.join_path(dir, 'colors')
	os.mkdir_all(lib)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(lib, 'colors.v'), 'module colors
pub enum Color { red green blue }
pub struct Palette {}
pub fn (p Palette) move(x int, y int) int { return x*10+y }
')!
	os.write_file(os.join_path(dir, 'main.v'), 'module main
import colors as c
fn read(a [c.Color]int, k c.Color) int { return a[k] }
fn main(){
 p := c.Palette{}
 assert p.move(y: 2, x: 1) == 12
 a := [c.Color]int{}
 assert read(a, .red) == 0
}')!
	ok := os.exec([@VEXE, 'run', dir])
	assert ok.exit_code == 0, ok.output
}
