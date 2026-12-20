import os

fn test_named_arguments_enum_indices_and_ranges() ! {
	dir := os.join_path(os.vtmp_dir(), 'assoc_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	src := os.join_path(dir, 'main.v')
	command := [@VEXE, '-d', 'experimental_associations', '-d', 'experimental_ranges', 'run', src]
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
