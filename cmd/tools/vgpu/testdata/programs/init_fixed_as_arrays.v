// Fixed arrays where an array is expected, and `[]` at the end of a line.
const table = [1, 2, 3]!
const names = ['a', 'b']!

struct Range {
	lo u32
	hi u32
}

struct Tables {
	ranges []Range
	first  int
	names  []string
}

struct Lists {
	fixed [3]int
	list  []int
}

fn sum(a []int) int {
	mut s := 0
	for x in a {
		s += x
	}
	return s
}

fn count(s string, a []string) int {
	return s.len + a.len
}

fn listed() []int {
	return table
}

fn fixed() [3]int {
	return table
}

fn (l Lists) keep(a []int) []int {
	return a
}

fn main() {
	println(sum(table))
	println(count('xy', names))
	mut f := [4, 5]!
	println(sum(f))
	println(sum([3]int{}))
	println(sum(fixed()))
	println(listed().len)
	l := Lists{
		fixed: table
		list:  table
	}
	println(sum(l.fixed) + sum(l.list))
	mut kept := l.keep(f)
	f[0] = 9
	println(kept[0])
	kept = table
	kept[1] = 7
	println('${kept[1]} ${table[1]} ${kept.len}')
	rows := [][]int{len: 2, init: table}
	println(rows[1].len)
	t := Tables{
		ranges: []
		first:  2
		names:  []
	}
	println(t.ranges.len + t.first + t.names.len)
}
