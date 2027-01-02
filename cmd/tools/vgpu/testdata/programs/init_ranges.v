// `x in from .. to`, and enum values as indices.
enum Part {
	first
	second
	third
}

fn digit(c u8) bool {
	return c in `0` .. `9` || c == `9`
}

fn main() {
	s := 'a5z'
	for c in s {
		print('${digit(c)} ${c !in `a` .. `z`} ')
	}
	println('')
	x := 5
	println('${x in 1 .. 6} ${x in 1 .. 5} ${x in 5 .. 6} ${x in 9 .. 1} ${x !in 1 .. 5}')
	println(x in 1 .. x)
	println(x + 1 in 2 + 3 .. x * 2)
	r := `b`
	if r in `a` .. `c` && r != `a` {
		println('rune')
	}
	n := -3
	println('${n in -5 .. -1} ${n in -2 .. 4}')
	big := u64(0xffffffffffffff00)
	println(big in u64(5) .. u64(0xffffffffffffffff))
	println(u64(3) in u64(5) .. big)
	wide := i64(1) << 40
	println('${wide in 1 .. 7} ${wide in 1 .. wide + 1}')
	fixed := [4, 5, 6]!
	p := Part.second
	println('${fixed[p]} ${fixed[Part.third]}')
	mut list := [4, 5, 6]
	list[p] = 30
	list[Part.third]++
	println('${list[p]} ${list[2]}')
	mut rows := [[1], [2]]
	rows[p][0] += 2
	println(rows[Part.second][0])
	println(s[p])
	pair := [1, 2]
	println(pair[p] or { 7 })
	println(pair[Part.third] or { 7 })
}
