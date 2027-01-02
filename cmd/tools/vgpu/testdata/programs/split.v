module main

fn show(s string, sep string, n int) {
	parts := s.split_nth(sep, n)
	println('${n} ${parts.len} ${parts.join('/')}')
}

fn limit(mut log []string, n int) int {
	log << 'n${n}'
	return n
}

fn all(s string, sep string) {
	for n in [-5, 0, 1, 2, 3, 4, 9] {
		show(s, sep, n)
	}
}

fn rows(lines []string) ?int {
	mut total := 0
	for line in lines {
		parts := line.split_nth(' ', 3)
		if parts.len != 3 || parts[2] == '' || '..' in parts[2].split('/') {
			return none
		}
		total += parts[2].len
	}
	return total
}

fn main() {
	all('', '|')
	all('', '')
	all('', 'ab')
	all('a', '|')
	all('|a||b|', '|')
	all('aaaaa', 'aa')
	all('a::b::c::', '::')
	all('::', '::')
	all('Aα猫🙂z', '')
	all('a猫b猫c', '猫')
	line := 'f hash path with spaces'
	println(line.split_nth(' ', 3)[2])
	println(line.split_n(' ', 2).join('|'))
	println(line.split(' ').len)
	key, value := line.split_nth(' ', 2)[0], line.split_nth(' ', 2)[1].split_n(' ', 2)[1]
	println(key + '=' + value)
	mut log := []string{}
	n := 1
	println('a,b,c,d'.split_nth(if n > 0 { ',' } else { ';' }, limit(mut log, n + 1) + n).join(' ') + log[0])
	println(['x=1=2', 'y=3'].map(it.split_nth('=', 2)[1]).join(' '))
	println('${line.split_nth(' ', 2)[1]}')
	println('a b c'.split_nth(' ', 9223372036854775807).len)
	println('a b c'.split_nth(' ', 2305843009213693953).len)
	println(rows(['f h a/b', 'd h c d']) or { -1 })
	println(rows(['f h a/../b']) or { -1 })
	println(rows(['f h']) or { -1 })
}
