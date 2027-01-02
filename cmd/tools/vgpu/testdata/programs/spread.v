module main

struct Point {
	x int
	y int
}

fn tail(args []string, n int) []string {
	return ['self', ...args[..n]]
}

fn command(exe string, flags []string, mode []string, src string) []string {
	return [exe, '-nocache', ...flags, ...mode, '-o', 'out', src, ...flags.map(it + '!')]
}

fn total(ns ...int) int {
	mut sum := 0
	for n in ns {
		sum = sum * 10 + n
	}
	return sum
}

fn trace(s string, mut log []string) []string {
	log << s
	return [s, s]
}

fn main() {
	args := ['a', 'b', 'c']
	empty := []string{}
	println(tail(args, 2).join(' '))
	println(tail(args, 0).len)
	println(command('v', ['-g', '-w'], empty, 'x.v').join(' '))
	println(command('v', empty, ['-prod'], 'x.v').join(' '))
	nums := [1, 2, 3]
	small := [i32(-4), 5]!
	wide := [i32(7), ...small, 8, ...small]
	println(wide.len)
	for w in wide {
		println(w)
	}
	println([0, ...nums, 9, ...nums].len)
	println(total(...[0, ...nums, 9, ...nums]))
	mut copy := ['z', ...args]
	copy[1] = 'changed'
	copy << 'end'
	println(copy.join(',') + ' ' + args.join(','))
	both := [...args, ...args, 'x', ...empty, ...args]
	println(both.join(''))
	same := [...args, ...empty]
	println(same.join('') + '${same.len}')
	points := [Point{1, 2}, ...[Point{3, 4}, Point{5, 6}], Point{7, 8}]
	mut area := 0
	for p in points {
		area += p.x * p.y
	}
	println('${points.len} ${area}')
	nested := [[1], ...[[2, 3], [4]], nums]
	println('${nested.len} ${nested[1][1]} ${nested[3].len}')
	mut log := []string{}
	order := [trace('p', mut log)[0], ...trace('q', mut log), trace('r', mut log)[1],
		...trace('s', mut log)]
	println(order.join('') + ' ' + log.join(''))
	flag := nums.len > 2
	println([if flag { 'yes' } else { 'no' }, ...if flag { args } else { empty }, 'k${nums.len}'].join(' '))
	println(['${['in', ...args].join('/')}', ...'a b'.split(' ')].join('|'))
	many := [
		'one',
		...args,
		// a comment
		'two',
		...args,
	]
	println(many.len)
}
