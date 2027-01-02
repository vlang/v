type Arr = []int | []string

type Num = int | string

fn (arr Arr) str() string {
	return match arr {
		[]string { arr.join(' ') }
		[]int { arr.str() }
	}
}

fn (n Num) str() string {
	match n {
		int { return n.str() }
		string { return 'S' + n }
	}
}

fn step(name string) int {
	println('default ${name}')
	return name.len
}

struct Callbacks {
mut:
	next  fn (int) int = fn (x int) int {
		y := x + 1
		return y * 2
	}
	count int = 3
}

struct Counted {
	a int = step('a')
	b int
	c int = step('bc')
}

struct Mixed {
	Counted
	rows  [3]int         = [1, 2, 3]!
	names map[string]int = {
		'x': 1
	}
}

struct Named {
	age int = 222
}

fn (n &Named) str() string {
	return n.age.str()
}

@[params]
struct Options {
	size int = step('size')
	deep bool
}

fn configure(o Options) int {
	return o.size
}

@[heap]
struct State {
	value int
}

fn reader(mut state &State, mut list []int) fn () int {
	return fn [state, list] () int {
		return state.value + list.len
	}
}

fn main() {
	mut c := Callbacks{}
	println(c.next(4) + c.count)
	c.next = fn (x int) int {
		return -x
	}
	println(c.next(4))
	println([]Callbacks{len: 2}[1].next(1))
	println(Counted{ a: 7 })
	println(Counted{ c: 1, a: 2 })
	println(Counted{1, 2, 3}.b)
	m := Mixed{
		rows: [4, 5, 6]!
	}
	println(m.rows)
	println(m.names['x'] + m.a)
	println(configure(size: 4))
	println(configure(deep: true))
	println(Num(3))
	println([Num(4), Num('a')])
	println('${Arr(['p', 'q'])} ${Arr([5])}')
	n := Num(6)
	if n is int {
		println(n.str())
	}
	println((&Named{}).str())
	q := f32(1.3)
	println(q == 1.2 + 0.1)
	println(1.2 + 0.1 == q)
	mut state := &State{
		value: 7
	}
	mut list := [1]
	read := reader(mut state, mut list)
	state = &State{
		value: 90
	}
	list << 2
	println(read())
	println(state.value + list.len)
}
