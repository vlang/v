module bindings

struct Tool {
	step  int
	count fn (int) int = double
}

fn (t Tool) add(value int) int {
	return t.step + value
}

fn (t Tool) sort(value int) int {
	return t.step + value * 2
}

fn (t Tool) map(value int) int {
	return t.step + value * 3
}

fn double(value int) int {
	return value * 2
}

fn fail() !int {
	return error('four')
}

fn missing() ?int {
	return none
}

const tool = Tool{
	step: 1
}
const nums = [3, 1, 2]
const a = 10
const b = 20
const it = 30
const index = 2
const err = 7
const size = 5
const x = 4

// Unbound has defaults that read constants with the names that V binds in other places.
pub struct Unbound {
pub:
	error       int   = err
	or_source   int   = double(err)
	or_option   int   = missing() or { err }
	method      int   = tool.add(a)
	module_fn   int   = double(b)
	array_arg   []int = nums.repeat(index)
	user_sort   int   = tool.sort(a + b)
	user_map    int   = tool.map(it)
	fn_field    int   = tool.count(it)
	array_len   []int = []int{len: index, cap: it, init: 1}
	map_it      []int = nums.map(it + a)
	sort_it     bool  = nums.sorted(a > b)[0] == it / a
	lambda      []int = nums.map(|x| x + it)
	declaration int   = if size > 1 {
		n := x
		n + 1
	} else {
		0
	}
	loop        int = if size > 1 {
		mut sum := 0
		for n in nums {
			sum += n * size
		}
		sum + x
	} else {
		0
	}
}

// Bound has defaults that read the variables that V binds, and not the constants.
pub struct Bound {
pub:
	mapped   []int   = nums.map(it + size)
	filtered []int   = nums.filter(it > index)
	counted  int     = nums.count(it < size)
	any      bool    = nums.any(it == size)
	all      bool    = nums.all(it < size)
	sorted   []int   = nums.sorted(a > b)
	array    []int   = []int{len: size, init: index * 2 + x}
	message  int     = fail() or { err.msg().len + size }
	lambda   []int   = nums.map(|x| x + size)
	compared []int   = nums.sorted(|x, y| x > y)
	in_array [][]int = nums.map([]int{len: index, init: index + 1})
	in_init  [][]int = [][]int{len: index, init: nums.sorted(a > b)}
	in_or    []int   = nums.map(fail() or { err.msg().len + it + size })
	in_sort  []int   = nums.sorted(a > b).map(it + a)
	in_args  []int   = nums.map(tool.sort(it + a))
}

// Guarded has defaults with an `if` guard. The function literal makes V lower them.
pub struct Guarded {
pub:
	call    fn (int) int = |x| x + size + err
	failed  int          = if x := fail() { x } else { err.msg().len + x }
	chained int          = if x := missing() {
		x
	} else if y := fail() {
		y
	} else {
		err.msg().len + size
	}
	absent  int = if y := missing() { y } else { err }
}
