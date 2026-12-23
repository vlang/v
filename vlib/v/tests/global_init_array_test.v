@[has_globals]
module main

struct Def {
	target int
	name   [4]u8
}

__global nums = [1, 2, 3]
__global defs = [Def{
	target: 3
	name:   [u8(116), 0, 0, 0]!
}, Def{}]
__global nested = [[1, 2], [3]]
__global words = ['a', 'bc']

// A global initialized with an array literal holds its elements from the start
// (C translated by c2v declares SQLite's `static ProgDef progs[8] = {{...}, {...}}`
// this way).
fn test_globals_initialized_with_array_literals() {
	assert nums == [1, 2, 3]
	assert defs.len == 2
	assert defs[0].target == 3
	assert defs[0].name[0] == 116
	assert defs[1].target == 0
	assert nested == [[1, 2], [3]]
	assert words == ['a', 'bc']
	nums << 4
	assert nums == [1, 2, 3, 4]
}

struct Rectangle {
	x int
	y int
	w int
	h int
}

__global bricks = []Rectangle{}

fn init_bricks(mut rectangles []Rectangle) {
	for i in 0 .. 5 {
		rectangles << Rectangle{i, 2 * i, 3 * i, 4 * i}
	}
	dump(rectangles.len)
}

fn test_append_to_empty_global_array() {
	assert bricks.len == 0
	init_bricks(mut bricks)
	assert bricks.len == 5
}
