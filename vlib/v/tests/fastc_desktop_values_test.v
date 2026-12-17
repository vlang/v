module main

struct ActivePoint {
	x int
}

struct HistoryPoint {
	padding int
	x       int
}

type ScreenPoint = ActivePoint | HistoryPoint

fn (p &ScreenPoint) column() int {
	return match p {
		ActivePoint, HistoryPoint { p.x }
	}
}

struct View {
	point ScreenPoint
}

fn (view View) active() bool {
	return match view.point {
		ActivePoint, HistoryPoint { view.point is ActivePoint }
	}
}

struct Grid {
mut:
	width int
}

fn (grid Grid) copy_width[T](mut dest T) !Grid {
	$if T is Grid {
		dest.width = grid.width
	}
	return grid
}

struct Screen {
	grid Grid
}

fn new_grid(flag bool) &Grid {
	opt := ?&Grid(none)
	return opt or {
		enabled := flag && flag
		&Grid{ width: if enabled { 7 } else { 3 } }
	}
}

interface Readable {
	read() int
}

interface Peekable {
	read() int
	peek() int
}

struct Input {}

fn (input Input) read() int {
	return 42
}

fn (input Input) peek() int {
	return 1
}

fn read_value(input Readable) int {
	return input.read()
}

fn forward(mut input Peekable) int {
	return read_value(input)
}

fn test_desktop_values() ! {
	active := View{ point: ActivePoint{5} }
	history := View{ point: HistoryPoint{9, 8} }
	assert active.point.column() == 5
	assert history.point.column() == 8
	assert active.active()
	assert !history.active()
	mut value := 0
	for item in [2]int[active.point.column(), history.point.column()] {
		value += item
	}
	assert value == 13
	mut dest := Grid{}
	screen := Screen{ grid: Grid{4} }
	copied := screen.grid.copy_width(mut dest)!
	assert copied.width == 4
	assert dest.width == 4
	assert new_grid(true).width == 7
	mut input := Input{}
	assert forward(mut input) == 42
	first := ?[2]u16([u16(1), 2]!)
	second := ?[2]u16([u16(1), 3]!)
	assert first == first
	assert first != second
}
