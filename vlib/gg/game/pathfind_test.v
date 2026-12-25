module game

fn test_pathfind_straight() {
	p := new_grid_pathfinder(5, 1)
	path := p.find_path(Cell{0, 0}, Cell{4, 0})
	assert path.len == 5
	assert path[0].x == 0 && path[4].x == 4
}

fn test_pathfind_around_wall() {
	mut p := new_grid_pathfinder(5, 5)
	for row in 0 .. 4 {
		p.set_walkable(2, row, false)
	}
	path := p.find_path(Cell{0, 0}, Cell{4, 0})
	assert path.len > 5
	for c in path {
		assert p.is_walkable(c.x, c.y)
	}
	assert p.is_walkable(2, 4)
}

fn test_pathfind_blocked() {
	mut p := new_grid_pathfinder(3, 3)
	p.set_walkable(1, 1, false)
	assert p.find_path(Cell{1, 1}, Cell{2, 2}).len == 0
	for x in 0 .. 3 {
		p.set_walkable(x, 1, false)
	}
	assert p.find_path(Cell{0, 0}, Cell{2, 2}).len == 0
	assert !p.in_bounds(-1, 0)
}

fn test_pathfind_decrease_key() {
	// Without sift-up on improvement, higher-cost nodes are popped and closed
	// before cheaper ones; this layout returned 13 cells while BFS finds 11.
	mut p := new_grid_pathfinder(8, 8)
	for blocked in [Cell{3, 3}, Cell{6, 3}, Cell{5, 4}, Cell{4, 5}, Cell{4, 6}] {
		p.set_walkable(blocked.x, blocked.y, false)
	}
	path := p.find_path(Cell{1, 3}, Cell{6, 4})
	assert path.len == 11
	assert path[0].x == 1 && path[0].y == 3
	assert path[path.len - 1].x == 6 && path[path.len - 1].y == 4
	for c in path {
		assert p.is_walkable(c.x, c.y)
	}
}
