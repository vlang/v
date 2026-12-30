module diff

import strings

// DiffChange contains one or more deletions or inserts at one position in two arrays.
pub struct DiffChange {
pub mut:
	a   int // position in input a []T
	b   int // position in input b []T
	del int // delete Del elements from input a
	ins int // insert Ins elements from input b
}

@[flag]
enum DiffContextFlag {
	delete
	insert
}

pub struct DiffContext[T] {
mut:
	a     []T
	b     []T
	flags []DiffContextFlag
	max   int
	// forward and reverse d-path endpoint x components
	forward []int
	reverse []int
pub mut:
	changes []DiffChange
}

// diff returns the difference of two arrays.
pub fn diff[T](a []T, b []T) &DiffContext[T] {
	mut c := &DiffContext[T]{
		a: a
		b: b
	}
	c.flags = if a.len > b.len {
		[]DiffContextFlag{len: a.len}
	} else {
		[]DiffContextFlag{len: b.len}
	}
	c.max = a.len + b.len + 1
	c.forward = []int{len: 2 * c.max}
	c.reverse = []int{len: 2 * c.max}
	c.compare(0, 0, a.len, b.len)
	c.changes = c.result(a.len, b.len)
	return c
}

// A directly conversion from https://github.com/covrom/diff
// Fast diff library for Myers algorithm.
// The algorithm is described in "An O(ND) Difference Algorithm and its Variations", Eugene Myers, Algorithmica Vol. 1 No. 2, 1986, pp. 251-266
@[direct_array_access]
fn (mut c DiffContext[T]) compare(mut_aoffset int, mut_boffset int, mut_alimit int, mut_blimit int) {
	mut aoffset := mut_aoffset
	mut boffset := mut_boffset
	mut alimit := mut_alimit
	mut blimit := mut_blimit
	// eat common prefix
	for aoffset < alimit && boffset < blimit && c.a[aoffset] == c.b[boffset] {
		aoffset++
		boffset++
	}
	// eat common suffix
	for alimit > aoffset && blimit > boffset && c.a[alimit - 1] == c.b[blimit - 1] {
		alimit--
		blimit--
	}
	// both equal or b inserts
	if aoffset == alimit {
		for boffset < blimit {
			c.flags[boffset].set(.insert)
			boffset++
		}
		return
	}
	// a deletes
	if boffset == blimit {
		for aoffset < alimit {
			c.flags[aoffset].set(.delete)
			aoffset++
		}
		return
	}
	x, y := c.find_middle_snake(aoffset, boffset, alimit, blimit)
	c.compare(aoffset, boffset, x, y)
	c.compare(x, y, alimit, blimit)
}

@[direct_array_access]
fn (mut c DiffContext[T]) find_middle_snake(aoffset int, boffset int, alimit int, blimit int) (int, int) {
	// midpoints
	fmid := aoffset - boffset
	rmid := alimit - blimit
	// correct offset in d-path slices
	foff := c.max - fmid
	roff := c.max - rmid
	isodd := (rmid - fmid) & 1 != 0
	maxd := (alimit - aoffset + blimit - boffset + 2) / 2
	c.forward[c.max + 1] = aoffset
	c.reverse[c.max - 1] = alimit
	mut x, mut y := 0, 0
	for d := 0; d <= maxd; d++ {
		// forward search
		for k := fmid - d; k <= fmid + d; k += 2 {
			if k == fmid - d || (k != fmid + d && c.forward[foff + k + 1] > c.forward[foff + k - 1]) {
				x = c.forward[foff + k + 1] // down
			} else {
				x = c.forward[foff + k - 1] + 1 // right
			}
			y = x - k
			for x < alimit && y < blimit && c.a[x] == c.b[y] {
				x++
				y++
			}
			c.forward[foff + k] = x
			if isodd && k > rmid - d && k < rmid + d {
				if c.reverse[roff + k] <= c.forward[foff + k] {
					return x, x - k
				}
			}
		}
		// reverse search x,y correspond to u,v
		for k := rmid - d; k <= rmid + d; k += 2 {
			if k == rmid + d || (k != rmid - d && c.reverse[roff + k - 1] < c.reverse[roff + k + 1]) {
				x = c.reverse[roff + k - 1] // up
			} else {
				x = c.reverse[roff + k + 1] - 1 // left
			}
			y = x - k
			for x > aoffset && y > boffset && c.a[x - 1] == c.b[y - 1] {
				x--
				y--
			}
			c.reverse[roff + k] = x
			if !isodd && k >= fmid - d && k <= fmid + d {
				if c.reverse[roff + k] <= c.forward[foff + k] {
					// lookup opposite end
					x = c.forward[foff + k]
					return x, x - k
				}
			}
		}
	}
	panic('diff.find_middle_snake: should never be reached')
}

@[direct_array_access]
fn (c DiffContext[T]) result(n int, m int) []DiffChange {
	mut x, mut y := 0, 0
	mut res := []DiffChange{}
	for x < n || y < m {
		if x < n && y < m && !c.flags[x].has(.delete) && !c.flags[y].has(.insert) {
			x++
			y++
		} else {
			mut a := x
			mut b := y
			for x < n && (y >= m || c.flags[x].has(.delete)) {
				x++
			}
			for y < m && (x >= n || c.flags[y].has(.insert)) {
				y++
			}
			if a < x || b < y {
				res << DiffChange{a, b, x - a, y - b}
			}
		}
	}
	return res
}

@[params]
pub struct DiffGenStrParam {
pub mut:
	colorful     bool
	unified      int = 3 // how many context lines before/after diff block
	block_header bool // output `@@ -3,4 +3,5 @@` or not
}

// generate_patch renders unified diff hunks without changing the edit script.
pub fn (mut c DiffContext[T]) generate_patch(param DiffGenStrParam) string {
	if c.changes.len == 0 {
		return ''
	}
	mut sb := strings.new_builder(100)
	defer { unsafe { sb.free() } }
	unified := int_max(0, param.unified)
	mut i := 0
	for i < c.changes.len {
		// Group changes whose context overlaps or touches, keeping the edits separate.
		first := c.changes[i]
		mut j := i + 1
		for j < c.changes.len {
			prev := c.changes[j - 1]
			if c.changes[j].a - prev.a - prev.del > 2 * i64(unified) {
				break
			}
			j++
		}
		last := c.changes[j - 1]
		before := int_min(unified, first.a)
		after := int_min(unified, c.b.len - last.b - last.ins)
		start_a := first.a - before
		start_b := first.b - before
		end_a := last.a + last.del + after
		end_b := last.b + last.ins + after
		if param.block_header {
			// Empty ranges start on the preceding line, including line zero.
			line_a := if start_a == end_a { start_a } else { start_a + 1 }
			line_b := if start_b == end_b { start_b } else { start_b + 1 }
			if param.colorful {
				sb.write_string('\033[36m')
			}
			sb.writeln('@@ -${line_a},${end_a - start_a} +${line_b},${end_b - start_b} @@')
			if param.colorful {
				sb.write_string('\033[0m')
			}
		}
		mut cursor := start_b
		for i < j {
			change := c.changes[i]
			c.write_context(mut sb, cursor, change.b, param)
			c.write_change(mut sb, change, param)
			cursor = change.b + change.ins
			i++
		}
		c.write_context(mut sb, cursor, end_b, param)
	}
	return sb.str()
}

@[direct_array_access]
fn (c DiffContext[T]) write_context(mut sb strings.Builder,
	start int, end int,
	param DiffGenStrParam) {
	for i in start .. end {
		line := c.b[i].str()

		if param.colorful {
			sb.writeln('\x1b[37m ${line}\x1b[0m')
		} else {
			sb.writeln(' ${line}')
		}
	}
}

@[direct_array_access]
fn (c DiffContext[T]) write_change(mut sb strings.Builder,
	change DiffChange,
	param DiffGenStrParam) {
	for i in change.a .. change.a + change.del {
		line := c.a[i].str()
		if param.colorful {
			sb.writeln('\x1b[31m-${line}\x1b[0m')
		} else {
			sb.writeln('-${line}')
		}
	}

	for i in change.b .. change.b + change.ins {
		line := c.b[i].str()
		if param.colorful {
			sb.writeln('\x1b[32m+${line}\x1b[0m')
		} else {
			sb.writeln('+${line}')
		}
	}
}
