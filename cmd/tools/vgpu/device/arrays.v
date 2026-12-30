module device

// The first 32 units hold ordinary arrays. In the next unit the low
// 20 bits encode two dimensions and the remaining four bits the row tag.
const array_unit = u32(1 << 24)
const fixed_base = array_unit + (10 << 16)
const fixed_unit = u32(1 << 15)
const matrix_base = 33 * array_unit
const matrix_dim = u32(1 << 10)

fn matrix_type(t u32) bool {
	return t >= matrix_base && t < matrix_base + array_unit
}

fn fixed_length(t u32) u32 {
	if matrix_type(t) {
		return (t & (matrix_dim - 1)) + 1
	}
	if t >= fixed_base && t < fixed_base + 11 * fixed_unit {
		return (t & (fixed_unit - 1)) + 1
	}
	return 0
}

fn matrix_of(rows u32, row u32) u32 {
	cols := fixed_length(row)
	if rows == 0 || rows > matrix_dim || cols == 0 || cols > matrix_dim || matrix_type(row) {
		return 0
	}
	tag := (row - fixed_base) / fixed_unit
	return matrix_base + (tag << 20) + (cols - 1) * matrix_dim + rows - 1
}

fn matrix_row(t u32) u32 {
	tag := (t - matrix_base) >> 20
	return fixed_base + tag * fixed_unit + ((t / matrix_dim) & (matrix_dim - 1))
}

fn fixed_i32(t u32) bool {
	return fixed_length(t) != 0 && (t - fixed_base) / fixed_unit == 3
}

fn dimension_value(src []u8, n Token) u32 {
	if n.kind != u32(Kind.number) { return 0 }
	mut count := u32(0)
	mut p := n.start
	for p < n.end {
		if !digit(src[p]) { return 0 }
		count = count * 10 + u32(src[p]) - `0`
		if count > fixed_unit { return 0 }
		p++
	}
	return count
}
