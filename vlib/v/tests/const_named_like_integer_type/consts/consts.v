module consts

const u1 = 7

pub const i5 = i64(9)

const u3 = 1.5

const u4 = u32(4000000000)

const i7 = ['a', 'b']

pub const half = u3

pub const big = u4 + 1

pub const count = i7.len

pub const list = i7

pub fn text() string {
	return '${half} ${big} ${count} ${list}'
}

pub fn sum() i64 {
	return u1 + i5
}

// The types of the same names still work.
pub fn cast() int {
	return int(u1(1)) + int(i5(-3)) + u1
}

pub fn shadow(u1 int) int {
	return u1
}

pub fn local() int {
	i5 := 2
	return i5
}
