module items

pub fn clone() int {
	return 200
}

pub fn reverse() string {
	return 'module reverse'
}

pub fn first() int {
	return 201
}

pub fn last() !int {
	return 202
}

pub fn index(n int) ?int {
	if n == 0 {
		return none
	}
	return 203 + n
}

pub fn contains(n int) string {
	return 'module contains ${n}'
}

pub fn repeat(n int) string {
	return 'module repeat ${n}'
}
