module store

pub const limit = 9

pub fn clear(name string) int {
	return name.len
}

pub fn find(name string) ?int {
	return if name == '' { none } else { name.len }
}

pub fn clone() int {
	return 7
}

pub fn contains(n int) string {
	return 'module ${n}'
}

pub fn str() string {
	return 'module'
}

pub fn len() int {
	return 5
}

pub fn to_upper() string {
	return 'module upper'
}

pub fn starts_with(prefix string) string {
	return 'module ${prefix}'
}
