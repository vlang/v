// https://github.com/vlang/v/issues/38923
// The only generic calls of this program are in overloaded operators that no expression names.
struct Version {
	n int
}

struct Release {
	version Version
}

fn show[T](value T) string {
	return 'show ${value}'
}

fn (a Version) == (b Version) bool {
	return show(a.n % 10) == show(b.n % 10)
}

fn (a Version) < (b Version) bool {
	return show(a.n) < show(b.n)
}

fn test_in_and_contains() {
	versions := [Version{3}, Version{11}]
	assert Version{1} in versions
	assert Version{2} !in versions
	assert versions.contains(Version{13})
	assert versions.index(Version{21}) == 1
}

fn test_a_struct_that_contains_the_type() {
	same := Release{Version{1}} == Release{Version{11}}
	assert same
	other := Release{Version{1}} == Release{Version{2}}
	assert !other
}

fn test_sort() {
	mut versions := [Version{3}, Version{11}, Version{2}]
	versions.sort()
	assert versions.map(it.n) == [11, 2, 3]
}
