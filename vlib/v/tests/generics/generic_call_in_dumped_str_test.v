// https://github.com/vlang/v/issues/38941
// The only generic call of this program is in a `str()` that only `dump()` uses.
struct Version {
	n int
}

fn show[T](value T) string {
	return 'v${value}'
}

fn (v Version) str() string {
	return show(v.n)
}

fn test_dump_of_a_value() {
	version := dump(Version{1})
	assert version.n == 1
}

fn test_dump_of_values_that_contain_the_type() {
	versions := dump([Version{2}, Version{3}])
	assert versions.len == 2
	names := {
		'a': Version{4}
	}
	dumped := dump(names)
	assert dumped.len == 1
}

fn pair() (Version, int) {
	return Version{6}, 7
}

fn test_dump_of_several_return_values() {
	dump(pair())
}

fn test_dump_of_references() {
	version := &Version{5}
	link := &version
	dumped := dump(version)
	assert dumped.n == 5
	dump(link)
}
