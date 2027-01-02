module main

import versions

// The module declares a `Version.==`, a `Release.==` and a `text_of` too, without generic calls.
// The only generic calls of this program are in the declarations of this file with those names.
struct Version {
	n int
}

struct Release {
	n int
}

struct Tag {
	n int
}

fn show[T](value T) string {
	return 'show ${value}'
}

fn (a Version) == (b Version) bool {
	return show(a.n % 10) == show(b.n % 10)
}

fn text_of(release Release) string {
	return show(release.n % 10)
}

fn (a Release) == (b Release) bool {
	return text_of(a) == text_of(b)
}

fn (tags []Tag) text() string {
	return show(tags[0].n % 10)
}

fn (a Tag) == (b Tag) bool {
	return [a].text() == [b].text()
}

fn test_operator_named_like_one_of_the_module() {
	assert Version{1} in [Version{3}, Version{11}]
	assert Version{2} !in [Version{3}, Version{11}]
	assert versions.Version{1} !in [versions.Version{11}, versions.Version{12}]
}

fn test_callee_named_like_one_of_the_module() {
	assert Release{1} in [Release{3}, Release{11}]
	assert versions.Release{1} !in [versions.Release{11}, versions.Release{12}]
}

fn test_method_of_an_array() {
	assert Tag{1} in [Tag{3}, Tag{11}]
	assert Tag{2} !in [Tag{3}, Tag{11}]
}
