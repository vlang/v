module versions

pub struct Version {
pub:
	n int
}

pub fn (a Version) == (b Version) bool {
	return a.n == b.n
}

pub struct Release {
pub:
	n int
}

pub fn (a Release) == (b Release) bool {
	return text_of(a) == text_of(b)
}

fn text_of(release Release) string {
	return release.n.str()
}
