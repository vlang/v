module sites

// sites.v imports modules with these names. This file does not, so they are its own here.
struct Info {
	Shared
	size  int
	limit bool = true
	last  Shared
}

struct Shared {
	ports string
	names int
}

const server = Info{
	size: 20
}

const figure = [1, 2]

const label = 'own'

fn shape() Info {
	return Info{
		size: 10
	}
}

pub fn own_sizes() []int {
	f := shape
	return [shape().size, f().size, server.size, figure.len, label.len]
}
