module store

struct Conf {
	size int
}

struct Settings {
	level int
}

fn (c Conf) double() int {
	return c.size * 2
}

const items = [1, 2, 3]

const conf = Conf{
	size: 7
}

const settings = Settings{
	level: 5
}

const names = ['a', 'b']

const top = 9

pub struct Limits {
pub:
	max int = items.len + conf.size
}

// Box has defaults that read private constants. Each constant has the name of a module that
// the main module imports, but this module does not.
pub struct Box {
	Limits
pub:
	count  int    = items.len
	size   int    = conf.size
	double int    = conf.double()
	copy   []int  = items.clone()
	first  int    = items.first()
	text   string = '${items.len} ${conf.size}'
	level  int    = settings.level
	fixed  [2]int = [items.len, conf.size]!
	named  int    = names.len + top
	limits Limits = Limits{
		max: items.len
	}
}

@[params]
pub struct Options {
pub:
	count int = items.len
	size  int = conf.size
}

pub fn describe(o Options) string {
	return '${o.count} ${o.size}'
}

// first_item creates a Box in its own module, which does not import `items`.
pub fn first_item() int {
	return Box{}.first
}
