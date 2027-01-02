module other

struct Server {}

const server = Server{}

fn (s Server) start() ! {}

pub fn run() ! {
	server.start()!
}

struct Store {
	names map[string]int
	clear fn (int) int = unsafe { nil }
}

const triple = fn (n int) int {
	return n * 300
}

const store = &Store{
	clear: fn (n int) int {
		return n + 100
	}
}

const items = [1, 2, 3]

const text = 'private'

// Options has a default that reads a private constant of this module.
@[params]
pub struct Options {
pub:
	values []int = items
}

pub fn len() int {
	return store.names.len + items.clone().len + text.clone().len + triple(1)
}

// call_field calls a function field of a constant of this module.
pub fn call_field(n int) int {
	return store.clear(n)
}

pub fn describe(o Options) string {
	return o.values.str()
}

pub fn has[T](value T) string {
	mut sum := 0
	for item in items {
		sum += item + items[0]
	}
	return '${value} ${items.contains(2)} ${items.clone()} ${sum} ${text.to_upper()}'
}
