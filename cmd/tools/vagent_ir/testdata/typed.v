module main

const limit = 10

fn route(code int, path string) string {
	if code > limit {
		return path
	}
	return 'ok'
}

fn main() {
	println(route(1, '/'))
}
