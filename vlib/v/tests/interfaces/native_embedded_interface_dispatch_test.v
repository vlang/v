interface Named {
	name() string
}

interface Greeter {
	Named
	greet() string
}

interface ScoredGreeter {
	Greeter
	score() int
}

struct Person {
	first string
}

fn (p Person) name() string {
	return p.first
}

fn (p Person) greet() string {
	return 'hi ${p.first}'
}

fn (p Person) score() int {
	return 42
}

struct Robot {}

fn (r Robot) name() string {
	return 'robot'
}

fn (r Robot) greet() string {
	return 'hello robot'
}

fn (r Robot) score() int {
	return 7
}

fn test_embedded_interface_dispatch() {
	g := Greeter(Person{'ann'})
	assert g.name() == 'ann'
	assert g.greet() == 'hi ann'
	for s in [ScoredGreeter(Person{'ann'}), ScoredGreeter(Robot{})] {
		if s.score() == 42 {
			assert s.name() == 'ann'
			assert s.greet() == 'hi ann'
		} else {
			assert s.score() == 7
			assert s.name() == 'robot'
			assert s.greet() == 'hello robot'
		}
	}
}
