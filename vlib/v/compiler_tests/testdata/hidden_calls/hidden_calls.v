module hidden_calls

__global calls = 0

fn next_id() int {
	calls++
	return calls
}

struct Item {
	id int = next_id()
}

struct Outer {
	inner Item
}

struct Gen[T] {
	val T
	id  int = next_id()
}

struct Embed {
	Item
}

struct Getter {
	base int
}

fn (g Getter) [] (i int) int {
	calls++
	return g.base + i + calls * 100
}

@[assert_continues]
fn check() {
	assert Outer{}.inner.id == 50
	assert Gen[int]{}.id == 50
	assert Embed{}.id == 50
	g := Getter{
		base: 1
	}
	assert g[0] == 50
}

// run reports how often the failed assertions evaluate hidden calls.
pub fn run() {
	check()
	println('calls: ${calls}')
}
