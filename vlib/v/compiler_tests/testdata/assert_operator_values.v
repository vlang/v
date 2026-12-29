import hidden_calls

struct Item {
	n int
}

struct Outer {
	inner Item
}

__global current = Item{}
__global outer = Outer{}
__global items = []Item{len: 1}

fn (a Item) == (b Item) bool {
	current = Item{
		n: current.n + 1
	}
	outer = Outer{
		inner: Item{
			n: outer.inner.n + 1
		}
	}
	items = [Item{
		n: items[0].n + 1
	}]
	return false
}

fn (a Item) < (b Item) bool {
	current = Item{
		n: current.n + 10
	}
	return false
}

@[assert_continues]
fn check_values() {
	assert current == Item{}
	assert Item{} == current
	assert current > Item{}
	assert outer == Outer{}
	assert items == [Item{}]
}

struct Bag {
mut:
	items []int
}

__global bag = Bag{
	items: [0]
}

fn (a Bag) == (b Bag) bool {
	bag.items[0]++
	return false
}

@[assert_continues]
fn check_shared_storage() {
	assert bag == Bag{
		items: [0]
	}
}

fn main() {
	match arguments()[1] {
		'hidden' { hidden_calls.run() }
		'values' {
			check_values()
			println('current: ${current.n}, outer: ${outer.inner.n}, items: ${items[0].n}')
		}
		'shared' {
			check_shared_storage()
			println('items: ${bag.items[0]}')
		}
		else { panic('unknown operator case') }
	}
}
