module user

import generics

// The main module of the test has a generic function with the same name.
fn id(x generics.Item) generics.Item {
	return generics.Item{x.n + 100}
}

pub fn run(n int) int {
	return id(id(generics.Item{n})).n
}
