// The functions of `greeter.wit`. See README.md for how to build and call the component.
module main

@[export: 'add_one']
pub fn add_one(x u32) u32 {
	return x + 1
}

@[export: 'greet']
pub fn greet(name string) string {
	return 'Hello, ' + name + '!'
}
