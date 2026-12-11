// vtest ownership
// vtest vflags: -autofree -gc none
module big

// A user module can have the same qualified method name as math.big.Integer.str.
// Its returned string still belongs to the receiver.
struct Integer {
	text string
}

@[manualfree]
fn (value Integer) str() string {
	unsafe {
		return tos(value.text.str, value.text.len)
	}
}

fn test_print_keeps_borrowed_custom_str_storage() {
	value := Integer{
		text: 'kept'.repeat(8)
	}
	print(value)
	println(value)
	eprint(value)
	eprintln(value)
	assert value.text == 'keptkeptkeptkeptkeptkeptkeptkept'
}
