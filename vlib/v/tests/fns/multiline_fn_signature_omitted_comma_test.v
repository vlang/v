// Preserve the omitted commas in the signatures and call below.
// vfmt off
fn multiline_greet(
	salutation string
	name string
) string {
	return 'Hey, ' + salutation + ' ' + name + '!'
}

fn test_multiline_fn_signature_can_omit_commas() {
	assert multiline_greet(
		'Mr.'
		'Joe'
	) == 'Hey, Mr. Joe!'
	greeter := fn (salutation string
		name string) string {
		return 'Hello, ' + salutation + ' ' + name + '!'
	}
	assert greeter('Ms.', 'Jane') == 'Hello, Ms. Jane!'
}
// vfmt on
