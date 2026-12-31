interface Context {}

struct BoxedText {
	text string
}

interface HasText {
	text string
}

fn view(item Context) &HasText {
	return item as &HasText
}

fn test_return_converted_interface_pointer() {
	first := view(Context(&BoxedText{'one'}))
	second := view(Context(&BoxedText{'second'}))
	assert first.text == 'one'
	assert second.text == 'second'
}
