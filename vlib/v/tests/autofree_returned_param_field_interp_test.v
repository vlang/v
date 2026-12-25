// vtest vflags: -autofree -gc none
import os

struct Box {
	size int
}

fn (b Box) text() string {
	return '${b.size}'
}

fn (b Box) maybe_text(n int) string {
	return if n > 0 {
		'${b.size}'
	} else {
		'none'
	}
}

fn test_returned_param_field_interp_is_freed() {
	b := Box{os.args.len + 5}
	for _ in 0 .. 3 {
		s := b.text()
		assert s.len > 0
		t := b.maybe_text(1)
		assert t == s
	}
}
