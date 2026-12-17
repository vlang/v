// vtest vflags: -autofree -gc none

// `a << local.field` appends copies of the elements, because the local still
// owns the field and frees it.
struct Parsed {
	features []string
}

fn parse(s string) Parsed {
	return Parsed{
		features: ['a' + s, 'b' + s]
	}
}

fn all_features(s string) []string {
	mut features := ['f' + s]
	parsed := parse(s)
	features << parsed.features
	return features
}

// churn reuses freed buffers, so a dangling string reads different bytes.
fn churn(n int) {
	mut keep := []string{}
	for i in 0 .. n {
		keep << 'zz' + i.str()
	}
}

fn test_append_field_of_local() {
	for i in 0 .. 20 {
		s := i.str()
		features := all_features(s)
		churn(10)
		assert features == ['f' + s, 'a' + s, 'b' + s]
	}
}
