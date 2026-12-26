// vtest ownership
const names = {
	'a': 'b'
}

const words = ['x', 'y']

struct Config {
	names map[string]string = names
	words []string          = words
}

fn make_config() Config {
	return Config{}
}

fn test_const_field_defaults_are_independent() {
	for _ in 0 .. 2 {
		c := Config{}
		assert c.names == {
			'a': 'b'
		}
		assert c.words == ['x', 'y']
	}
	a := make_config()
	b := make_config()
	assert a.names == {
		'a': 'b'
	}
	assert b.names == {
		'a': 'b'
	}
	assert names == {
		'a': 'b'
	}
}
