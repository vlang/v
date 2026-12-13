module generic_names

@[params]
pub struct DecodeOptions {
pub:
	second int = 2
}

pub type Decoded = []int | map[string]int

struct Decoder {
	source  string
	options DecodeOptions
}

// decode calls the module's generic Decoder methods for the fixture inputs.
pub fn decode[T](source string, options DecodeOptions) !T {
	mut decoder := Decoder{
		source:  source
		options: options
	}
	mut value := T{}
	decoder.decode_value(mut value)!
	return value
}

fn (mut decoder Decoder) decode_value[T](mut value T) ! {
	$if T is []int {
		if decoder.source != '[1, 2]' {
			return error('unexpected fixture input')
		}
		value = [1, decoder.options.second]
	} $else $if T is Decoded {
		mut fields := map[string]int{}
		decoder.decode_map(mut fields)!
		value = Decoded(fields)
	} $else {
		return error('unexpected fixture type')
	}
}

fn (mut decoder Decoder) decode_map[K, V](mut value map[K]V) ! {
	$if K is string && V is int {
		if decoder.source != '{"a":1,"b":2}' {
			return error('unexpected fixture input')
		}
		value['a'] = 1
		value['b'] = 2
	} $else {
		return error('unexpected fixture map type')
	}
}

// decode_elements copies elements, adding the fixture option to integer values.
pub fn decode_elements[E](values []E, options DecodeOptions) ![]E {
	mut decoder := Decoder{ options: options }
	mut result := []E{cap: values.len}
	for value in values {
		result << decoder.decode_array_element(value)!
	}
	return result
}

fn (mut decoder Decoder) decode_array_element[E](initial E) !E {
	mut element := initial
	$if E is int {
		element += decoder.options.second
	}
	return element
}

struct Node[T] {
	value T
}

// make_node constructs the supplied type inside the module's generic Node.
pub fn make_node[T](name string) T {
	node := Node[T]{
		value: T{ name: name }
	}
	return node.value
}

fn create(name string) string {
	return name.to_upper()
}

// create_item calls the module's own create function.
pub fn create_item(name string) string {
	return create(name)
}
