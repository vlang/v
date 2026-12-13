module main

fn main() {
	obj := MyStruct{
		value: 42
		name:  'test'
	}
	val := obj.get_value()
	_ = val

	field_val := obj.value
	_ = field_val

	e := MyEnum.first
	_ = e

	match e {
		.second {
			_ = 'second'
		}
		else {}
	}
}
