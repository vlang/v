struct Struc {
	a string
	b int
	c ?string
	d ?int
}

pub struct Count {
mut:
	total int
}

// count_chars count json sizen without new encode
pub fn (mut count Count) count_chars[T](val T) {
	$if val is $option {
		workaround := val
		if workaround != none {
			count.count_chars(val)
		}
	} $else $if T is $struct {
		count.chars_in_struct(val)
	} $else {
	}
}

// chars_in_struct
fn (mut count Count) chars_in_struct[T](val T) {
	$for field in T.fields {
		va := val.$(field.name)
		count.count_chars(va) // works
		count.count_chars(val.$(field.name)) // Not works
	}
}

fn test_main() {
	struc := Struc{}
	mut count := Count{}
	count.count_chars(struc)
	assert true
}

struct FixedStruct1 {
	a int
	b string
	c ?int
	d ?string
}

fn encode_struct[T](val T) []string {
	mut out := []string{}
	$for field in T.fields {
		value := val.$(field.name)
		$if field.is_option {
			gg := value?
			println(gg)
			out << '${gg}'
		} $else {
			gg := value
			println(gg)
			out << gg.str()
		}
	}
	return out
}

fn test_comptime_binds_reflected_field_to_local() {
	out := encode_struct(FixedStruct1{1, 'foo', 4, 'bar'})
	assert out[0] == '1'
	assert out[1] == 'foo'
	assert out[2] == '4'
	assert out[3] == 'bar'
}

fn ok3[T](o T) T {
	return o
}

fn ok2[T](o T, s string) string {
	return s
}

fn ok[T](o T, s string) string {
	return '${o}${s}'
}

struct Test {
	s string
}

fn test_comptime_passes_reflected_field_with_other_arguments() {
	s := Test{'foo'}

	$for f in Test.fields {
		assert ok3(s.$(f.name)).str() == 'foo'
	}
	$for f in Test.fields {
		assert ok(s.$(f.name), 'bar') == 'foobar'
	}
	$for f in Test.fields {
		assert ok2(s.$(f.name), 'ok') == 'ok'
	}
}

struct Aa {
	sub AliasType
}

type AliasType = Bb

struct Bb {
	a int
}

fn format_alias_fields[U](val U) string {
	$for field in U.fields {
		format_alias_fields(val.$(field.name))
	}
	return val.str()
}

fn test_comptime_passes_reflected_alias_field_to_generic() {
	aa := Aa{}

	assert format_alias_fields(aa) == 'Aa{
    sub: AliasType(Bb{
    a: 0
})
}'
}

struct ReflectedVariadicFields {
	number int
	label  string
	items  []int
	nested [][]int
}

fn reflected_collect[T](values ...T) []T {
	return values
}

fn collect_reflected_fields[T](object T) []string {
	mut output := []string{}
	$for field in T.fields {
		values := reflected_collect(object.$(field.name))
		assert values.len == 1
		assert values == [object.$(field.name)]
		output << values.str()
	}
	return output
}

fn test_reflected_fields_infer_scalar_and_array_variadic_elements() {
	object := ReflectedVariadicFields{
		number: 42
		label:  'field'
		items:  [1, 2]
		nested: [[3, 4], [5, 6]]
	}
	assert collect_reflected_fields(object) == ['[42]', "['field']", '[[1, 2]]', '[[[3, 4], [5, 6]]]']
}

fn spread_reflected_array_fields[T](object T) []string {
	mut output := []string{}
	$for field in T.fields {
		$if field.typ is $array {
			input := object.$(field.name)
			values := reflected_collect(...input)
			assert values == object.$(field.name)
			output << values.str()
		}
	}
	return output
}

fn test_reflected_array_fields_infer_spread_variadic_elements() {
	object := ReflectedVariadicFields{
		items:  [1, 2]
		nested: [[3, 4], [5, 6]]
	}
	assert spread_reflected_array_fields(object) == ['[1, 2]', '[[3, 4], [5, 6]]']
}

// Declare structures covering a subset of a HAR file

struct HarContent {
	size      i64
	mime_type string @[json: 'mimeType']
}

struct HarResponse {
	content HarContent
}

struct HarEntry {
	response HarResponse
}

pub struct HarLog {
	entries []HarEntry
}

struct Har {
	log HarLog
}

// Declare function printing object contents using generics

fn show[T](val T) {
	$if T is string {
		show_string(val)
	} $else $if T is $array {
		show_array(val)
	} $else $if T is $struct {
		show_struct(&val)
	} $else {
		print('primitive: ${val.str()}')
	}
}

fn show_array[T](array []T) {
	println('array []${T.name}')
	for i, item in array {
		println('item ${i}')
		show(item)
		println('')
	}
}

fn show_struct[T](object &T) {
	println('struct ${T.name}')
	$for field in T.fields {
		mut json_name := field.name
		for attr in field.attrs {
			if attr.starts_with('json: ') {
				json_name = attr[6..]
			}
		}

		print('key: ')
		show_string(json_name)
		println('')

		println('value ${T.name}.${field.name} (json: ${json_name}), field.typ: ${field.typ}')
		$if field.typ is string {
			print('string: ')
			show_string(object.$(field.name))
		} $else $if field.is_array {
			show_array(object.$(field.name))
		} $else $if field.is_struct {
			item := object.$(field.name)
			show_struct(&item)
		} $else {
			print('primitive: ')
			print(object.$(field.name).str())
		}
		println('')
	}
}

fn show_string(s string) {
	print(`"`)
	print(s)
	print(`"`)
}

fn test_comptime_reads_reflected_fields_through_reference() {
	har := Har{
		log: HarLog{
			entries: [
				HarEntry{
					response: HarResponse{
						content: HarContent{
							size:      48752
							mime_type: 'text/html'
						}
					}
				},
			]
		}
	}
	show(har)
	assert true
}
