import toml
import math

fn test_string() {
	str_value := 'test string'
	toml_txt := 'string = "test string"'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('string')
	assert value == toml.Any(str_value)
	assert value as string == str_value
	assert value.string() == str_value
}

fn test_i64() {
	toml_txt := 'i64 = 120'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('i64')
	assert value == toml.Any(i64(120))
	assert value as i64 == 120
	assert value.i64() == i64(120)
}

fn test_bool() {
	toml_txt := '
bool_true = true
bool_false = false'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value_true := toml_doc.value('bool_true')
	assert value_true == toml.Any(true)
	assert value_true as bool == true
	assert value_true != toml.Any(false)
	assert value_true as bool != false
	assert value_true.bool() == true

	value_false := toml_doc.value('bool_false')
	assert value_false == toml.Any(false)
	assert value_false as bool == false
	assert value_false != toml.Any(true)
	assert value_false as bool != true
	assert value_false.bool() == false
}

fn test_bool_key_is_not_value() {
	toml_txt := 'true = true
false = false'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value_true := toml_doc.value('true')
	assert value_true == toml.Any(true)
	assert value_true as bool == true
	assert value_true != toml.Any(false)
	assert value_true as bool != false

	value_false := toml_doc.value('false')
	assert value_false == toml.Any(false)
	assert value_false as bool == false
	assert value_false != toml.Any(true)
	assert value_false as bool != true
}

fn test_single_letter_key() {
	toml_txt := '[v]
open_sourced = "Jun 22 2019 20:20:28"'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('v.open_sourced').string()
	assert value == 'Jun 22 2019 20:20:28'
}

fn test_hex_values() {
	// Regression test
	// '0xb' is carefully chosen to include the 'b' character that also denotes binary via 0b prefix.
	// '0xbbbbbb' has repeating 'b' characters, which are valid hex digits.
	toml_txt := 'hex = 0xb
hex_repeating = 0xbbbbbb
hex_mixed = 0xb0bb1e'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('hex')
	assert value as i64 == 11
	assert value.i64() == 11

	value_repeating := toml_doc.value('hex_repeating')
	assert value_repeating as i64 == 12303291
	assert value_repeating.i64() == 12303291

	value_mixed := toml_doc.value('hex_mixed')
	assert value_mixed as i64 == 0xb0bb1e
	assert value_mixed.i64() == 0xb0bb1e
}

fn test_repeated_hex_digits_do_not_allow_invalid_numbers() {
	for literal in ['0bb', '0b10bb', '0xx', '0xbb__bb', '+0xbb', '-0xbb', '0xbb_', '0x_bb'] {
		if _ := toml.parse_text('number = ${literal}') {
			assert false, 'expected invalid number `${literal}` to be rejected'
		}
	}
}

fn test_comment_as_last_value() {
	toml_txt := '
test = 42
# this line has comment as last thing'
	toml_doc := toml.parse_text(toml_txt) or { panic(err) }

	value := toml_doc.value('test')
	assert value as i64 == 42
	assert value.i64() == 42
}

fn test_nan_and_inf_values() {
	mut toml_doc := toml.parse_text('nan = nan') or { panic(err) }
	mut value := toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('nan = nan#comment') or { panic(err) }
	value = toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('nan = -nan') or { panic(err) }
	value = toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('nan = +nan') or { panic(err) }
	value = toml_doc.value('nan')
	assert value.string() == 'nan'

	toml_doc = toml.parse_text('inf = inf') or { panic(err) }
	value = toml_doc.value('inf')
	assert value is f64
	assert math.is_inf(value.f64(), 1)

	toml_doc = toml.parse_text('inf = +inf') or { panic(err) }
	value = toml_doc.value('inf')
	assert math.is_inf(value.f64(), 1)

	toml_doc = toml.parse_text('inf = -inf') or { panic(err) }
	value = toml_doc.value('inf')
	assert math.is_inf(value.f64(), -1)
}

const toml_text = '
modules = [ "ui", "toml" ]
errors = []

[[themes]]
name = "Dracula"
colors = [ "red", "black", "white" ]

[[themes]]
name = "Lemon"
colors = [
	"green",
	"yellow",
	[ "transparent" ]
]

[[tests]]
id = 1

[[tests]]
id = 2

[values]
nan = nan
inf = inf
test = 2
minus-inf = -inf

[[themes]]
name = "Ice"
colors = [
	"blue",
	"white"
]
'

const toml_text_2 = "
[defaults]
  run.flags = ['-f 1']

  [[defaults.env]]
    'RUN_PATH' = '\$OUT_PATH'
    'RUN_TIME' = 5
    'TEST_PATH' = '/tmp/test'
"

const toml_text_3 = '
[[foo.bar]]
baz = 1
bzz = 1

[[foo.bar]]
baz = 2
bzz = 2
'

fn test_value_query_in_array() {
	toml_doc := toml.parse_text(toml_text) or { panic(err) }
	mut value := toml_doc.value('themes[0].colors[1]').string()
	assert value == 'black'
	value = toml_doc.value('themes[1].colors[0]').string()
	assert value == 'green'
	value = toml_doc.value('themes[1].colors[2].[0]').string()
	assert value == 'transparent'
	value = toml_doc.value('modules[1]').string()
	assert value == 'toml'
	value = toml_doc.value('errors[11]').default_to('<none>').string()
	assert value == '<none>'

	value = toml_doc.value('themes[2].colors[0]').string()
	assert value == 'blue'
}

fn test_any_value_query() {
	toml_doc := toml.parse_text(toml_text) or { panic(err) }
	themes := toml_doc.value('themes')
	assert themes.value('[0].colors[0]').string() == 'red'

	themes_arr := toml_doc.value('themes') as []toml.Any
	assert themes_arr[0].value('colors[0]').string() == 'red'

	mut any := themes
	assert any.value('[1].name').string() == 'Lemon'
	any = any.value('[1]')
	assert any.value('name').string() == 'Lemon'

	any = toml_doc.value('themes').value('[1].colors').value('[1]')
	assert any.string() == 'yellow'

	any = toml_doc.value('themes[1]').value('colors[1]')
	assert any.string() == 'yellow'

	any = toml_doc.value('themes[1].colors[0]')
	assert any.string() == 'green'

	any = toml_doc.value('values')
	any = any.value('test')
	assert any.int() == 2
}

fn test_inf_and_nan_query() {
	toml_doc := toml.parse_text(toml_text) or { panic(err) }

	value := toml_doc.value('values.nan').string()
	assert value == 'nan'

	assert math.is_inf(toml_doc.value('values.inf').f64(), 1)
	assert math.is_inf(toml_doc.value('values.minus-inf').f64(), -1)
}

fn test_any_value_query_2() {
	toml_doc := toml.parse_text(toml_text_2) or { panic(err) }
	defaults := toml_doc.value('defaults')
	assert defaults.value('run.flags[0]').string() == '-f 1'
	assert defaults.value('env[0].RUN_TIME').int() == 5
}

fn test_any_value_query_for_nested_tables_array() {
	toml_doc := toml.parse_text(toml_text_3) or { panic(err) }
	items := toml_doc.value('foo.bar').array()
	assert items.len == 2
	assert items[0].value('baz').int() == 1
	assert items[0].value('bzz').int() == 1
	assert items[1].value('baz').int() == 2
	assert items[1].value('bzz').int() == 2
}
