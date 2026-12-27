import toml
import toml.to

fn json_of(text string) string {
	doc := toml.parse_text(text) or { panic('${err.msg()}\nin:\n${text}') }
	return to.json(doc.to_any())
}

fn assert_refused(texts []string) {
	for text in texts {
		if doc := toml.parse_text(text) {
			assert false, 'accepted:\n${text}\nas ${to.json(doc)}'
		}
	}
}

// see https://github.com/vlang/v/issues/37462
fn test_floats_on_any_line_of_an_array() {
	assert json_of('a = [\n  1.5, 2.5, # small\n  3.5\n]') == '{ "a": [ 1.5, 2.5, 3.5 ] }'
	assert json_of('a = [\r\n  1.5,\r\n  2.5 ]') == '{ "a": [ 1.5, 2.5 ] }'
	assert json_of('a = [\n"""x\ny""", 1.5 ]') == '{ "a": [ "x\\ny", 1.5 ] }'
	doc := toml.parse_text('a = [\n  1.5e+20,\n  nan,\n  -inf ]\nb.1.2 = 3')!
	assert doc.value('a[0]').f64() == 1.5e+20
	assert doc.value('a').array().len == 3
	assert doc.value('b.1.2').int() == 3
}

fn test_dotted_number_keys_in_inline_tables() {
	assert json_of('a = [\n  { 1.2 = 3.5, nan = 1 },\n  { -3.b = 1.5 }\n]') == '{ "a": [ { "1": { "2": 3.5 }, "nan": 1 }, { "-3": { "b": 1.5 } } ] }'
}

// see https://github.com/vlang/v/issues/37463
fn test_bare_keys_with_digits_after_a_dash_or_underscore() {
	assert json_of('_1 = 1\n--2 = 2\n_1st = 3\n_2024-01 = 4\na = { _1.b = 5 }') == '{ "_1": 1, "--2": 2, "_1st": 3, "_2024-01": 4, "a": { "_1": { "b": 5 } } }'
	assert_refused(['_+1 = 1', 'a+1 = 1', '1-+1 = 1'])
}

// see https://github.com/vlang/v/issues/37464
fn test_boolean_words_as_keys() {
	assert json_of('true=1\na = { true=1, false  = 2 }\n[[b]]\nfalse=3') == '{ "true": 1, "a": { "true": 1, "false": 2 }, "b": [ { "false": 3 } ] }'
}

// see https://github.com/vlang/v/issues/37470 and https://github.com/vlang/v/issues/37471
fn test_commas_separate_values() {
	assert_refused(['a = [\n  80 # http\n  443 # https\n]', 'a = [1\n2]', 'a = [,1]', 'a = [\n,1]',
		'a = [1,\n,2]', 'a = [1, # c\n, 2]', 'a = [,]', 'a = {, b = 1}', 'a = { b = 1,, c = 2 }',
		'a = { b = 1, }'])
	assert json_of('a = [ # c\n  1 # c\n  , # c\n  2, # c\n # c\n]') == '{ "a": [ 1, 2 ] }'
}
