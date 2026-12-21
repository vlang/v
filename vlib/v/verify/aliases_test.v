module verify

// Type aliases of builtin types, field attributes and structs of other
// modules named through an import alias.

const alias_sources = [
	SourceFile{
		file:          'clock/clock.v'
		module_name:   'clock'
		is_dependency: true
		source:        "module clock
pub type Duration = i64
pub struct Moment {
pub:
	unix i64
	year int @[json: 'y']
}
pub fn (d Duration) str() string { return '' }
"
	},
	SourceFile{
		file:        'main.v'
		module_name: 'main'
		imports:     {
			'c': 'clock'
		}
		source:      'import clock as c
type Ids = []int
type Count = u8
fn year_of(m c.Moment) int { return m.year + 1 }
fn later(d c.Duration) c.Duration {
	if d > 1000 || d < -1000 { return 0 }
	return d * 2
}
fn first(ids Ids) int {
	if ids.len > 0 { return ids[0] }
	return 0
}
fn bump(n Count) Count { return n + 1 }
fn text(d c.Duration) int { return d.str().len }
'
	},
]

fn test_aliases_field_attributes_and_imported_structs() ! {
	program := generate_sources(alias_sources, 64)!
	assert program.skipped.len == 0, program.skipped.str()
	assert program.obligations.any(it.function_name == 'year_of'
		&& it.description.contains('addition'))
	assert program.obligations.any(it.function_name == 'first'
		&& it.description.contains('in bounds'))
	// `Count` is `u8` and gets the same obligations as `u8`.
	assert program.obligations.any(it.function_name == 'bump' && it.description.contains('overflow'))
}
