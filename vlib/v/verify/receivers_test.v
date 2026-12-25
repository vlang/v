module verify

// Methods of opaque values and fields, reference receivers and immutable
// map and reference arguments of abstract calls.

const receiver_sources = [
	SourceFile{
		file:            'sync/mutex.v'
		module_name:     'sync'
		signatures_only: true
		source:          'module sync
pub struct Mutex {}
pub fn (mut m Mutex) lock() {}
pub fn (mut m Mutex) unlock() {}
'
	},
	SourceFile{
		file:        'main.v'
		module_name: 'main'
		imports:     {
			'sync': 'sync'
		}
		source:      'import sync
struct Counter {
mut:
	mu sync.Mutex
	n  int
}
fn (mut c Counter) bump() {
	c.mu.lock()
	if c.n < 100 { c.n++ }
	c.mu.unlock()
}
fn guard(mut m sync.Mutex) {
	m.lock()
	m.unlock()
}
struct P {
	x int
}
fn (p P) half() int { return p.x / 2 }
fn via_ref(p &P) int { return p.half() }
fn size(m map[string]int) int { return m.len }
fn sized(m map[string]int) int { return size(m) }
fn missing(m sync.Mutex) { m.wait_forever() }
'
	},
]

fn receiver_skip(program Program, name string) string {
	for skipped in program.skipped {
		if skipped.function_name == name { return skipped.reason }
	}
	return ''
}

fn test_methods_of_opaque_values_and_reference_receivers() ! {
	program := generate_sources(receiver_sources, 64)!
	for name in ['Counter.bump', 'guard', 'P.half', 'via_ref', 'sized'] {
		assert receiver_skip(program, name) == '', name
	}
	// A method without a signature is unknown code.
	assert receiver_skip(program, 'missing') == ''
	assert program.obligations.any(it.function_name == 'Counter.bump'
		&& it.description.contains('c.n++'))
}
