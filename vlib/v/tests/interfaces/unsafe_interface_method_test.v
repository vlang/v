interface UnsafeReader[T] {
	@[unsafe]
	read() T
}

interface UnsafeIntReader {
	@[unsafe]
	read() int
}

interface EmbeddedUnsafeReader {
	UnsafeIntReader
}

struct UnsafeReading {
	value int
}

@[unsafe]
fn (reading UnsafeReading) read() int {
	return reading.value
}

struct SafeReading {
	value int
}

fn (reading SafeReading) read() int {
	return reading.value
}

fn test_unsafe_interface_dispatch() {
	reader := UnsafeReader[int](UnsafeReading{ value: 7 })
	safe_reader := UnsafeReader[int](SafeReading{ value: 8 })
	embedded := EmbeddedUnsafeReader(UnsafeReading{ value: 9 })
	// Each fixture owns its reading, which is stored by value.
	unsafe {
		assert reader.read() == 7
		assert safe_reader.read() == 8
		assert embedded.read() == 9
	}
}

interface Display {}

interface UnsafeDisplay {
	@[unsafe]
	str() string
}

@[unsafe]
fn (reading UnsafeReading) str() string {
	return 'unsafe custom stringifier'
}

fn (reading SafeReading) str() string {
	return 'safe custom stringifier'
}

fn test_interface_stringification_skips_unsafe_method() {
	reader := Display(UnsafeReading{ value: 7 })
	custom := UnsafeDisplay(UnsafeReading{ value: 8 })
	safe := Display(SafeReading{ value: 9 })
	assert '${reader}' == 'Display(UnsafeReading{})'
	assert '${custom}' == 'UnsafeDisplay(UnsafeReading{})'
	assert '${safe}' == 'Display(safe custom stringifier)'
	// This implementation returns a constant string.
	assert unsafe { custom.str() } == 'unsafe custom stringifier'
}

struct DisplayHolder {
	value Display
}

interface Printable {
	str() string
}

fn test_nested_interface_stringification_skips_unsafe_method() {
	reader := DisplayHolder{ value: Display(UnsafeReading{ value: 7 }) }
	safe := DisplayHolder{ value: Display(SafeReading{ value: 8 }) }
	assert '${reader}' == 'DisplayHolder{\n    value: Display(UnsafeReading{})\n}'
	assert '${safe}' == 'DisplayHolder{\n    value: Display(safe custom stringifier)\n}'

	// Boxing a holder uses the C generator's implicit implementation of Printable.str().
	assert Printable(reader).str() == 'DisplayHolder{\n    value: UnsafeReading{\n        value: 7\n    }\n}'
	assert Printable(safe).str() == 'DisplayHolder{\n    value: safe custom stringifier\n}'
}
