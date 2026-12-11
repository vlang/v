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
	return 'custom stringifier'
}

fn test_interface_stringification_skips_unsafe_method() {
	reader := Display(UnsafeReading{ value: 7 })
	custom := UnsafeDisplay(UnsafeReading{ value: 8 })
	assert !'${reader}'.contains('custom stringifier')
	assert !'${custom}'.contains('custom stringifier')
	// This implementation returns a constant string.
	assert unsafe { custom.str() } == 'custom stringifier'
}
