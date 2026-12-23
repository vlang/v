interface FirstReader {
	read() int
}

interface SecondReader {
	read() int
}

interface CombinedReader {
	FirstReader
	SecondReader
}

struct SharedReader {}

fn (reader SharedReader) read() int {
	return 1
}

fn test_embedded_interfaces_can_share_the_same_method_signature() {
	reader := CombinedReader(SharedReader{})
	assert reader.read() == 1
}
