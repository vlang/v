import json2

// Long whitespace and newline runs must be consumed iteratively, without
// exhausting the call stack.
fn test_scanner_handles_long_whitespace_runs() {
	for input in ['\n'.repeat(200_000) + '1', ' '.repeat(1_000_000) + '1'] {
		mut scanner := json2.new_scanner(input)
		tok := scanner.next()!
		assert tok.kind == .int
		assert tok.literal() == '1'
	}
}
