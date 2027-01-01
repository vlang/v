import io
import json2 as json
import os

// json_fuzz feeds arbitrary bytes to json2. Decode errors are expected for
// random input; a panic, an abort or a crash is the bug this harness looks for.
fn main() {
	data := if os.args.len > 1 {
		os.read_bytes(os.args[1]) or { exit(1) }
	} else {
		io.read_all(reader: os.stdin()) or { exit(1) }
	}
	json.decode[json.Any](data.bytestr()) or { return }
}
