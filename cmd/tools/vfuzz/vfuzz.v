// vfuzz orchestrates external fuzz engines for V harnesses. The logic lives in
// the vfuzzlib module next to this file, so it can be unit tested; this file is
// only the entry point.
module main

import os
import vfuzzlib

fn main() {
	exit(vfuzzlib.dispatch(os.args[1..]))
}
