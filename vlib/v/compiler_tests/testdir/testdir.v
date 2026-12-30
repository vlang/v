module testdir

import os

// create makes a private directory under os.vtmp_dir() for a compiler test.
// Skip existing paths so a reused process ID cannot pick up stale fixtures.
// The caller removes the directory after the test or suite finishes.
pub fn create(name string) !string {
	base := os.join_path(os.vtmp_dir(), '${name}_${os.getpid()}')
	for i in 0 .. 100 {
		path := '${base}_${i}'
		os.mkdir(path, mode: 0o700) or {
			if os.exists(path) {
				continue
			}
			return err
		}
		return path
	}
	return error('could not create a fresh test directory for ${base}')
}
