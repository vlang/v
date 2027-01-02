module szip

import os

// On Windows, archive entry names that resolve to reserved device names (CON,
// PRN, AUX, NUL, COM1-9, LPT1-9) or that end with a dot or space do not name
// ordinary files. Reject them cross-platform so archives crafted on Windows
// cannot write to a device or silently alias another file on extraction.
fn test_extraction_path_rejects_windows_reserved_device_names() {
	root := os.join_path(os.vtmp_dir(), 'szip_reserved_names_${os.getpid()}')
	for name in [
		'CON',
		'PRN',
		'AUX',
		'NUL',
		'COM1',
		'COM9',
		'LPT1',
		'LPT9',
		'CON.txt',
		'aux.log',
		'nul .dat',
		'COM1.anything',
		'LPT9 .foo',
		'sub/con',
		'sub/aux.txt',
		'sub/NUL',
		'sub/COM2.dat',
	] {
		if _ := extraction_path(root, name) {
			assert false, 'accepted reserved Windows device name `${name}`'
		}
	}
}

fn test_extraction_path_rejects_trailing_dots_and_spaces() {
	root := os.join_path(os.vtmp_dir(), 'szip_reserved_names_${os.getpid()}')
	for name in ['foo.', 'foo ', 'dir /file.txt', 'dir./file.txt', 'dir /file'] {
		if _ := extraction_path(root, name) {
			assert false, 'accepted path component with trailing dot/space `${name}`'
		}
	}
}

fn test_extraction_path_accepts_ordinary_names() {
	root := os.join_path(os.vtmp_dir(), 'szip_reserved_names_${os.getpid()}')
	for name in ['file.txt', 'sub/dir/file.txt', 'console.log', 'COM10.txt', 'LPT0.txt'] {
		path := extraction_path(root, name)!
		assert path.starts_with(root)
	}
}
