module driver

import os

fn test_canonical_c_object_flags() ! {
	root := os.real_path(os.vtmp_dir()) + os.path_separator + 'c_flag_order_${os.getpid()}'
	vroot := os.join_path(root, 'v')
	for dir, entry in {
		'b': 'b.h'
		'a': 'a.h'
		'c': 'c.h'
		'd': 'A.H'
	} {
		os.mkdir_all(os.join_path(vroot, dir))!
		os.write_file(os.join_path(vroot, dir, entry), '')!
	}
	defer {
		os.rmdir_all(root) or {}
	}
	a := '-I' + os.join_path(vroot, 'a')
	b := '-I' + os.join_path(vroot, 'b')
	c := '-I' + os.join_path(vroot, 'c')
	d := '-I' + os.join_path(vroot, 'd')
	missing := '-I' + os.join_path(vroot, '0_missing')
	canonical := fn [vroot] (flags []string) []string {
		return canonical_c_object_flags(flags, vroot)
	}
	// Macros are sorted by name, and those of one name keep their order.
	assert canonical(['-DB=1', '-DA=2', '-UB', '-DB=0', '-DAB']) == ['-DA=2', '-DAB', '-DB=1',
		'-UB', '-DB=0']
	assert canonical(['-D', 'B=1', '-D', 'A']) == ['-DA', '-DB=1']
	// Folders of V next to each other are sorted; a folder counts where it is first.
	assert canonical([b, '-DX', a, c, a, missing]) == ['-DX', missing, a, b, c]
	assert canonical([c, '-I', os.join_path(vroot, 'a'), b]) == [a, b, c]
	// Other folders and flags stay where they are, and nothing moves across them.
	assert canonical([b, '-I/usr/include', a]) == [b, '-I/usr/include', a]
	assert canonical([c, b, '-std=gnu11', a, '-fwrapv']) == [b, c, '-std=gnu11', a, '-fwrapv']
	assert canonical([b, '-isystem', os.join_path(vroot, 'c'), a]) == [b, '-isystem',
		os.join_path(vroot, 'c'), a]
	assert canonical(['-Xclang', '-DZ', '-DY', '-include', '-DB']) == ['-DY', '-Xclang', '-DZ',
		'-include', '-DB']
	// The folders `a` and `d` have a header of one name, so their order matters.
	assert canonical([d, a, '-DB', '-DA']) == [d, a, '-DB', '-DA']
	assert canonical([a, d, '-DB', '-DA']) == ['-DA', '-DB', a, d]
	// A flag that can define macros itself, or stand for others, keeps everything in place.
	assert canonical(['-DB', '-Wp,-DA=1', '-DA']) == ['-DB', '-Wp,-DA=1', '-DA']
	assert canonical(['-DB', '-DA', '@flags']) == ['-DB', '-DA', '@flags']
	assert canonical([]) == []
}
