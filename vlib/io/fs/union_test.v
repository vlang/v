module fs

import os

fn union_test_names(entries []DirEntry) []string {
	mut names := []string{cap: entries.len}
	for entry in entries {
		names << entry.name()
	}
	return names
}

fn test_union_shadowing_and_merged_listing() {
	mut lower := memfs()
	lower.mkdir_all('common', os.FileMode{})!
	lower.write_file('shadowed.txt', 'lower'.bytes())!
	lower.write_file('only_lower.txt', 'lower'.bytes())!
	lower.write_file('common/lower.txt', 'lower'.bytes())!
	mut upper := memfs()
	upper.mkdir_all('common', os.FileMode{})!
	upper.write_file('shadowed.txt', 'upper'.bytes())!
	upper.write_file('only_upper.txt', 'upper'.bytes())!
	upper.write_file('common/upper.txt', 'upper'.bytes())!
	u := union_fs([FS(upper), FS(lower)])
	assert read_file(u, 'shadowed.txt')! == 'upper'.bytes()
	assert read_file(u, 'only_lower.txt')! == 'lower'.bytes()
	assert stat(u, 'shadowed.txt')!.size() == u64('upper'.len)
	assert union_test_names(read_dir(u, '.')!) == ['common', 'only_lower.txt', 'only_upper.txt',
		'shadowed.txt']
	assert union_test_names(read_dir(u, 'common')!) == ['lower.txt', 'upper.txt']
	if _ := read_file(u, 'missing.txt') {
		assert false
	}
	subbed := sub(u, 'common')!
	assert union_test_names(read_dir(subbed, '.')!) == ['lower.txt', 'upper.txt']
}

fn test_mount_child_wins_and_root_fallback() {
	mut root := memfs()
	root.mkdir_all('mnt', os.FileMode{})!
	root.write_file('root.txt', 'root'.bytes())!
	root.write_file('mnt/in_root.txt', 'root'.bytes())!
	root.write_file('mnt/shared.txt', 'root'.bytes())!
	mut child := memfs()
	child.write_file('child.txt', 'child'.bytes())!
	child.write_file('shared.txt', 'child'.bytes())!
	mounted := mount(root, 'mnt', child)
	assert read_file(mounted, 'root.txt')! == 'root'.bytes()
	assert read_file(mounted, 'mnt/child.txt')! == 'child'.bytes()
	assert read_file(mounted, 'mnt/shared.txt')! == 'child'.bytes()
	assert read_file(mounted, 'mnt/in_root.txt')! == 'root'.bytes()
	assert union_test_names(read_dir(mounted, 'mnt')!) == ['child.txt', 'in_root.txt', 'shared.txt']
	assert union_test_names(read_dir(mounted, '.')!) == ['mnt', 'root.txt']
	subbed := sub(mounted, 'mnt')!
	assert read_file(subbed, 'shared.txt')! == 'child'.bytes()
	assert mount(root, '../bad', child) is MemFS
}
