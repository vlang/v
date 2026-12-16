import os

// The evaluator links native helper objects that other modules own, and a program
// that imports both gets both `#flag`s. The C backend keeps one of two identical
// flags only. `@VEXEROOT` and `@VMODROOT` name the same root, but can spell it
// differently (`D:/a/v/v` and `D:\a\v\v` on Windows), so an object named through
// both was compiled and linked twice: LNK2005 for v3_modulecache_file_metadata.

fn object_flags(path string) []string {
	mut flags := []string{}
	for line in os.read_lines(path) or { panic(err) } {
		clean := line.trim_space()
		if clean.starts_with('#flag ') && clean.ends_with('.o') {
			flags << clean['#flag '.len..].trim_space()
		}
	}
	return flags
}

fn module_object_flags(dir string, object string) []string {
	mut flags := []string{}
	for name in os.ls(dir) or { panic(err) } {
		if name.ends_with('.v') && !name.ends_with('_test.v') {
			flags << object_flags(os.join_path(dir, name)).filter(it.ends_with('/vlib/${object}'))
		}
	}
	return flags
}

fn test_shared_native_objects_are_spelled_like_their_owners() {
	vlib_dir := os.dir(os.dir(@DIR))
	mut checked := 0
	for name in os.ls(@DIR)! {
		if !name.ends_with('.v') || name.ends_with('_test.v') {
			continue
		}
		for flag in object_flags(os.join_path(@DIR, name)) {
			object := flag.all_after('/vlib/')
			owner_dir := os.join_path(vlib_dir, object.all_before_last('/'))
			owner_flags := module_object_flags(owner_dir, object)
			assert owner_flags.len > 0, '${name}: no module in ${owner_dir} links ${object}'
			assert flag in owner_flags, '${name}: `#flag ${flag}` must match its owner: ${owner_flags}'
			checked++
		}
	}
	assert checked >= 3
}
