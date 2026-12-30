module document

import os

fn test_a_trailing_comment_is_not_the_doc_comment_of_the_next_declaration() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_trailing_comments_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	path := os.join_path(dir, 'sizes.v')
	os.write_file(path, 'module sizes // the sizes module\n\n// min_size is the smallest size.\npub const min_size = 5 // 5 MiB\npub const max_size = 50 // 50 MiB\n\n// big is big.\npub fn big() {} // trailing\npub fn small() {}\n')!
	d := generate(dir, true, true, .auto)!
	consts := d.contents['Constants']!.children
	assert consts.map(it.merge_comments().trim_space()) == [
		'min_size is the smallest size.',
		'',
	]
	assert d.contents['big']!.merge_comments().trim_space() == 'big is big.'
	assert d.contents['small']!.comments == []
	assert !d.head.merge_comments().contains('the sizes module')
}

fn test_follows_code() {
	source := 'const a = 1 // one\n\t// two\n'
	assert follows_code(source, source.index('// one') or { 0 })
	assert !follows_code(source, source.index('// two') or { 0 })
	assert !follows_code('// first', 0)
}

fn test_a_type_declared_after_its_methods_is_documented() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_type_after_methods_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a_methods.v'), 'module any\n\npub fn (a Any) str() string {\n\treturn ""\n}\n')!
	os.write_file(os.join_path(dir, 'b_types.v'), 'module any\n\n// Any is any value.\npub type Any = int | string\n')!
	d := generate(dir, true, true, .auto)!
	any := d.contents['Any']!
	assert any.content == 'pub type Any = int | string'
	assert any.merge_comments().trim_space() == 'Any is any value.'
	assert any.children.map(it.name) == ['str']
}

fn test_the_comments_of_a_symbol_that_is_not_documented_are_not_the_module_comments() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_undocumented_comments_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'a.v'), 'module a\n\n// The a module.\n\n// helper is private.\nfn helper() {}\n\n// first comes first.\npub fn first() {}\n\n// second comes second.\npub fn second() {}\n')!
	// A private symbol is not documented.
	d := generate(dir, true, true, .auto)!
	assert d.head.merge_comments().trim_space() == 'The a module.'
}

fn test_the_comments_of_a_symbol_that_a_filter_leaves_out_are_not_the_module_comments() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_filtered_comments_${os.getpid()}')
	os.rmdir_all(dir) or {}
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	// The first declaration is public, so only the filter leaves it out.
	os.write_file(os.join_path(dir, 'a.v'), 'module a\n\n// The a module.\n\n// first comes first.\n@[inline]\npub fn first() {}\n\n// second comes second.\npub fn second() {}\n')!
	filtered := generate(dir, true, true, .auto, 'second')!
	assert filtered.head.merge_comments().trim_space() == 'The a module.'
	assert filtered.contents['second']!.merge_comments().trim_space() == 'second comes second.'
	assert 'first' !in filtered.contents
}

fn test_private_static_enum_helpers_replace_generated_public_helpers() {
	root := os.join_path(os.vtmp_dir(), 'vdoc_private_enum_helpers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	enum_source := 'pub enum Shade { light dark }\n'
	method_source := 'fn Shade.from(name string) Shade { return .light }\n'
	for method_first in [false, true] {
		source := 'module sample\n' + if method_first {
			method_source + enum_source
		} else {
			enum_source + method_source
		}
		path := os.join_path(root, 'sample.v')
		os.write_file(path, source)!
		mut public_doc := new(root)
		public_doc.parse_file(path)!
		assert 'Shade' in public_doc.contents
		assert 'Shade.from' !in public_doc.contents
		mut all_doc := new(root)
		all_doc.pub_only = false
		all_doc.parse_file(path)!
		method := all_doc.contents['Shade.from']!
		assert !method.is_pub
		assert method.content == 'fn Shade.from(name string) Shade'
	}
}

fn test_private_static_enum_helpers_replace_generated_helpers_across_files() {
	root := os.join_path(os.vtmp_dir(), 'vdoc_private_enum_files_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	enum_path := os.join_path(root, 'enum.v')
	method_path := os.join_path(root, 'method.v')
	os.write_file(enum_path, 'module sample\npub enum Shade { light dark }\n')!
	os.write_file(method_path, 'module sample\nfn Shade.from(name string) Shade { return .light }\n')!
	for paths in [[enum_path, method_path], [method_path, enum_path]] {
		mut public_doc := new(root)
		for path in paths {
			public_doc.parse_file(path)!
		}
		assert 'Shade' in public_doc.contents
		assert 'Shade.from' !in public_doc.contents
	}
}

fn test_generated_flag_methods_for_grouped_attributes() {
	dir := os.join_path(os.vtmp_dir(), 'vdoc_grouped_flag_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	os.write_file(os.join_path(dir, 'permissions.v'), "module permissions

@[json_as_number; flag]
pub enum Perm {
	read
	write
}

@[deprecated: 'use Perm; flag values only']
pub enum Other {
	read
	write
}
")!
	d := generate(dir, true, true, .auto)!
	perm := d.contents['Perm']!
	assert perm.tags == ['@[json_as_number; flag]']
	assert 'json_as_number' in perm.attrs
	assert 'flag' in perm.attrs
	assert perm.children.any(it.name == 'has')
	assert perm.children.any(it.name == 'set')
	assert 'Perm.zero' in d.contents
	assert 'Other.zero' !in d.contents
	assert d.contents['Other']!.attrs.len == 1
}
