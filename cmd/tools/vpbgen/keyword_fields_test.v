module main

fn test_keyword_package_requires_a_module_override_and_fields_are_suffixed() {
	file := parse_text('flags.proto', 'syntax = "proto3";
package shared;
message Flags {
  bool true = 1;
  bool shared = 2;
  bool share = 3;
}
')!
	derived := resolve_files([file], '')!
	assert !is_v_module_name('shared')
	assert module_name_error(derived.module, derived).contains('`-m`')
	res := resolve_files([file], 'flags')!
	check_module_name(res.module, res)!
	assert res.errors.len == 0, res.errors.join_lines()
	assert res.messages[0].fields.map(it.name) == ['true_', 'shared_', 'share']
	codec := emit_codec(res)
	assert codec.contains('packer.write_bool(1, msg.true_)')
	assert codec.contains('packer.write_bool(2, msg.shared_)')
	assert codec.contains('packer.write_bool(3, msg.share)')
}
