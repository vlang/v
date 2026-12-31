module main

fn test_grpc_paths_use_each_services_declaring_package() {
	first := parse_text('first.proto', 'syntax = "proto3";
package alpha;
message Query {}
service First { rpc Get(Query) returns (Query); }
')!
	second := parse_text('second.proto', 'syntax = "proto3";
package beta.v1;
message Request {}
service Second { rpc Get(Request) returns (Request); }
')!
	plain := parse_text('plain.proto', 'syntax = "proto3";
message Input {}
service Plain { rpc Get(Input) returns (Input); }
')!
	res := resolve_files([first, second, plain], 'api')!
	assert res.errors.len == 0, res.errors.join_lines()
	code := emit_grpc(res)
	for prefix, service in {
		'first':  'alpha.First'
		'second': 'beta.v1.Second'
		'plain':  'Plain'
	} {
		assert code.contains("pub const ${prefix}_service_path = '/${service}'")
		assert code.contains("pub const ${prefix}_method_get = '/${service}/Get'")
	}
}
