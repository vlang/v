module main

fn test_service_interface_collides_with_imported_message() {
	types := parse_text('a.proto', 'syntax = "proto3"; package a; message Status {}')!
	api := parse_text('b.proto', 'syntax = "proto3"; package b;
import "a.proto";
service Status { rpc Get(a.Status) returns (a.Status); }')!
	res := resolve_files([api, types], 'api')!
	assert res.errors == [
		'pbgen: service `b.Status` and message `a.Status` would both be declared as the type `Status`',
	]
}

fn test_service_interface_collisions_use_generated_names() {
	file := parse_text('api.proto', 'syntax = "proto3";
enum JobState { UNKNOWN = 0; }
service job_state {}
service JobApi {}
service job_api {}')!
	res := resolve_files([file], 'api')!
	assert res.errors.len == 2, res.errors.str()
	assert res.errors[0].contains('service `job_state` and enum `JobState`')
	assert res.errors[1].contains('service `job_api` and service `JobApi`')
}
