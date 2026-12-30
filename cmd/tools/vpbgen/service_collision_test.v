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

fn test_service_path_constants_must_be_distinct() {
	file := parse_text('api.proto', 'syntax = "proto3"; package demo;
message Req {}
service API { rpc Get(Req) returns (Req); }
service Api { rpc Get(Req) returns (Req); }')!
	res := resolve_files([file], 'api')!
	assert res.errors == [
		'pbgen: service `demo.Api` and service `demo.API` would both generate the constant `api_service_path`. Rename one of them in the schema.',
	]
}

fn test_method_path_constants_must_be_distinct() {
	file := parse_text('api.proto', 'syntax = "proto3";
message Req {}
service Files {
	rpc GetURL(Req) returns (Req);
	rpc GetUrl(Req) returns (Req);
}')!
	res := resolve_files([file], 'api')!
	assert res.errors == [
		'pbgen: rpc `Files.GetUrl` and rpc `Files.GetURL` would both generate the constant `files_method_get_url`. Rename one of them in the schema.',
	]
}
