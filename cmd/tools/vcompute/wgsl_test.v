module main

const wgsl_fixture = '
@group(0) @binding(0) var<storage, read_write> src: array<f32>;
@group(1) @binding(2) var<uniform> params: Params;

@compute @workgroup_size(64)
fn main(@builtin(global_invocation_id) gid: vec3<u32>) {
    dst[gid.x] = src[gid.x];
}
'

fn test_parse_wgsl_bindings() {
	resources := parse_wgsl_bindings(wgsl_fixture)!
	assert resources.len == 2
	assert resources[0].name == 'src'
	assert resources[0].group_or_set == 0
	assert resources[0].binding == 0
	assert resources[0].kind == 'storageBuffer'
	assert resources[0].access == 'read_write'
	assert resources[0].element_type == 'f32'
	assert resources[1].name == 'params'
	assert resources[1].group_or_set == 1
	assert resources[1].binding == 2
	assert resources[1].kind == 'uniformBuffer'
}

fn test_parse_wgsl_workgroup_size() {
	assert parse_wgsl_workgroup_size(wgsl_fixture, 'main') == [u32(64), 1, 1]
	assert parse_wgsl_workgroup_size('@compute @workgroup_size(8, 4, 2) fn run() {}', 'run') == [
		u32(8),
		4,
		2,
	]
	assert parse_wgsl_workgroup_size('fn run() {}', 'run') == []u32{}
}

fn test_parse_wgsl_workgroup_size_ignores_longer_entry_names() {
	source := '@compute @workgroup_size(8) fn main() {}
@compute @workgroup_size(2) fn main2() {}'
	assert parse_wgsl_workgroup_size(source, 'main') == [u32(8), 1, 1]
	assert parse_wgsl_workgroup_size(source, 'main2') == [u32(2), 1, 1]
}

fn test_wgsl_element_type() {
	assert wgsl_element_type('array<f32>') == 'f32'
	assert wgsl_element_type('array<vec4<u32>, 16>') == 'vec4<u32>'
	assert wgsl_element_type('f16') == 'f16'
}

fn test_wgsl_non_buffer_bindings() {
	source := wgsl_reflection_source('
// @group(0) @binding(9) var ignored: sampler;
/* @group(0) /* @binding(7) */ var ignored: sampler; */
@group (0u) @binding(0) var image: texture_2d<f32>;
@binding(1) @group(0) var image_sampler: sampler;
@group(0) @binding(2) var out_tex: texture_storage_2d<rgba8unorm, write>;
@group(0) @binding(3) var <storage, read> src: array<f32>;')!
	resources := parse_wgsl_bindings(source)!
	assert resources.len == 4
	assert resources[0].kind == 'texture_2d'
	assert resources[1].kind == 'sampler'
	assert resources[2].kind == 'texture_storage_2d'
	assert resources[2].access == 'write'
	assert resources[3].kind == 'storageBuffer'
	assert resources[3].name == 'src'
}

fn test_wgsl_rejects_unresolved_reflection() {
	if _ := parse_wgsl_bindings('@group(0) @binding(BINDING) var s: sampler;') {
		assert false, 'unresolved binding was discarded'
	}
	source := '@compute @workgroup_size(16u, 8i) fn a() {}
@compute @workgroup_size(N) fn b() {}
fn c() {}'
	assert parse_wgsl_workgroup_size(source, 'a') == [u32(16), 8, 1]
	assert parse_wgsl_workgroup_size(source, 'b') == []u32{}
	assert parse_wgsl_workgroup_size(source, 'c') == []u32{}
}

fn test_wgsl_nested_array_element_types() {
	source := '@group(0) @binding(0) var<storage, read> m: array<array<f32, 4>, 8>;'
	resources := parse_wgsl_bindings(source)!
	assert resources[0].element_type == 'array<f32, 4>'
	assert wgsl_element_type('array<array<vec4<u32>, 2>>') == 'array<vec4<u32>, 2>'
	assert wgsl_element_type('array<array<u32, (1 << 2)>, 8>') == 'array<u32, (1 << 2)>'
}
