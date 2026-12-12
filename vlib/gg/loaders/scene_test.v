module loaders

import encoding.base64
import os
import time

fn test_scene_gltf_import() {
	json := '{
		"buffers":[{"uri":"data:application/octet-stream;base64,AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"}],
		"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":36}],
		"accessors":[{"bufferView":0,"byteOffset":0,"componentType":5126,"count":3,"type":"VEC3"}],
		"meshes":[{"primitives":[{"attributes":{"POSITION":0}}]}],
		"materials":[{
			"name":"red",
			"pbrMetallicRoughness":{"baseColorFactor":[1,0,0,1],"metallicFactor":0.2,"roughnessFactor":0.7},
			"emissiveFactor":[0.1,0.1,0.1]
		}],
		"nodes":[{"name":"root","mesh":0,"translation":[1,2,3],"scale":[2,2,2],"children":[]}],
		"cameras":[{"name":"main","type":"perspective","perspective":{"yfov":50,"znear":0.2,"zfar":500}}],
		"images":[{"uri":"tex.png"}],
		"extensions":{"KHR_lights_punctual":{"lights":[{"name":"sun","color":[1,1,1],"intensity":2,"type":"directional"}]}}
	}'
	path := os.join_path(os.temp_dir(), 'gg_scene_${time.now().unix_nano()}.gltf')
	os.write_file(path, json) or { panic('write failed') }
	defer { os.rm(path) or {} }
	asset := load_scene_gltf(path) or { panic(err.msg()) }
	assert asset.meshes.len == 1
	assert asset.materials.len == 1
	assert asset.materials[0].name == 'red'
	assert asset.materials[0].base_color.r == 255
	assert asset.materials[0].metallic == 0.2
	assert asset.nodes.len == 1
	assert asset.nodes[0].translation.x == 1
	assert asset.nodes[0].scale.x == 2
	assert asset.cameras.len == 1
	assert asset.cameras[0].fovy == 50
	assert asset.lights.len == 1
	assert asset.lights[0].intensity == 2
	assert asset.textures.len == 1
}

fn test_scene_gltf_clamps_invalid_texture_index() {
	json := '{
		"buffers":[{"uri":"data:application/octet-stream;base64,AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"}],
		"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":36}],
		"accessors":[{"bufferView":0,"byteOffset":0,"componentType":5126,"count":3,"type":"VEC3"}],
		"meshes":[{"primitives":[{"attributes":{"POSITION":0}}]}],
		"materials":[{
			"name":"bad",
			"pbrMetallicRoughness":{"baseColorTexture":{"index":9}}
		}],
		"images":[{"uri":"tex.png"}]
	}'
	path := os.join_path(os.temp_dir(), 'gg_scene_badtex_${time.now().unix_nano()}.gltf')
	os.write_file(path, json) or { panic('write failed') }
	defer { os.rm(path) or {} }
	asset := load_scene_gltf(path) or { panic(err.msg()) }
	assert asset.materials.len == 1
	assert asset.materials[0].texture == -1
}

fn test_scene_resolves_texture_through_textures_array() {
	// Images [a,b], textures [{source:1}]: baseColorTexture index 0 must
	// select image b (index 1), not image a.
	json := '{
		"buffers":[{"uri":"data:application/octet-stream;base64,AAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAAA"}],
		"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":36}],
		"accessors":[{"bufferView":0,"byteOffset":0,"componentType":5126,"count":3,"type":"VEC3"}],
		"meshes":[{"primitives":[{"attributes":{"POSITION":0}}]}],
		"materials":[{
			"name":"tex",
			"pbrMetallicRoughness":{"baseColorTexture":{"index":0}}
		}],
		"images":[{"uri":"a.png"},{"uri":"b.png"}],
		"textures":[{"source":1}]
	}'
	path := os.join_path(os.temp_dir(), 'gg_scene_tex_${time.now().unix_nano()}.gltf')
	os.write_file(path, json) or { panic('write failed') }
	defer { os.rm(path) or {} }
	asset := load_scene_gltf(path) or { panic(err.msg()) }
	assert asset.materials.len == 1
	assert asset.materials[0].texture == 1
	assert asset.textures[asset.materials[0].texture] == 'b.png'
}

fn test_scene_preserves_source_mesh_grouping() {
	// Source mesh 0 has two primitives, mesh 1 has one. Nodes must index
	// source meshes: mesh 1 selects the third primitive's data, and mesh 0
	// keeps both of its primitives.
	mut raw := []u8{len: 108}
	uri := 'data:application/octet-stream;base64,' + base64.encode(raw)
	json := '{
		"buffers":[{"uri":"${uri}"}],
		"bufferViews":[{"buffer":0,"byteOffset":0,"byteLength":108}],
		"accessors":[
			{"bufferView":0,"byteOffset":0,"componentType":5126,"count":3,"type":"VEC3"},
			{"bufferView":0,"byteOffset":36,"componentType":5126,"count":3,"type":"VEC3"},
			{"bufferView":0,"byteOffset":72,"componentType":5126,"count":3,"type":"VEC3"}
		],
		"meshes":[
			{"primitives":[{"attributes":{"POSITION":0}},{"attributes":{"POSITION":1}}]},
			{"primitives":[{"attributes":{"POSITION":2}}]},
			{"primitives":[]}
		],
		"nodes":[{"name":"a","mesh":0},{"name":"b","mesh":1},{"name":"c","mesh":2}]
	}'
	path := os.join_path(os.temp_dir(), 'gg_scene_group_${time.now().unix_nano()}.gltf')
	os.write_file(path, json) or { panic('write failed') }
	defer { os.rm(path) or {} }
	asset := load_scene_gltf(path) or { panic(err.msg()) }
	assert asset.meshes.len == 3
	assert asset.nodes.len == 3
	assert asset.nodes[0].mesh == 0
	assert asset.nodes[1].mesh == 1
	assert asset.nodes[2].mesh == 2
	// Mesh 0 merges two triangles (6 vertices), mesh 1 has one (3 vertices).
	assert asset.meshes[0].vertices.len == 6
	assert asset.meshes[1].vertices.len == 3
	// A source mesh with no loadable primitives keeps an empty placeholder
	// so later source-mesh indices stay aligned.
	assert asset.meshes[2].vertices.len == 0
}
