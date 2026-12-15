module loaders

import gg
import json2
import os

// SceneMaterial is a glTF 2.0 PBR material reduced to the fields gg can use.
pub struct SceneMaterial {
pub:
	name       string
	base_color gg.Color
	emissive   gg.Color
	metallic   f32
	roughness  f32
	texture    int = -1
}

// SceneNode is one imported node with a local transform and optional mesh.
pub struct SceneNode {
pub:
	name        string
	mesh        int = -1
	skin        int = -1
	camera      int = -1
	light       int = -1
	translation gg.Vec3
	rotation    [4]f32  = [f32(0), 0, 0, 1]!
	scale       gg.Vec3 = gg.Vec3{1, 1, 1}
	children    []int
}

// SceneCamera is a perspective or orthographic camera definition.
pub struct SceneCamera {
pub:
	name  string
	fovy  f32 = 60
	near  f32 = 0.1
	far   f32 = 1000
	ortho bool
}

// SceneLight is a punctual light from KHR_lights_punctual.
pub struct SceneLight {
pub:
	name      string
	color     gg.Color = gg.white
	intensity f32      = 1
	kind      string
}

// SceneAsset bundles everything needed to instantiate a glTF scene.
pub struct SceneAsset {
pub:
	meshes    []gg.Mesh3D
	materials []SceneMaterial
	nodes     []SceneNode
	cameras   []SceneCamera
	lights    []SceneLight
	textures  []string
}

struct DocMaterial {
	name                   string
	pbr_metallic_roughness DocPbr @[json: 'pbrMetallicRoughness']
	emissive_factor        []f32  @[json: 'emissiveFactor']
	base_color_texture     DocTex @[json: 'baseColorTexture']
}

struct DocPbr {
	base_color_factor  []f32  @[json: 'baseColorFactor']
	metallic_factor    f32    @[json: 'metallicFactor']
	roughness_factor   f32    @[json: 'roughnessFactor']
	base_color_texture DocTex @[json: 'baseColorTexture']
}

struct DocTex {
	index int = -1
}

struct DocNode {
	name        string
	mesh        int = -1
	skin        int = -1
	camera      int = -1
	translation []f32
	rotation    []f32
	scale       []f32
	children    []int
	extensions  DocExtensions
}

struct DocExtensions {
	khr_lights_punctual DocLightRef @[json: 'KHR_lights_punctual']
}

struct DocLightRef {
	light int = -1
}

struct DocCamera {
	name         string
	type_        string @[json: 'type']
	perspective  DocPerspective
	orthographic DocOrtho
}

struct DocPerspective {
	yfov  f32 = 60   @[json: 'yfov']
	znear f32 = 0.1  @[json: 'znear']
	zfar  f32 = 1000 @[json: 'zfar']
}

struct DocOrtho {
	ymag f32 = 1    @[json: 'ymag']
	zfar f32 = 1000 @[json: 'zfar']
}

struct DocLight {
	name      string
	color     []f32
	intensity f32 = 1
	type_     string @[json: 'type']
}

// KHR_lights_punctual stores its lights under extensions, never at the root.
struct DocLightExt {
	lights []DocLight
}

struct SceneDocExtensions {
	khr_lights_punctual DocLightExt @[json: 'KHR_lights_punctual']
}

struct DocTexture {
	source int = -1
}

struct SceneDoc {
	materials  []DocMaterial
	nodes      []DocNode
	cameras    []DocCamera
	images     []GltfBuffer
	textures   []DocTexture
	extensions SceneDocExtensions
}

fn color_from_factors(v []f32, fallback f32) gg.Color {
	if v.len < 3 {
		return gg.Color{u8(fallback * 255), u8(fallback * 255), u8(fallback * 255), 255}
	}
	a := if v.len > 3 { v[3] } else { 1 }
	return gg.Color{u8(math_clip(v[0]) * 255), u8(math_clip(v[1]) * 255), u8(math_clip(v[2]) * 255), u8(math_clip(a) * 255)}
}

fn math_clip(v f32) f32 {
	if v < 0 {
		return 0
	}
	if v > 1 {
		return 1
	}
	return v
}

// load_scene_gltf imports meshes, materials, nodes, cameras and punctual
// lights from a glTF 2.0 file in one pass. Animations and skins remain
// available through load_gltf_skin and load_gltf_clips.
pub fn load_scene_gltf(path string) !SceneAsset {
	text := os.read_file(path) or { return error('gg: cannot read "${path}": ${err}') }
	doc := json2.decode[SceneDoc](text) or { return error('gg: invalid glTF scene JSON: ${err}') }
	flat := load_mesh_gltf(path) or { return err }
	// load_mesh_gltf flattens one Mesh3D per primitive, but SceneNode.mesh
	// indexes the source glTF meshes array. Regroup flattened primitives by
	// source mesh so a node keeps all of its primitives and mesh 1 does not
	// alias mesh 0's second primitive.
	meshes := regroup_scene_meshes(text, flat) or { flat }
	mut materials := []SceneMaterial{}
	for m in doc.materials {
		idx := m.pbr_metallic_roughness.base_color_texture.index
		candidate := if m.base_color_texture.index >= 0 { m.base_color_texture.index } else { idx }
		// baseColorTexture.index identifies a texture, not an image. Resolve
		// textures[candidate].source to an image; shared images can make a
		// valid texture index look out of range for images, so check the
		// textures array first.
		mut texture := -1
		if candidate >= 0 && candidate < doc.textures.len {
			img := doc.textures[candidate].source
			if img >= 0 && img < doc.images.len {
				texture = img
			}
		} else if doc.textures.len == 0 {
			// No texture records: fall back to a direct image index so older
			// assets without a textures array keep working.
			if candidate >= 0 && candidate < doc.images.len {
				texture = candidate
			}
		}
		materials << SceneMaterial{
			name:       m.name
			base_color: color_from_factors(m.pbr_metallic_roughness.base_color_factor, 1)
			emissive:   color_from_factors(m.emissive_factor, 0)
			metallic:   m.pbr_metallic_roughness.metallic_factor
			roughness:  m.pbr_metallic_roughness.roughness_factor
			texture:    texture
		}
	}
	mut nodes := []SceneNode{}
	for n in doc.nodes {
		mut pos := gg.Vec3{}
		if n.translation.len >= 3 {
			pos = gg.Vec3{n.translation[0], n.translation[1], n.translation[2]}
		}
		mut scale := gg.Vec3{1, 1, 1}
		if n.scale.len >= 3 {
			scale = gg.Vec3{n.scale[0], n.scale[1], n.scale[2]}
		}
		mut rot := [f32(0), 0, 0, 1]!
		if n.rotation.len >= 4 {
			for i in 0 .. 4 {
				rot[i] = n.rotation[i]
			}
		}
		nodes << SceneNode{
			name:        n.name
			mesh:        n.mesh
			skin:        n.skin
			camera:      n.camera
			light:       n.extensions.khr_lights_punctual.light
			translation: pos
			rotation:    rot
			scale:       scale
			children:    n.children
		}
	}
	mut cameras := []SceneCamera{}
	for c in doc.cameras {
		if c.type_ == 'orthographic' {
			cameras << SceneCamera{ name: c.name, ortho: true, far: c.orthographic.zfar }
		} else {
			cameras << SceneCamera{
				name: c.name
				fovy: c.perspective.yfov
				near: c.perspective.znear
				far:  c.perspective.zfar
			}
		}
	}
	mut lights := []SceneLight{}
	for l in doc.extensions.khr_lights_punctual.lights {
		lights << SceneLight{
			name:      l.name
			color:     color_from_factors(l.color, 1)
			intensity: l.intensity
			kind:      l.type_
		}
	}
	mut textures := []string{}
	for image in doc.images {
		textures << image.uri
	}
	return SceneAsset{meshes, materials, nodes, cameras, lights, textures}
}

// regroup_scene_meshes merges flattened per-primitive meshes back into one
// Mesh3D per source glTF mesh, preserving source grouping. Flat order matches
// meshes_from_gltf (source mesh order, primitive order), so slice by primitive
// counts. Merging lets SceneNode.mesh index the source meshes array directly.
fn regroup_scene_meshes(text string, flat []gg.Mesh3D) ![]gg.Mesh3D {
	doc := json2.decode[GltfDoc](text) or { return error('gg: invalid glTF mesh JSON') }
	if doc.meshes.len == 0 {
		return flat
	}
	mut grouped := []gg.Mesh3D{}
	mut at := 0
	for src in doc.meshes {
		// meshes_from_gltf skips primitives without POSITION, so only those
		// consume entries of the flattened array.
		mut nprim := 0
		for prim in src.primitives {
			if prim.attributes.position >= 0 {
				nprim++
			}
		}
		if nprim == 0 {
			// No loadable primitives: keep a placeholder so source-mesh
			// indexing stays aligned for nodes referencing this mesh.
			grouped << gg.Mesh3D{}
			continue
		}
		if at + nprim > flat.len {
			return error('gg: mesh primitive count mismatch')
		}
		if nprim == 1 {
			grouped << flat[at]
		} else {
			grouped << merge_scene_prims(flat[at..at + nprim])
		}
		at += nprim
	}
	if at != flat.len || grouped.len != doc.meshes.len {
		return error('gg: mesh primitive count mismatch')
	}
	return grouped
}

fn merge_scene_prims(prims []gg.Mesh3D) gg.Mesh3D {
	mut vertices := []gg.Vec3{}
	mut normals := []gg.Vec3{}
	mut uvs := []f32{}
	mut indices := []u32{}
	mut want_normals := false
	mut want_uvs := false
	for pr in prims {
		if pr.normals.len == pr.vertices.len && pr.vertices.len > 0 {
			want_normals = true
		}
		if pr.uvs.len == pr.vertices.len * 2 && pr.vertices.len > 0 {
			want_uvs = true
		}
	}
	for pr in prims {
		base := u32(vertices.len)
		vertices << pr.vertices
		if want_normals {
			if pr.normals.len == pr.vertices.len {
				normals << pr.normals
			} else {
				for _ in 0 .. pr.vertices.len {
					normals << gg.Vec3{0, 1, 0}
				}
			}
		}
		if want_uvs {
			if pr.uvs.len == pr.vertices.len * 2 {
				uvs << pr.uvs
			} else {
				for _ in 0 .. pr.vertices.len * 2 {
					uvs << 0
				}
			}
		}
		for idx in pr.indices {
			indices << base + idx
		}
	}
	return gg.Mesh3D{ vertices: vertices, normals: normals, uvs: uvs, indices: indices }
}
