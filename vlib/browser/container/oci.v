module container

import json2
import os

// OciDescriptor points at one blob in an OCI layout.
pub struct OciDescriptor {
pub:
	media_type string @[json: 'mediaType']
	digest     string
	size       i64
}

// OciIndex is the top-level index.json document.
pub struct OciIndex {
pub:
	schema_version int @[json: 'schemaVersion']
	manifests      []OciDescriptor
}

// OciManifest describes the image config and layers.
pub struct OciManifest {
pub:
	schema_version int @[json: 'schemaVersion']
	config         OciDescriptor
	layers         []OciDescriptor
}

// OciRuntimeConfig is the runtime section of an image config.
pub struct OciRuntimeConfig {
pub:
	entrypoint  []string @[json: 'Entrypoint']
	cmd         []string @[json: 'Cmd']
	env         []string @[json: 'Env']
	working_dir string   @[json: 'WorkingDir']
}

// OciImageConfig is the image config blob.
pub struct OciImageConfig {
pub:
	architecture string
	os           string
	config       OciRuntimeConfig
}

// OciLayout is the parsed metadata of an OCI image layout.
pub struct OciLayout {
pub:
	root     string
	index    OciIndex
	manifest OciManifest
	config   OciImageConfig
}

// blob_path returns the filesystem path of a descriptor digest, validating
// `<algorithm>:<hex>` and confining the resolved path to `root`.
pub fn blob_path(root string, digest string) !string {
	algorithm := digest.all_before(':')
	if algorithm == '' || algorithm == digest {
		return error('container: invalid OCI digest')
	}
	hex := digest.all_after(':')
	expected_len := match algorithm {
		'sha256' { 64 }
		'sha384' { 96 }
		'sha512' { 128 }
		else { return error('container: unsupported OCI digest algorithm') }
	}
	if hex.len != expected_len {
		return error('container: invalid OCI digest')
	}
	for c in hex {
		if !((c >= `0` && c <= `9`) || (c >= `a` && c <= `f`)) {
			return error('container: invalid OCI digest')
		}
	}
	real_root := os.real_path(root)
	blob := os.join_path(real_root, 'blobs', algorithm, hex)
	resolved := os.real_path(blob)
	prefix := real_root.trim_right(os.path_separator) + os.path_separator
	if !resolved.starts_with(prefix) {
		return error('container: OCI blob path escapes layout root')
	}
	return resolved
}

// read_oci_layout parses oci-layout, index.json, the first manifest, and its
// config. Layer contents are not extracted.
pub fn read_oci_layout(root string) !OciLayout {
	layout_text := os.read_file(os.join_path(root, 'oci-layout'))!
	_ = json2.decode[map[string]json2.Any](layout_text)!

	index := json2.decode[OciIndex](os.read_file(os.join_path(root, 'index.json'))!)!
	if index.manifests.len == 0 {
		return error('container: OCI index has no manifests in ${root}')
	}
	manifest_path := blob_path(root, index.manifests[0].digest)!
	manifest := json2.decode[OciManifest](os.read_file(manifest_path)!)!
	config_path := blob_path(root, manifest.config.digest)!
	config := json2.decode[OciImageConfig](os.read_file(config_path)!)!
	return OciLayout{
		root:     root
		index:    index
		manifest: manifest
		config:   config
	}
}

// command returns the image entrypoint followed by its default command.
pub fn (layout OciLayout) command() []string {
	mut command := layout.config.config.entrypoint.clone()
	command << layout.config.config.cmd
	return command
}

// wasm_layers returns layers whose media type mentions wasm.
pub fn (layout OciLayout) wasm_layers() []OciDescriptor {
	mut layers := []OciDescriptor{}
	for layer in layout.manifest.layers {
		if layer.media_type.to_lower().contains('wasm') {
			layers << layer
		}
	}
	return layers
}
