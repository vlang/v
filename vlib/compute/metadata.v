module compute

import json2
import os

// metadata_schema_version is the compute metadata schema version this module
// reads and writes.
pub const metadata_schema_version = 1

// SourceInfo identifies the shader source and the compiler that produced an
// artifact set.
pub struct SourceInfo {
pub mut:
	language         string
	compiler         string
	compiler_version string
	source_hash      string
}

// TargetInfo describes one compiled artifact for one target format.
// Either `artifact_path` (relative to `ProgramMetadata.base_dir`) or
// in-memory `artifact_bytes` may supply the compiled shader binary.
pub struct TargetInfo {
pub mut:
	format         string
	profile        string
	artifact_path  string
	artifact_hash  string
	artifact_bytes []u8 @[json: '-']
}

// ResourceInfo describes one shader resource binding as reported by reflection.
pub struct ResourceInfo {
pub mut:
	name         string
	kind         string
	access       string
	group_or_set int
	binding      int
	element_type string
	array_shape  string
	minimum_size u64
	layout       string
}

// EntryPointInfo describes one shader entry point and the resources it uses.
pub struct EntryPointInfo {
pub mut:
	name                  string
	stage                 string
	workgroup_size        []u32
	resources             []ResourceInfo
	required_capabilities []string
}

// ProgramMetadata is the frontend-neutral description of a compiled compute
// program: where it came from, which artifacts exist, and what the host must
// bind to use each entry point.
pub struct ProgramMetadata {
pub mut:
	schema_version int
	source         SourceInfo
	targets        []TargetInfo
	entry_points   []EntryPointInfo
	// base_dir is the directory the metadata was read from. Artifact paths are
	// relative to it. It is never part of the serialized document.
	base_dir string @[json: '-']
}

// decode_metadata parses one metadata document and validates it against the
// supported schema version.
pub fn decode_metadata(text string) !ProgramMetadata {
	meta := json2.decode[ProgramMetadata](text, json2.DecoderOptions{
		strict: true
	})!
	meta.validate()!
	return meta
}

// read_metadata reads and validates a metadata document from disk. The
// returned metadata remembers the document's directory as its artifact base.
pub fn read_metadata(path string) !ProgramMetadata {
	mut metadata := decode_metadata(os.read_file(path)!)!
	metadata.base_dir = os.dir(path)
	return metadata
}

// encode returns the compact JSON representation of the metadata.
pub fn (m ProgramMetadata) encode() string {
	return json2.encode(m)
}

// encode_pretty returns indented JSON for checked-in metadata and diagnostics.
pub fn (m ProgramMetadata) encode_pretty() string {
	return json2.encode(m, prettify: true)
}

// target returns the artifact entry for `format`, when the program has one.
pub fn (m ProgramMetadata) target(format string) ?TargetInfo {
	for t in m.targets {
		if t.format == format {
			return t
		}
	}
	return none
}

// entry_point returns the entry point named `name`, when the program has one.
pub fn (m ProgramMetadata) entry_point(name string) ?EntryPointInfo {
	for e in m.entry_points {
		if e.name == name {
			return e
		}
	}
	return none
}
