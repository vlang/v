module compute

import os
import toml

// manifest_version is the .vcompute manifest version this module accepts.
pub const manifest_version = 1

// shader_source_extensions lists the shader source file extensions the build
// tool knows how to compile.
pub const shader_source_extensions = ['.slang', '.wgsl']

// ProgramSpec is one shader program declared in a .vcompute manifest.
pub struct ProgramSpec {
pub mut:
	name    string
	source  string
	entries []string
	targets []string
}

// Manifest is the parsed form of an optional .vcompute build description.
pub struct Manifest {
pub mut:
	version  int
	programs []ProgramSpec @[toml: program]
}

// decode_manifest parses and validates a .vcompute manifest.
pub fn decode_manifest(text string) !Manifest {
	manifest := toml.decode[Manifest](text)!
	manifest.validate()!
	return manifest
}

// read_manifest reads and validates a .vcompute manifest from disk.
pub fn read_manifest(path string) !Manifest {
	return decode_manifest(os.read_file(path)!)
}

// program_named returns the program declaration named `name`, when present.
pub fn (m Manifest) program_named(name string) ?ProgramSpec {
	for p in m.programs {
		if p.name == name {
			return p
		}
	}
	return none
}
