module compute

import os

// max_descriptor_sets bounds descriptor set indices so group_count arithmetic
// in the Vulkan backend cannot overflow.
pub const max_descriptor_sets = 32

// validate checks that the metadata is complete enough for a host to load
// artifacts and bind resources safely.
pub fn (m ProgramMetadata) validate() ! {
	if m.schema_version != metadata_schema_version {
		return error('unsupported compute metadata schema version ${m.schema_version}; ' +
			'expected ${metadata_schema_version}')
	}
	if m.source.language == '' {
		return error('compute metadata: source.language is empty')
	}
	if m.source.compiler == '' {
		return error('compute metadata: source.compiler is empty')
	}
	if m.targets.len == 0 {
		return error('compute metadata: no targets')
	}
	mut formats := map[string]bool{}
	for t in m.targets {
		if t.format == '' {
			return error('compute metadata: target format is empty')
		}
		if t.artifact_path == '' {
			return error('compute metadata: target ${t.format} has no artifact path')
		}
		if os.is_abs_path(t.artifact_path) {
			return error('compute metadata: target ${t.format} artifact path must be relative')
		}
		for part in t.artifact_path.replace('\\', '/').split('/') {
			if part == '..' {
				return error('compute metadata: target ${t.format} artifact path must not ' +
					'contain ..')
			}
		}
		if t.format in formats {
			return error('compute metadata: duplicate target format ${t.format}')
		}
		formats[t.format] = true
	}
	if m.entry_points.len == 0 {
		return error('compute metadata: no entry points')
	}
	mut entry_names := map[string]bool{}
	for e in m.entry_points {
		if e.name == '' {
			return error('compute metadata: entry point name is empty')
		}
		if e.name in entry_names {
			return error('compute metadata: duplicate entry point ${e.name}')
		}
		entry_names[e.name] = true
		if e.stage == '' {
			return error('compute metadata: entry point ${e.name} has no stage')
		}
		mut bindings := map[string]bool{}
		mut resource_names := map[string]bool{}
		for r in e.resources {
			if r.name == '' {
				return error('compute metadata: entry point ${e.name} has an unnamed resource')
			}
			if r.group_or_set < 0 || r.group_or_set >= max_descriptor_sets {
				return error('compute metadata: entry point ${e.name} resource ${r.name} has ' +
					'descriptor set ${r.group_or_set} outside 0..${max_descriptor_sets - 1}')
			}
			if r.name in resource_names {
				return error('compute metadata: entry point ${e.name} has duplicate resource ${r.name}')
			}
			resource_names[r.name] = true
			binding := '${r.group_or_set}:${r.binding}'
			if binding in bindings {
				return error('compute metadata: entry point ${e.name} has duplicate binding ${binding}')
			}
			bindings[binding] = true
		}
	}
}

// validate checks that a manifest names distinct programs with usable sources.
pub fn (m Manifest) validate() ! {
	if m.version != manifest_version {
		return error('unsupported .vcompute manifest version ${m.version}; expected ${manifest_version}')
	}
	if m.programs.len == 0 {
		return error('.vcompute manifest declares no programs')
	}
	mut names := map[string]bool{}
	for p in m.programs {
		if p.name == '' {
			return error('.vcompute manifest has a program without a name')
		}
		if p.name in ['.', '..'] || p.name.contains('/') || p.name.contains('\\')
			|| p.name.contains(':') {
			return error('.vcompute program name must be a plain file name: ${p.name}')
		}
		if p.name in names {
			return error('.vcompute manifest has duplicate program ${p.name}')
		}
		names[p.name] = true
		if p.source == '' {
			return error('.vcompute program ${p.name} has no source')
		}
		if os.is_abs_path(p.source) {
			return error('.vcompute program ${p.name} source must be relative: ${p.source}')
		}
		if os.file_ext(p.source) !in shader_source_extensions {
			return error('.vcompute program ${p.name} has unsupported source ${p.source}')
		}
		if p.entries.len == 0 {
			return error('.vcompute program ${p.name} declares no entry points')
		}
		if p.targets.len == 0 {
			return error('.vcompute program ${p.name} declares no targets')
		}
	}
}
