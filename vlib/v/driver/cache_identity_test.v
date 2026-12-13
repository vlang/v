module driver

import os
import v.modulecache
import v.flat
import v.transform

fn test_cached_collision_identity_requires_a_valid_header_for_the_same_sources() {
	root := os.join_path(os.vtmp_dir(), 'v3_cache_collision_identity_${os.getpid()}')
	saved := os.getenv_opt('V3CACHE')
	os.setenv('V3CACHE', os.join_path(root, 'cache'), true)
	defer {
		if value := saved {
			os.setenv('V3CACHE', value, true)
		} else {
			os.unsetenv('V3CACHE')
		}
		os.rmdir_all(root) or {}
	}
	for mode in ['valid', 'disabled', 'missing', 'corrupt', 'stale', 'other_directory'] {
		source := os.join_path(root, mode, 'first', 'internal', 'internal.v')
		other := os.join_path(root, mode, 'second', 'internal', 'internal.v')
		os.mkdir_all(os.dir(source))!
		os.mkdir_all(os.dir(other))!
		os.write_file(source, 'module internal\npub fn value() int { return 1 }\n')!
		os.write_file(other, 'module internal\npub fn value() int { return 2 }\n')!
		writer := modulecache.new_manager(root, mode, true, '', '')
		entry := writer.write_header('internal', [source], 'module internal\npub fn value() int\n')!
		if mode == 'missing' {
			os.rm(entry.header)!
		} else if mode == 'corrupt' {
			os.write_file(entry.header, 'not a cached interface')!
		} else if mode == 'stale' {
			os.write_file(source, 'module internal\npub fn different() string { return "changed" }\n')!
		}
		reader := modulecache.new_manager(root, mode, mode != 'disabled', '', '')
		files := if mode == 'other_directory' { [other] } else { [source] }
		assert v3_cached_collision_identity(&reader, 'first.internal', 'internal', files) == if mode == 'valid' {
			'internal'
		} else {
			'first.internal'
		}, mode
		// A module already using its full name never adopts another identity.
		assert v3_cached_collision_identity(&reader, 'first.internal', 'first.internal', files) == 'first.internal'
	}
}

fn legacy_merge_monomorph_cache_specs(cached []transform.MonomorphCacheSpec, generated []transform.MonomorphCacheSpec) []transform.MonomorphCacheSpec {
	mut by_key := map[string]transform.MonomorphCacheSpec{}
	for specs in [cached, generated] {
		for spec in specs {
			key := '${spec.decl_key}\x00${spec.module}\x00${spec.args_text().join('\x1f')}'
			by_key[key] = spec
		}
	}
	mut keys := by_key.keys()
	keys.sort()
	mut merged := []transform.MonomorphCacheSpec{}
	for key in keys {
		merged << by_key[key]
	}
	return merged
}

fn test_merge_monomorph_cache_specs_uses_numeric_identity_and_legacy_output_order() {
	// Deliberately intern in the opposite order from the emitted spelling order.
	z_type := flat.source_type_id('SpecMergeZ')
	a_type := flat.source_type_id('SpecMergeA')
	mut specs := []transform.MonomorphCacheSpec{}
	for name in ['z', 'a'] {
		for mod in ['second', 'first'] {
			for ids in [[z_type], [a_type], [a_type, z_type], []u32{}] {
				specs << transform.MonomorphCacheSpec{
					decl_key: name
					module:   mod
					args:     flat.TypeTextList{ ids: ids }
				}
			}
		}
	}
	cached := specs.clone()
	mut generated := specs.clone()
	generated.reverse_in_place()
	assert merge_monomorph_cache_specs(cached, generated) == legacy_merge_monomorph_cache_specs(cached, generated)
	assert merge_monomorph_cache_specs([], []) == []transform.MonomorphCacheSpec{}
}

fn test_merge_monomorph_cache_specs_preserves_serialized_key_last_writer() {
	// The old output-key delimiter can also occur inside an interned spelling.
	// Preserve its last-writer rule at the serialization boundary.
	joined := transform.MonomorphCacheSpec{
		decl_key: 'same'
		module:   'same'
		args:     flat.TypeTextList.from_names(['SpecMergeA\x1fSpecMergeB'])
	}
	split := transform.MonomorphCacheSpec{
		decl_key: 'same'
		module:   'same'
		args:     flat.TypeTextList.from_names(['SpecMergeA', 'SpecMergeB'])
	}
	for specs in [[joined, split, joined], [split, joined, split]] {
		cached := specs[..2]
		generated := specs[2..]
		assert merge_monomorph_cache_specs(cached, generated) == legacy_merge_monomorph_cache_specs(cached, generated)
	}
}
