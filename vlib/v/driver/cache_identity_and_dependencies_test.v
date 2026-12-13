module driver

import os
import v.flat
import v.modulecache
import v.transform
import v.types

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

// The object of a cached module is found under the implementer lists that the
// code of the module can depend on. These tests give module_signature() the
// signature of a program and the modules that the code of one module can name.

const scope_signature = [
	'IError=Error,MessageError,io.Eof,MyErr',
	'Shape=Circle,Square',
	'io.Reader=io.BufferedReader,os.File,Feed',
	'io.Writer=os.File',
	'log.Logger=log.Log',
	'#module Circle=main',
	'#module Error=builtin',
	'#module Feed=main',
	'#module IError=builtin',
	'#module MessageError=builtin',
	'#module MyErr=main',
	'#module Shape=main',
	'#module Square=main',
].join('\n')

fn test_interface_scope_module_facts_keep_exact_numeric_names_and_last_value() {
	short_id := flat.source_type_id('DriverScopeNumeric')
	generic_id := flat.source_type_id('DriverScopeNumeric[int]')
	scopes := parse_v3_interface_scopes('#module DriverScopeNumeric=first\n#module DriverScopeNumeric=second\n#module DriverScopeNumeric[int]=generic\n#module EmptyOwner=')
	assert scopes.modules[short_id] == 'second'
	assert scopes.modules[generic_id] == 'generic'
	assert scopes.declaring_module(short_id) == 'second'
	assert scopes.declaring_module(generic_id) == 'generic'
	assert scopes.declaring_module(flat.source_type_id('EmptyOwner')) == ''
	assert scopes.declaring_module(flat.source_type_id('UnknownDriverScopeNumeric')) == '?'
}

fn visible_modules(names ...string) map[string]bool {
	mut visible := map[string]bool{}
	visible['builtin'] = true
	for name in names {
		visible[name] = true
	}
	return visible
}

fn test_module_signature_holds_the_interfaces_of_the_visible_modules() {
	scopes := parse_v3_interface_scopes(scope_signature)
	assert flat.TypeTextList{ ids: scopes.names }.names() == ['IError', 'Shape', 'io.Reader',
		'io.Writer', 'log.Logger']
	// `builtin` sees its own interface, and neither those of the modules that it
	// does not import nor the one of the program.
	assert scopes.module_signature(visible_modules()) == 'IError=Error,MessageError,io.Eof,MyErr'
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
	].join('\n')
	assert scopes.module_signature(visible_modules('io', 'os', 'log')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
		'log.Logger=log.Log',
	].join('\n')
}

fn test_module_signature_does_not_change_with_the_interfaces_of_the_program() {
	scopes := parse_v3_interface_scopes(scope_signature)
	other := parse_v3_interface_scopes(scope_signature.replace('Shape=Circle,Square', 'Shape=Circle,Square,Triangle') +
		'\nPlugin=Circle\n#module Plugin=main\n#module Triangle=main')
	for visible in [visible_modules(), visible_modules('io'), visible_modules('io', 'os', 'log')] {
		assert scopes.module_signature(visible) == other.module_signature(visible)
	}
}

fn test_module_signature_changes_with_an_implementer_of_a_visible_interface() {
	scopes := parse_v3_interface_scopes(scope_signature)
	other := parse_v3_interface_scopes(scope_signature.replace('io.Writer=os.File', 'io.Writer=os.File,Sink') +
		'\n#module Sink=main')
	assert scopes.module_signature(visible_modules()) == other.module_signature(visible_modules())
	assert scopes.module_signature(visible_modules('io')) != other.module_signature(visible_modules('io'))
}

fn test_builtin_object_signature_does_not_depend_on_error_implementers() {
	signature := scope_signature + '\n#reach MyErr=Shape'
	scopes := parse_v3_interface_scopes(signature)
	other := parse_v3_interface_scopes(signature.replace('IError=Error,MessageError,io.Eof,MyErr',
		'IError=Error,MessageError,io.Eof,OtherErr').replace('Shape=Circle,Square',
		'Shape=Circle,Square,Triangle') + '\n#module OtherErr=main\n#reach OtherErr=Shape')
	assert scopes.object_signature(visible_modules(), true) == '#builtin IError=Error=1938660593,MessageError=71273906'
	assert scopes.object_signature(visible_modules(), true) == other.object_signature(visible_modules(), true)
	// Imported module objects can inspect error payloads and retain their scope.
	assert scopes.module_signature(visible_modules()) != other.module_signature(visible_modules())
	// Other visible interfaces still affect the bundle's generated helpers.
	changed_reader := parse_v3_interface_scopes(signature.replace('io.Reader=io.BufferedReader,os.File,Feed',
		'io.Reader=io.BufferedReader,os.File,Feed,OtherReader'))
	assert scopes.object_signature(visible_modules('io'), true) != changed_reader.object_signature(visible_modules('io'), true)
	// A project module named `hash` is not the builtin bundle.
	state := V3ModuleCacheState{}
	assert v3_cached_object_alias_signature('', scopes, state, ['hash'], []) != v3_cached_object_alias_signature('', other, state, [
		'hash',
	], [])
}

fn test_builtin_object_signature_retains_error_dispatch_collisions() {
	// These names have the same dispatch hashes as Error, MessageError and None__.
	for builtin_name, colliding_name in {
		'Error':        'ABuecGy'
		'MessageError': 'A8n7fFM'
		'None__':       'AH8ogMV'
	} {
		builtin_id := flat.source_type_id(builtin_name)
		collision_id := flat.source_type_id(colliding_name)
		ids := types.stable_interface_type_ids([collision_id, builtin_id])
		assert ids[builtin_id] != types.stable_interface_type_ids([builtin_id])[builtin_id]
		original := 'IError=${builtin_name}\n#module ${builtin_name}=builtin\n#module IError=builtin'
		scopes := parse_v3_interface_scopes(original)
		changed := parse_v3_interface_scopes(original.replace('IError=${builtin_name}',
			'IError=${colliding_name},${builtin_name}') + '\n#module ${colliding_name}=main')
		assert scopes.object_signature(visible_modules(), true) != changed.object_signature(visible_modules(), true)
		assert changed.object_signature(visible_modules(), true) == changed.module_signature(visible_modules())
	}
	unknown := parse_v3_interface_scopes('IError=Mystery\n#module IError=builtin')
	assert unknown.object_signature(visible_modules(), true) == 'IError=Mystery'
}

// An implementer that the module cannot name brings the interfaces among its fields
// with it: the code that tells the implementers of `io.Reader` apart, to compare or
// to print them, handles the `Shape` inside a `Feed` as well.
fn test_module_signature_follows_the_fields_of_implementers_from_outside() {
	signature := scope_signature + '\n#reach Feed=Shape\n#reach io.BufferedReader=io.Reader\n#reach os.File=log.Logger'
	scopes := parse_v3_interface_scopes(signature)
	assert flat.TypeTextList{ ids: scopes.reach[flat.source_type_id('Feed')] }.names() == ['Shape']
	// `os.File` is not visible from `io`, so its `log.Logger` counts too.
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'Shape=Circle,Square',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
		'log.Logger=log.Log',
	].join('\n')
	// From a module that imports `os`, the fields of `os.File` have types that the
	// module sees anyway; `log` is not among its imports here.
	assert scopes.module_signature(visible_modules('io', 'os')) == [
		'IError=Error,MessageError,io.Eof,MyErr',
		'Shape=Circle,Square',
		'io.Reader=io.BufferedReader,os.File,Feed',
		'io.Writer=os.File',
	].join('\n')
	// `builtin` reaches none of this: no implementer of `IError` holds an interface.
	assert scopes.module_signature(visible_modules()) == 'IError=Error,MessageError,io.Eof,MyErr'
}

fn test_module_signature_adds_an_interface_that_implements_a_visible_one() {
	signature := [
		'IError=Error',
		'Stream=Feed',
		'io.Reader=os.File,Stream',
		'#module Error=builtin',
		'#module Feed=main',
		'#module IError=builtin',
		'#module Stream=main',
	].join('\n')
	scopes := parse_v3_interface_scopes(signature)
	assert scopes.module_signature(visible_modules('io')) == [
		'IError=Error',
		'Stream=Feed',
		'io.Reader=os.File,Stream',
	].join('\n')
}

fn test_module_signature_keeps_every_list_when_a_fact_is_missing() {
	// Nothing says which module declares `Mystery`: every module may see it.
	unknown_owner := parse_v3_interface_scopes('IError=Error\nMystery=Thing\n#module Error=builtin\n#module IError=builtin')
	assert unknown_owner.module_signature(visible_modules()) == 'IError=Error\nMystery=Thing'
	// An implementer reaches an interface that has no list.
	signature := 'IError=Error,MyErr\nShape=Circle\n#module Circle=main\n#module Error=builtin\n#module IError=builtin\n#module MyErr=main\n#module Shape=main\n#reach MyErr=Missing'
	unknown_reach := parse_v3_interface_scopes(signature)
	assert unknown_reach.module_signature(visible_modules()) == signature
}

fn test_interface_scopes_split_generic_names_at_the_right_commas() {
	assert flat.TypeTextList{ ids: v3_split_type_names('a,b[c, d],e[f[g,h]],i') }.names() == [
		'a',
		'b[c, d]',
		'e[f[g,h]]',
		'i',
	]
	assert v3_split_type_names('') == []u32{}
	assert flat.source_type_name(v3_interface_line_name('Box[map[string]int]=Crate')) == 'Box[map[string]int]'
	assert flat.source_type_name(v3_interface_line_name('#module Box=main')) == '#module Box'
	scopes := parse_v3_interface_scopes('lists.Seq[K, V]=lists.Pair[K, V],Mine[int, string]\n#module Mine[int, string]=main\n#reach Mine[int, string]=lists.Seq[K, V]')
	assert flat.TypeTextList{ ids: scopes.names }.names() == ['lists.Seq[K, V]']
	assert scopes.modules[flat.source_type_id('Mine[int, string]')] == 'main'
	assert scopes.declaring_module(flat.source_type_id('lists.Seq[K, V]')) == 'lists'
	assert scopes.module_signature(visible_modules('lists')) == 'lists.Seq[K, V]=lists.Pair[K, V],Mine[int, string]'
	assert scopes.module_signature(visible_modules()) == ''
}

// The object itself is named by the C generated for the module, whatever program
// that C was generated for.
fn test_cached_object_content_signature_depends_on_the_generated_c_only() {
	base := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '', '', '', []string{},
		false, '')
	assert v3_cached_object_content_signature(base, 'aa') != v3_cached_object_content_signature(base,
		'ab')
	prod := v3_cached_object_compile_signature(V3CachedObjectCompiler{}, 'c11', '-O2', '', '',
		[]string{}, false, '')
	assert v3_cached_object_content_signature(base, 'aa') != v3_cached_object_content_signature(prod,
		'aa')
}

fn test_cached_module_objects_keep_implicit_runtimes_and_their_dependencies() {
	mut a := flat.FlatAst.new()
	tc := types.TypeChecker.new(&a)
	state := V3ModuleCacheState{
		module_sources:      {
			'builtin':         [@FILE]
			'builtin.closure': [@FILE]
			'sync':            [@FILE]
			'v.embed_file':    [@FILE]
			'os':              [@FILE]
			'support':         [@FILE]
			'unused':          [@FILE]
		}
		bundle_source_paths: {
			a.real_source_path(@FILE): true
		}
		module_dependencies: {
			'builtin.closure': ['support']
		}
	}
	objects := {
		'builtin':         'builtin.o'
		'builtin.closure': 'closure.o'
		'sync':            'sync.o'
		'v.embed_file':    'embed.o'
		'os':              'os.o'
		'support':         'support.o'
		'unused':          'unused.o'
	}
	// Only os is called by the program. Its cached object can also refer to runtime
	// helpers from functions that are absent from the program's used-function set.
	selected := cache_used_object_paths(objects, &map[string]bool{}, 'os__getwd();', tc,
		&state)
	assert selected == ['builtin.o', 'closure.o', 'os.o', 'support.o', 'sync.o', 'embed.o']
}
