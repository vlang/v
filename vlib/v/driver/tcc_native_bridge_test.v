module driver

import os
import v.gen.c as cgen
import v.markused
import v.modulecache
import v.parser
import v.pref
import v.types

fn test_native_bridge_preserves_headers_without_opening_or_expanding_them() {
	source := '#include "does-not-exist.h"\n#include <project/header.h>\n#import "also-not-present.h"\n#include "/native/implementation.m"\nint value;\n'
	// The driver lists the native sources by their real paths, which name a drive on Windows.
	result := v3_tcc_dylib_declarations(source, [os.real_path('/native/implementation.m')])
	assert result == '#define V3CACHE_NATIVE_INTERFACE 1\n#include "does-not-exist.h"\n#include <project/header.h>\n#import "also-not-present.h"\nint value;\n'
}

fn test_native_bridge_owner_retains_native_types_without_reading_headers() {
	bindings := v3_tcc_dylib_function_bindings({
		'bridge_value': true
	})
	assert bindings.owner == '__typeof__(&bridge_value) v3_native_bridge_bridge_value = &bridge_value;\n'
	assert v3_tcc_dylib_native_flags(['-D__TINYC__', '-D', '__TINYC__=1', '-DKEEP=1']) == ['-DKEEP=1']
}

fn test_native_bridge_keeps_fallback_for_mixed_native_language_contexts() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native mixed contexts ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'first.m'), 'static int first(void) { return 1; }\n')!
	os.write_file(os.join_path(root, 'second.mm'), 'extern "C" int second(void) { return 2; }\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include "@DIR/first.m"\n#include "@DIR/second.mm"\nfn main() {}\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(source)
	closure := v3_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
	assert closure.unassignable == 'mixed Objective-C and Objective-C++ bridge contexts'
}

fn test_native_bridge_dependency_manifest_tracks_project_headers() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native bridge manifest ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	compiler := os.join_path(root, 'manifest compiler.sh')
	os.write_file(compiler, '#!/bin/sh\nfor arg do\ncase "$arg" in -E|-dD|-dI) exit 93;; esac\ndone\nexec ${os.quoted_path(cc)} "$@"\n')!
	os.chmod(compiler, 0o755)!

	header := os.join_path(root, 'inner.h')
	os.write_file(header, '#define BRIDGE_VALUE 42\n')!
	os.write_file(os.join_path(root, 'callback.h'), 'typedef void (*BridgeCallback)(void *, int);\n')!
	binding := os.join_path(root, 'binding.h')
	os.write_file(binding, '#pragma once\n#import <CoreText/CoreText.h>\n#import "callback.h"\ntypedef struct { int value; } BridgeValue;\nstatic int bridge_header(BridgeValue value, BridgeCallback callback) { return value.value; }\nstatic CFIndex private_count(CFArrayRef value) { return CFArrayGetCount(value); }\n')!
	native := os.join_path(root, 'native.m')
	os.write_file(native, '#include "inner.h"\n#include "inner.h"\n#include "binding.h"\nenum NativeAnswer { NATIVE_ANSWER = 42 };\nstatic int bridge_value(void) { return BRIDGE_VALUE; }\n')!
	source := os.join_path(root, 'main.c.v')
	os.write_file(source, '#include "@DIR/native.m"\n@[export: "external_callback"]\nfn exported_callback() int { return 42 }\nfn C.external_callback() int\nfn C.bridge_value() int\nfn C.bridge_header(value voidptr) int\nfn main() { assert C.NATIVE_ANSWER == 42 }\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	mut p := parser.Parser.new(prefs)
	a := p.parse_file(source)
	resource := os.join_path(root, 'data.txt')
	os.write_file(resource, 'abcdef')!
	native_inputs := cgen.CacheNativeInputs{
		module_inputs: {
			'assets': [header, resource]
		}
		native_paths:  {
			header: true
		}
	}
	closure := v3_tcc_dylib_native_closure(a, prefs, [], compiler, &native_inputs)
	assert closure.unassignable == ''
	assert 'bridge_value' in closure.functions
	assert 'bridge_header' in closure.functions
	assert 'private_count' !in closure.functions
	assert 'external_callback' !in closure.functions
	assert closure.inputs['assets'] == [resource]
	assert closure.native_sources == [os.real_path(native)]
	assert os.real_path(native) in closure.inputs['__v3_c_flags__']
	assert os.real_path(header) in closure.inputs['__v3_c_flags__']
	os.rm(header)!
	missing := v3_tcc_dylib_native_closure(a, prefs, [], compiler, &native_inputs)
	assert missing.unassignable != ''
}

fn test_native_bridge_framework_headers_use_ordinary_include_paths() ! {
	// The TinyCC bridge serves macOS hosts: it matches the `/` separated paths of
	// framework bundles, and links their headers with symlinks.
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native framework headers ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	headers := os.join_path(root, 'Example.framework', 'Versions', 'A', 'Headers')
	os.mkdir_all(headers)!
	path := os.join_path(headers, 'Example.h')
	os.write_file(path, 'typedef int Example;\n')!
	flags := v3_tcc_dylib_sdk_flags(root, [path])
	assert '-D__MACH__=1' in flags
	assert '-D__has_extension(x)=0' in flags
	include_dir := flags.last().trim_string_left('-I')
	assert os.read_file(os.join_path(include_dir, 'Example', 'Example.h'))! == 'typedef int Example;\n'
}

fn test_native_bridge_links_only_program_frameworks() ! {
	// The TinyCC bridge serves macOS hosts: it matches the `/` separated paths of
	// framework bundles.
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'native program frameworks ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	directory := os.join_path(root, 'System', 'Library', 'Frameworks', 'Example.framework')
	os.mkdir_all(directory)!
	library := os.join_path(directory, 'Example.tbd')
	os.write_file(library, 'stub')!
	flags := v3_tcc_dylib_program_link_flags(['-framework', 'Example', '-framework', 'Cocoa', '-lobjc'], [os.join_path(directory, 'Headers', 'Example.h')], root)
	assert flags == [library, '-lobjc']
}

fn test_native_bridge_keeps_basic_objc_runtime_types() {
	text := tcc_cached_main_source('#include <objc/objc.h>\n#include <Foundation/Foundation.h>\n', '')
	assert text.contains('#include <objc/objc.h>')
	assert !text.contains('Foundation/Foundation.h')
}

fn test_native_bridge_program_frameworks_follow_nested_compiler_dependencies() ! {
	$if !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native program manifest ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'outer.h'), '#include <CoreFoundation/CoreFoundation.h>\n')!
	source := os.join_path(root, 'main.c')
	os.write_file(source, '#include "outer.h"\n')!
	deps := v3_tcc_dylib_program_dependencies(cc, [], source, '-std=gnu11')!
	cf := deps.filter(it.contains('/CoreFoundation.framework/'))
	assert cf.len > 0
	sdk := cf[0].all_before('/System/Library/Frameworks/')
	flags := v3_tcc_dylib_program_link_flags(['-framework', 'CoreFoundation', '-framework', 'Cocoa'], deps, sdk)
	assert flags.any(it.ends_with('/CoreFoundation.framework/CoreFoundation.tbd')), flags.str()
	assert !flags.any(it.contains('/Cocoa.framework/')), flags.str()
}

fn test_native_bridge_keeps_symlinked_vlib_bindings_in_the_consumer() ! {
	$if windows {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_bridge_vlib_link_${os.getpid()}')
	checkout := os.join_path(root, 'checkout')
	library := os.join_path(root, 'original', 'vlib')
	os.mkdir_all(checkout)!
	os.mkdir_all(os.join_path(library, 'os'))!
	os.mkdir_all(os.join_path(root, 'external'))!
	defer { os.rmdir_all(root) or {} }
	os.symlink(library, os.join_path(checkout, 'vlib'))!
	standard := os.join_path(library, 'os', 'binding.c.v')
	os.write_file(standard, 'module os\n#include <sys/select.h>\nfn C.FD_ZERO(set voidptr)\n')!
	external := os.join_path(root, 'external', 'binding.c.v')
	os.write_file(os.join_path(root, 'external', 'native.h'), 'static int external_answer(void) { return 42; }\n')!
	os.write_file(external, 'module external\n#include "@DIR/native.h"\nfn C.external_answer() int\n')!
	mut prefs := pref.new_preferences()
	prefs.vroot = checkout
	prefs.target = pref.host_target()
	mut p := parser.Parser.new(prefs)
	a := p.parse_files([standard, external])
	closure := v3_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
	assert closure.unassignable == '', closure.unassignable
	assert 'FD_ZERO' !in closure.functions
	assert 'external_answer' in closure.functions
}

fn test_native_bridge_uses_c_abi_names_for_aliased_bindings() ! {
	$if !linux && !macos {
		return
	}
	cc := os.find_abs_path_of_executable('cc') or { return }
	root := os.join_path(os.vtmp_dir(), 'native_bridge_c_alias_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	native := os.join_path(root, 'native.h')
	os.write_file(native, 'static int native_answer(int value) { return value + 1; }\n')!
	main := os.join_path(root, 'main.v')
	source := os.join_path(root, 'bridge.c.v')
	os.write_file(main, 'module main\nimport bridgecase\nfn main() { _ = bridgecase.answer() }\n')!
	os.write_file(source, 'module bridgecase\n#include "${native}"\n@[c: \'native_answer\']\nfn C.answer_alias(value i32) i32\n@[c: "native_answer"]\nfn C.second_alias(value i32) i32\n@[c: \'unavailable_unused\']\nfn C.unused_alias() i32\n@[export: "external_callback"]\nfn exported_callback() i32 { return 42 }\n@[c: \'external_callback\']\nfn C.callback_alias() i32\npub fn answer() i32 { return C.answer_alias(40) + C.second_alias(0) }\n')!
	mut prefs := pref.new_preferences()
	prefs.target = pref.host_target()
	prefs.vroot = @VEXEROOT
	mut p := parser.Parser.new(prefs)
	a := p.parse_files([main, source])
	assert p.diagnostics.len == 0, p.diagnostics.str()
	closure := v3_tcc_dylib_native_closure(a, prefs, [], cc, &cgen.CacheNativeInputs{})
	assert closure.unassignable == '', closure.unassignable
	assert 'answer_alias' in closure.functions
	assert 'second_alias' in closure.functions
	mut tc := types.TypeChecker.new(a)
	tc.collect(a)
	tc.check_semantics()
	assert tc.errors.len == 0, tc.errors.str()
	used := markused.mark_used(a, &tc)
	cache_used := markused.mark_used_for_cache(a, &tc, []string{}, {
		'bridgecase': true
	})
	mut state := V3ModuleCacheState{
		manager:          modulecache.Manager{
			dir:     os.join_path(root, 'cache')
			enabled: true
		}
		bundle_valid:     true
		native_bridge:    true
		bridge_functions: closure.functions
	}
	generated := '#include "${native}"\n/* V3CACHE_BODY_BEGIN */\n/* V3CACHE_MODULE main */\n\n/* V3CACHE_BODY_END */\n'
	prepared := prepare_v3_module_cache(generated, &cache_used, &used, &tc, '-std=gnu11',
		'', '', '', []string{}, false, '', 'fixture', unsafe { nil }, mut state)!
	owner := os.join_path(root, 'owner.c')
	consumer := os.join_path(root, 'consumer.c')
	os.write_file(owner, prepared.program_prefix_source)!
	os.write_file(consumer, 'extern int (*v3_native_bridge_native_answer)(int);\nint main(void) { return v3_native_bridge_native_answer(41) != 42; }\n')!
	output := os.join_path(root, 'answer')
	built := os.exec([cc, owner, consumer, '-o', output])
	assert built.exit_code == 0, built.output
	ran := os.exec([output])
	assert ran.exit_code == 0, ran.output
	assert prepared.program_prefix_source.count('v3_native_bridge_native_answer') == 1
	assert !prepared.program_prefix_source.contains('v3_native_bridge_answer_alias')
	assert !prepared.program_prefix_source.contains('v3_native_bridge_second_alias')
	assert !prepared.program_prefix_source.contains('unavailable_unused')
	assert 'callback_alias' !in closure.functions
}
