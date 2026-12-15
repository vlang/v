// vtest build: macos && arm64

module arm64

import os
import v.parser
import v.pref
import v.ssa
import v.transform
import v.types

fn test_native_poll_sync_fixtures() {
	$if macos && arm64 {
		root := os.join_path(os.vtmp_dir(), 'arm64_poll_sync_batch_${os.getpid()}')
		os.mkdir_all(root)!
		defer { os.rmdir_all(root) or {} }
		darwin := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'sync_darwin.c.v')) or {
			panic(err)
		}
		timing := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'timing_nix.c.v')) or {
			panic(err)
		}
		common := os.read_file(os.join_path(@VMODROOT, 'vlib', 'sync', 'sync.c.v')) or {
			panic(err)
		}
		sync_source := darwin.all_before('// new_mutex creates') +
			'\n' + common.all_after('module sync').all_before('// SpinLock is') +
			'\n' + timing.all_after('module sync') +
			'\n// init initialises the Semaphore' + darwin.all_after('// init initialises the Semaphore').all_before('// wait will') +
			'\n// timed_wait is similar' + darwin.all_after('// timed_wait is similar') +
			'\npub fn monotonic_now() i64 { return sync_mono_now() }\n'
		sync_path := os.join_path(root, 'sync.v')
		os_path := os.join_path(root, 'os.v')
		path := os.join_path(root, 'main.v')
		output := os.join_path(root, 'program')
		os.write_file(sync_path, sync_source)!
		os.write_file(os_path, r'module os
pub fn ls(path string) ![]string { return []string{} }
pub fn is_dir(path string) bool { return false }
pub fn is_link(path string) bool { return false }
')!
		os.cp(os.join_path(@VMODROOT, 'vlib', 'v', 'gen', 'testdata', 'native_poll_sync.vv'), path)!
		paths := [sync_path, os_path, path]
		mut preferences := pref.new_preferences()
		preferences.backend = 'arm64'
		mut p := parser.Parser.new(preferences)
		mut a := p.parse_files(paths)
		assert p.diagnostics.len == 0, p.diagnostics.str()
		mut tc := types.TypeChecker.new(a)
		tc.collect(a)
		tc.annotate_types()
		assert tc.errors.len == 0, tc.errors.str()
		transform.transform(mut a, tc)
		m := ssa.build_with_used(a, map[string]bool{}, tc)
		mut found := false
		for index, typ in m.type_store.types {
			if typ.kind == .struct_t && typ.field_names == ['fd', 'events', 'revents'] {
				poll_type := ssa.TypeID(index)
				assert m.type_size(poll_type) == 8
				assert m.struct_field_offset(poll_type, 1) == 4
				assert m.struct_field_offset(poll_type, 2) == 6
				assert m.type_store.types[typ.fields[1]].width == 16
				assert !m.type_store.types[typ.fields[1]].is_unsigned
				found = true
			}
		}
		assert found
		mut g := Gen.new(m)
		g.gen()
		g.write_and_link(output)
		for name in ['poll', 'semaphore'] {
			result := os.exec([output, name])
			assert result.exit_code == 0, 'fixture ${name}: ${result.exit_code}: ${result.output}'
		}

		empty := os.join_path(root, 'empty')
		target := os.join_path(root, 'target')
		nested := os.join_path(target, 'nested')
		guard := os.join_path(root, 'outside_guard')
		os.mkdir_all(empty)!
		os.mkdir_all(nested)!
		os.write_file(guard, 'outside sentinel')!
		os.write_file(os.join_path(target, '.hidden'), 'hidden')!
		os.write_file(os.join_path(target, '..prefix'), 'prefix')!
		os.write_file(os.join_path(nested, 'child'), 'child')!
		result := os.exec([output, 'directory', empty, target])
		assert result.exit_code == 0, 'fixture directory: ${result.exit_code}: ${result.output}'
		assert !os.exists(target)
		assert !os.exists(empty)
		assert os.read_file(guard)! == 'outside sentinel'
	}
}
