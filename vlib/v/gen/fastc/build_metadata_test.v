module fastc

import os
import strings
import v.cmdexec
import v.pref

fn build_metadata_fixture(root string, program string, c_pieces []string) !os.Result {
	$if linux || macos {
		if clang := os.find_abs_path_of_executable('clang') {
			c_path := os.join_path(root, 'main.c')
			write_c_pieces(c_path, c_pieces)!
			return cmdexec.run(clang, ['-std=gnu11', '-pthread', '-o', program, c_path, '-lm'])
		}
	}
	return cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-enable-globals', '-nocache',
		'-o', program, root], '', {
		'VFLAGS':  ''
		'VOSARGS': ''
	})
}

fn test_build_metadata_keeps_declarations_stable_and_initializes_dependents() ! {
	root := os.join_path(os.vtmp_dir(), 'fastc_metadata_init_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'metadata'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'metadata_test' }")!
	os.write_file(os.join_path(root, 'metadata', 'value.v'), r'module metadata
pub const stamp = @BUILD_TIMESTAMP
pub const date = @BUILD_DATE
pub const clock = @BUILD_TIME
pub const copied = stamp
pub const parsed = stamp.i64()
struct Snapshot { captured string = stamp }
pub const saved = Snapshot{}
__global initialized = copied
__global snapshot = Snapshot{}
fn init() {
    assert copied == stamp && initialized == stamp
    assert saved.captured == stamp && snapshot.captured == stamp
    assert parsed > 0 && date.len > 0 && clock.len > 0
}
')!
	os.write_file(os.join_path(root, 'main.v'), r'module main
import metadata
const stamp = @BUILD_TIMESTAMP
const date = @BUILD_DATE
const clock = @BUILD_TIME
const copied = stamp
const literal = "@BUILD_TIMESTAMP"
fn main() {
    assert metadata.copied == metadata.stamp
    assert metadata.parsed == metadata.stamp.i64()
    assert metadata.stamp == @BUILD_TIMESTAMP
    assert metadata.date == @BUILD_DATE
    assert metadata.clock == @BUILD_TIME
    assert copied == metadata.stamp
    assert date == metadata.date
    assert clock == metadata.clock
    assert literal == "@BUILD_TIMESTAMP"
}
')!
	base := pref.new_preferences()
	mut heads := []string{cap: 2}
	mut initializers := []string{cap: 2}
	mut c_pieces := []string{}
	for stamp in ['100', '200'] {
		prefs := pref.Preferences{
			...base
			vroot:           @VEXEROOT
			backend:         'fastc'
			ccompiler:       'clang'
			building_v:      true
			enable_globals:  true
			user_defines:    ['gc_none', 'no_backtrace', 'v3_backend']
			build_timestamp: stamp
			build_date:      'date_${stamp}'
			build_time:      'time_${stamp}'
		}
		generated := generate_files_with_source_paths([root], &prefs)!
		c_pieces = generated.c_pieces
		heads << c_pieces[..generated.units.head_end].join('')
		initializers << c_pieces[generated.units.head_end..generated.units.solo_end].join('')
		assert heads.last().contains('#define main__literal ')
		assert !heads.last().contains('#define main__stamp ')
		assert !heads.last().contains('date_${stamp}')
		assert initializers.last().contains('date_${stamp}')
	}
	assert heads[0] == heads[1]
	assert initializers[0] != initializers[1]

	// Run the last generated fixture to check its startup order.
	program := os.join_path(root, 'program')
	build := build_metadata_fixture(root, program, c_pieces)!
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
}

fn test_fastc_c_piece_output_flushes_partial_buffers_and_preserves_binary_bytes() {
	root := os.join_path(os.vtmp_dir(), 'fastc_c_pieces_${os.getpid()}')
	os.mkdir_all(root) or { panic(err) }
	defer { os.rmdir_all(root) or {} }
	output := os.join_path(root, 'pieces.c')
	large_piece := strings.repeat(`x`, 1024 * 1024 + 3)
	pieces := ['', large_piece, '\x00\xff', 'tail']
	write_c_pieces(output, pieces) or { panic(err) }
	assert os.read_file(output) or { panic(err) } == pieces.join('')
}

fn test_fastc_c_piece_output_reports_device_write_errors() {
	$if linux {
		pieces := []string{len: 64, init: 'x'.repeat(1024)}
		write_c_pieces('/dev/full', pieces) or { return }
		assert false, 'the final buffered write must report the full device'
	}
}
