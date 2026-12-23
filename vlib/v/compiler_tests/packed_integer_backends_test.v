import os
import v.tempname

// Exercise the same source and expected output as the C inout regression.
// Run the native case on each host architecture. Use Node for JS and WASI.
fn test_packed_integer_backends() {
	$if !linux && !macos {
		return
	}
	dir := os.join_path(os.vtmp_dir(), 'packed_integer_' + tempname.unique_token())
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	fixture := os.join_path(os.dir(os.dir(@FILE)), 'slow_tests', 'inout', 'packed_integer')
	source := os.join_path(dir, 'packed.v')
	expected := os.read_file(fixture + '.out')!
	os.cp(fixture + '.vv', source)!
	mut targets := ['eval', 'fastc']
	$if amd64 || arm64 {
		targets << 'native'
	}
	node := os.find_abs_path_of_executable('node') or { '' }
	runner := os.join_path(dir, 'wasi.cjs')
	if node != '' {
		os.write_file(runner, packed_wasi_runner)!
		targets << ['js', 'wasm']
	}
	results := packed_run(targets, source, dir, runner, node)
	for i, result in results {
		target := targets[i]
		assert result.exit_code == 0, '${target} failed\n${result.output}'
		assert result.output.trim_space() == expected.trim_space(), target
	}
	for statement in ['i := -1\n\ta[i] = 4', 'i := 8\n\tprintln(int(a[i]))',
		'i := u65(1) << 64\n\ta[i] = 4', 'i := u65(1) << 64\n\tprintln(int(a[i]))',
		'i := u65(1) << 64\n\ta[1 + i] = 4', 'i := u65(1) << 64\n\ta[i + 1] = 4'] {
		bad := os.join_path(dir, 'bounds.v')
		os.write_file(bad, 'fn main() {\n\tmut a := [8]u7{packed: true}\n\ta[1] = 17\n\t${statement}\n}\n')!
		failures := packed_run(targets, bad, dir, runner, node)
		for i, failed in failures {
			target := targets[i]
			assert failed.exit_code != 0, '${target} accepted ${statement}'
			assert failed.output.contains('out of range') || failed.output.contains('out of bounds'), '${target} ${failed.output}'
		}
	}
}

fn packed_run(targets []string, source string, dir string, runner string, node string) []os.Result {
	mut jobs := []thread os.Result{}
	for target in targets {
		mut args := [@VEXE, '-no-parallel', '-b', target]
		if target != 'eval' {
			args << ['-o', os.join_path(dir, 'packed.' + target)]
		}
		args << source
		jobs << spawn os.exec(args)
	}
	mut results := jobs.wait()
	for i, target in targets {
		if target == 'eval' {
			continue
		}
		build := results[i]
		assert build.exit_code == 0, '${target} compile failed\n${build.output}'
		output := os.join_path(dir, 'packed.' + target)
		results[i] = match target {
			'js' { os.exec([node, output]) }
			'wasm' { os.exec([node, '--no-warnings', runner, output]) }
			else { os.exec([output]) }
		}
	}
	return results
}

const packed_wasi_runner = "const { WASI } = require('node:wasi');
const wasi = new WASI({ version: 'preview1', returnOnExit: true });
const code = new WebAssembly.Module(require('node:fs').readFileSync(process.argv[2]));
const instance = new WebAssembly.Instance(code, { wasi_snapshot_preview1: wasi.wasiImport });
process.exitCode = wasi.start(instance);
"
