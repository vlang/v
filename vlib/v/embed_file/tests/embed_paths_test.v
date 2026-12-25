// The absolute path of an embedded file is a build detail: a development build
// re-reads the file from it, while a build that carries the bytes never does.
// Emitting it anyway would leak the build machine's layout into the binary, so
// it is only kept where the reload code can use it.
import os
import v.cmdexec
import v.embed_file

const data = $embed_file('a.txt')
const assets = $embed_dir('embed_dir')

fn test_development_build_keeps_runtime_paths() {
	assert data.str().contains(os.real_path(os.join_path(os.dir(@FILE), 'a.txt')))
	assert assets.root == 'embed_dir'
	assert assets.aroot != ''
	assert os.is_abs_path(assets.aroot)
	for file in assets.files {
		assert file.file.str().contains(assets.aroot)
	}
}

const prod_program = "import v.embed_file

const assets = \$embed_dir('assets')
const data = \$embed_file('assets/secret.txt')

fn main() {
	println('aroot=\${assets.aroot.len}')
	for file in assets.files {
		println('\${file.name}=\${file.file.to_string()}')
	}
	println(data.to_string())
}
"

struct Probe {
	dir    string
	assets string
	exe    string
}

fn build_prod_probe() !Probe {
	dir := os.join_path(os.vtmp_dir(), 'embed_paths_prod_${os.getpid()}')
	os.rmdir_all(dir) or {}
	assets_dir := os.join_path(dir, 'assets')
	os.mkdir_all(os.join_path(assets_dir, 'sub'))!
	os.write_file(os.join_path(assets_dir, 'a.txt'), 'a')!
	os.write_file(os.join_path(assets_dir, 'sub', 'b.txt'), 'b')!
	os.write_file(os.join_path(assets_dir, 'secret.txt'), 'secret')!
	source := os.join_path(dir, 'probe.v')
	os.write_file(source, prod_program)!
	exe := os.join_path(dir, $if windows { 'probe.exe' } $else { 'probe' })
	res := cmdexec.run_in_merged_with_env(@VEXE, ['-prod', '-o', exe, source], '', {
		'VFLAGS': ''
	})
	if res.exit_code != 0 {
		return error('could not build the probe:\n${res.output}')
	}
	return Probe{
		dir:    dir
		assets: assets_dir
		exe:    exe
	}
}

fn test_production_build_does_not_leak_embed_paths() {
	probe := build_prod_probe()!
	defer {
		os.rmdir_all(probe.dir) or {}
	}
	run := os.exec([probe.exe])
	assert run.exit_code == 0, run.output
	assert run.output.contains('aroot=0')
	assert run.output.contains('a.txt=a')
	assert run.output.contains('sub/b.txt=b')
	assert run.output.contains('secret.txt=secret')
	binary := os.read_bytes(probe.exe)!.bytestr()
	// The source-relative display path is kept, so the payload really is there.
	assert binary.contains('assets/secret.txt')
	// The absolute path is only read by the runtime reload, which a production
	// build never does.
	assert !binary.contains(os.real_path(probe.assets))
}
