// A development build of `$embed_dir` keeps the file list it compiled, but reads
// each file's contents from disk when they are first asked for. A production
// build carries both. Adding a file to the directory changes no source file, so
// the cache has to sign the directory itself to notice it.
import os
import v.cmdexec

const program = "import v.embed_file

const assets = \$embed_dir('assets')

fn main() {
	for f in assets.files {
		println('\${f.name}=\${f.file.to_string()}')
	}
}
"

struct Probe {
	dir    string
	assets string
	exe    string
	flags  []string
}

fn build_probe(name string, flags []string) !Probe {
	dir := os.join_path(os.vtmp_dir(), 'embed_dir_${name}_${os.getpid()}')
	os.rmdir_all(dir) or {}
	assets := os.join_path(dir, 'assets')
	os.mkdir_all(os.join_path(assets, 'sub'))!
	os.write_file(os.join_path(assets, 'a.txt'), 'a')!
	os.write_file(os.join_path(assets, 'sub', 'b.txt'), 'b')!
	os.write_file(os.join_path(dir, 'probe.v'), program)!
	probe := Probe{
		dir:    dir
		assets: assets
		exe:    os.join_path(dir, $if windows { 'probe.exe' } $else { 'probe' })
		flags:  flags
	}
	probe.rebuild()!
	return probe
}

fn (p Probe) rebuild() ! {
	mut args := p.flags.clone()
	args << ['-o', p.exe, os.join_path(p.dir, 'probe.v')]
	res := cmdexec.run_in_merged_with_env(@VEXE, args, '', {
		'VFLAGS':                          ''
		'V3_ENABLE_UNCHANGED_BUILD_CACHE': '1'
	})
	if res.exit_code != 0 {
		return error('could not build the probe:\n${res.output}')
	}
}

fn (p Probe) run() string {
	res := os.exec([p.exe])
	assert res.exit_code == 0, res.output
	return res.output
}

fn test_development_build_reads_contents_but_not_new_files() {
	probe := build_probe('dev', [])!
	defer {
		os.rmdir_all(probe.dir) or {}
	}
	assert probe.run() == 'a.txt=a\nsub/b.txt=b\n'
	os.write_file(os.join_path(probe.assets, 'a.txt'), 'A')!
	assert probe.run() == 'a.txt=A\nsub/b.txt=b\n'
	os.write_file(os.join_path(probe.assets, 'c.txt'), 'c')!
	assert probe.run() == 'a.txt=A\nsub/b.txt=b\n'
	probe.rebuild()!
	assert probe.run() == 'a.txt=A\nc.txt=c\nsub/b.txt=b\n'
}

fn test_prod_build_carries_the_payloads() {
	probe := build_probe('prod', ['-prod'])!
	defer {
		os.rmdir_all(probe.dir) or {}
	}
	assert probe.run() == 'a.txt=a\nsub/b.txt=b\n'
	os.write_file(os.join_path(probe.assets, 'a.txt'), 'A')!
	os.write_file(os.join_path(probe.assets, 'c.txt'), 'c')!
	assert probe.run() == 'a.txt=a\nsub/b.txt=b\n'
	probe.rebuild()!
	assert probe.run() == 'a.txt=A\nc.txt=c\nsub/b.txt=b\n'
}
