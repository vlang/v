// vtest build: !musl? && !sanitized_job?
import os
import gg.testdata.sample_modules

fn draw_fns_api_child_flags() []string {
	$if linux_wayland_session ? {
		$if sokol_wayland ? {
			return ['-d', 'sokol_wayland']
		}
	}
	return []
}

fn test_all_samples_can_be_compiled() {
	vexe := @VEXE
	vroot := os.dir(vexe)
	root := os.join_path(os.vtmp_dir(), 'draw_fns_api_${os.getpid()}')
	os.rmdir_all(root) or {}
	os.mkdir_all(root) or { panic(err) }
	cache_dir := os.join_path(root, 'vcache')
	old_vcache := os.getenv_opt('VCACHE')
	os.setenv('VCACHE', cache_dir, true)
	defer {
		if vcache := old_vcache {
			os.setenv('VCACHE', vcache, true)
		} else {
			os.unsetenv('VCACHE')
		}
		os.rmdir_all(root) or {}
	}
	mut samples := os.walk_ext('${vroot}/vlib/gg/testdata', '.vv')
	samples.sort()
	combined, mut programs := sample_modules.combine(root, samples) or { panic(err) }
	programs << combined
	mut fails := []string{}
	for program_source in programs {
		output := os.join_path(root, os.file_name(program_source).all_before_last('.'))
		args := [vexe, ...draw_fns_api_child_flags(), '-o', output, program_source]
		res := os.exec(args)
		if res.exit_code != 0 {
			eprintln('>>> FAIL ${args.join(' ')}')
			eprintln(res.output)
			fails << args.join(' ')
		}
		println('OK ${args.join(' ')}')
	}
	if fails.len > 0 {
		eprintln('> Failed summary:')
		for f in fails {
			eprintln('   failed cmd: ${f}')
		}
		assert false
	}
}
