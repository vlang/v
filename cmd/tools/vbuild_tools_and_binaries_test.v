import os
import v.cmdexec
import v.pref

const packaging_compiler_name = 'v' + $if windows { '.exe' } $else { '' }

fn testsuite_begin() {
	run_packaging_compiler_probe()
	run_binary_compiler_probe()
}

fn run_packaging_compiler_probe() {
	if os.getenv('VTEST_SANDBOXED_PACKAGING') != '1'
		|| os.file_name(os.executable()) != packaging_compiler_name {
		return
	}
	mut output := ''
	for i, arg in os.args {
		if arg == '-o' && i + 1 < os.args.len {
			output = os.args[i + 1]
		}
	}
	if output != '' {
		os.cp(os.executable(), output) or { panic(err) }
		os.chmod(output, 0o755) or { panic(err) }
		os.write_file(output + '.manifest', os.file_name(output)) or { panic(err) }
	}
	exit(0)
}

fn test_build_tools_keeps_manifests_beside_each_packaged_executable() ! {
	root := os.join_path(os.vtmp_dir(), 'v build tools manifests ${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	suffix := $if windows { '.exe' } $else { '' }
	tool := os.join_path(root, 'vbuild-tools' + suffix)
	built := cmdexec.run(@VEXE, ['-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbuild-tools.v')])
	assert built.exit_code == 0, built.output
	// A small compiler substitute makes packaging produce sidecars on every host,
	// independently of which Windows linker is installed.
	fake := os.join_path(root, packaging_compiler_name)
	os.cp(os.executable(), fake)!
	tools := os.join_path(root, 'cmd', 'tools')
	os.mkdir_all(os.join_path(root, 'vlib'))!
	os.mkdir_all(os.join_path(tools, 'vwhere'))!
	os.mkdir_all(os.join_path(tools, 'builders'))!
	os.mkdir_all(os.join_path(tools, 'testing'))!
	os.cp(os.join_path(@VEXEROOT, 'cmd', 'tools', 'testing', 'output_normal.v'),
		os.join_path(tools, 'testing', 'output_normal.v'))!
	for source in ['vplain.v', 'vsample_builder.v', os.join_path('vwhere', 'main.v')] {
		os.write_file(os.join_path(tools, source), 'fn main() {}\n')!
	}
	// A former sidecar must be replaced along with its tool.
	os.write_file(os.join_path(tools, 'vwhere', 'vwhere' + suffix + '.manifest'), 'stale')!
	mut environment := os.environ()
	environment['VEXE'] = fake
	environment['VFLAGS'] = ''
	environment['VTEST_SANDBOXED_PACKAGING'] = '1'
	environment['VTEST_ONLY'] = 'vplain,vsample_builder,vwhere'
	environment['VJOBS'] = '1'
	mut process := os.new_process(tool)
	process.set_args(['build-tools'])
	process.set_environment(environment)
	process.set_redirect_stdio_merged()
	process.run()
	output := process.stdout_slurp()
	process.wait()
	code := process.code
	process.close()
	assert code == 0, output
	for relative in ['vplain', os.join_path('vwhere', 'vwhere'),
		os.join_path('builders', 'vsample_builder')] {
		binary := os.join_path(tools, relative + suffix)
		assert os.is_executable(binary), output
		assert os.read_file(binary + '.manifest')! == os.file_name(binary)
	}
	assert !os.exists(os.join_path(tools, 'vwhere' + suffix + '.manifest'))
	assert !os.exists(os.join_path(tools, 'vsample_builder' + suffix + '.manifest'))
}

const build_compiler_name = 'v compiler'

fn run_binary_compiler_probe() {
	capture := os.getenv('VBUILD_CAPTURE')
	if capture == '' || os.file_name(os.executable()) != build_compiler_name {
		return
	}
	args := os.args[1..]
	if '-prod' in args && os.getenv('VFLAGS') == '-cc tcc' && '-cc' !in args {
		exit(88)
	}
	name := args[args.index('-o') + 1]
	os.write_file(capture + name, args.join('\n')) or { panic(err) }
	exit(0)
}

fn test_build_vbinaries_selects_a_production_compiler_and_keeps_literal_paths() ! {
	$if windows {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'v binary builds ${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'vlib'))!
	defer { os.rmdir_all(root) or {} }
	tool := os.join_path(root, 'build-vbinaries')
	built := cmdexec.run(@VEXE, ['-o', tool,
		os.join_path(@VEXEROOT, 'cmd', 'tools', 'vbuild-vbinaries.v')])
	assert built.exit_code == 0, built.output
	compiler := os.join_path(root, build_compiler_name)
	os.cp(os.executable(), compiler)!
	for index, flags in ['-cc tcc', '-cc gcc', '-cc tcc -cc gcc'] {
		capture := os.join_path(root, 'capture_${index}_')
		mut environment := os.environ()
		environment['VEXE'] = compiler
		environment['VFLAGS'] = flags
		environment['VBUILD_CAPTURE'] = capture
		mut process := os.new_process(tool)
		process.set_environment(environment)
		process.set_redirect_stdio_merged()
		process.run()
		output := process.stdout_slurp()
		process.wait()
		code := process.code
		process.close()
		assert code == 0, output
		for name in ['v_g', 'v_prod_g', 'v_cg', 'v_prod'] {
			args := os.read_file(capture + name)!.split('\n')
			assert args[0..2] == ['-o', name]
			assert args.last() == 'cmd/v'
			assert ('-prod' in args) == name.starts_with('v_prod')
			assert ('-g' in args) == (name in ['v_g', 'v_prod_g'])
			assert ('-cg' in args) == (name == 'v_cg')
			if index == 0 && name.starts_with('v_prod') {
				cc := args.index('-cc')
				assert cc >= 0, args.str()
				assert !pref.ccompiler_is_tinycc(args[cc + 1]), args.str()
			} else {
				assert '-cc' !in args, args.str()
			}
		}
		assert !os.exists(capture + 'v_prod_cg')
	}
}
