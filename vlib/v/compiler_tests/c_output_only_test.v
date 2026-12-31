import os
import v.compiler_tests.testdir

fn read_c_output_fifo(path string) !string {
	mut file := os.open(path)!
	defer { file.close() }
	mut data := []u8{}
	mut buf := []u8{len: 8192}
	for {
		n := file.read(mut buf) or {
			if err is os.Eof {
				break
			}
			return err
		}
		if n == 0 {
			break
		}
		data << buf[..n]
	}
	return data.bytestr()
}

// test_c_output_path_only_writes_c_file validates this v3 regression case.
fn test_c_output_path_only_writes_c_file() ! {
	root := testdir.create('v_c_output_only')!
	defer { os.rmdir_all(root) or {} }
	hello_src := os.join_path(os.dir(@FILE), 'testdata', 'hello.v')
	bin_out := os.join_path(root, 'v_output_only')
	c_out := bin_out + '.c'

	outputs := [bin_out, bin_out + '_second']
	// Repeated no-GC runs exercise the checker struct-field pointer microcache.
	// Its pointer-to-integer field assignment used to be lowered as a managed
	// closure temporary, making this cgen path crash intermittently.
	// Keep all 16 runs, with separate output paths for the two concurrent builds.
	for _ in 0 .. 8 {
		mut jobs := []thread os.Result{cap: outputs.len}
		for out in outputs {
			jobs << spawn os.exec([@VEXE, '-gc', 'none', '-o', out + '.c', hello_src])
		}
		for i, compile in jobs.wait() {
			assert compile.exit_code == 0, compile.output
			assert os.exists(outputs[i] + '.c')
			assert !os.exists(outputs[i])
			assert !compile.output.contains('  > ')
			assert !compile.output.contains('tcc.exe')
			assert !compile.output.contains('cc -std=gnu11')
		}
	}
	// A C-only build is silent, so the pipeline has to be observed with `-v`: it
	// must reach cgen and stop there, without handing anything to a C compiler.
	os.rm(c_out)!
	verbose_compile := os.exec([@VEXE, '-v', '-gc', 'none', '-o', c_out, hello_src])
	assert verbose_compile.exit_code == 0, verbose_compile.output
	assert os.exists(c_out)
	assert !os.exists(bin_out)
	assert verbose_compile.output.contains('cgen'), verbose_compile.output
	assert !verbose_compile.output.contains('tcc.exe'), verbose_compile.output
	assert !verbose_compile.output.contains('cc -std=gnu11'), verbose_compile.output

	$if !windows {
		fifo_out := os.join_path(root, 'v_output_fifo.c')
		mkfifo := os.exec(['mkfifo', fifo_out])
		assert mkfifo.exit_code == 0, mkfifo.output
		reader := spawn read_c_output_fifo(fifo_out)
		fifo_compile := os.exec([@VEXE, '-gc', 'none', '-o', fifo_out, hello_src])
		fifo_source := reader.wait()!
		assert fifo_compile.exit_code == 0, fifo_compile.output
		regular_source := os.read_file(c_out)!
		assert fifo_source == regular_source, fifo_source
		assert !os.exists(bin_out)
		assert !fifo_compile.output.contains('tcc.exe'), fifo_compile.output
		assert !fifo_compile.output.contains('cc -std=gnu11'), fifo_compile.output
	}
}
