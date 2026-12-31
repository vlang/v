import os

const programs = {
	'tls':   "import net.mbedtls

fn main() {
	mut conn := mbedtls.new_ssl_conn(validate: false)!
	conn.dial('127.0.0.1', 1) or { println('not connected') }
}
"
	'ecdsa': "import crypto.ecdsa

fn main() {
	public_key, private_key := ecdsa.generate_key()!
	signature := private_key.sign('message'.bytes())!
	println(public_key.verify('message'.bytes(), signature)!)
}
"
}

const outputs = {
	'tls':   'not connected'
	'ecdsa': 'true'
}

fn build(dir string, name string) os.Result {
	source := os.join_path(dir, '${name}.v')
	os.write_file(source, programs[name]) or { panic(err) }
	return os.exec([@VEXE, '-prod', '-cc', 'cc', '-o', os.join_path(dir, name), source])
}

// V compiles the C sources of mbedtls without -flto. The linker still has to drop the
// functions that a program does not use, like the ones for LMS signatures.
fn test_prod_programs_have_no_unused_mbedtls_code() {
	dir := os.join_path(os.vtmp_dir(), 'mbedtls_prod_unused_code_${os.getpid()}')
	os.mkdir_all(dir)!
	defer { os.rmdir_all(dir) or {} }
	mut builds := map[string]thread os.Result{}
	for name, _ in programs {
		builds[name] = spawn build(dir, name)
	}
	for name, job in builds {
		result := job.wait()
		assert result.exit_code == 0, result.output
		exe := os.join_path(dir, name)
		run := os.exec([exe])
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == outputs[name]
		content := os.read_file(exe)!
		assert content.contains('mbedtls_ecp_mul'), name
		assert !content.contains('mbedtls_lms_verify'), name
	}
}
