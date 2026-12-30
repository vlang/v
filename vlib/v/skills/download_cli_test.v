import net
import os
import time
import v.cmdexec

const root = os.join_path(os.vtmp_dir(), 'download_cli_${os.getpid()}')
const tool = os.join_path(root, $if windows { 'vdownload.exe' } $else { 'vdownload' })

fn testsuite_begin() {
	os.mkdir_all(root) or { panic(err) }
	build := os.exec([@VEXE, '-o', tool, os.join_path(@VEXEROOT, 'cmd', 'tools', 'vdownload.v')])
	assert build.exit_code == 0, build.output
}

fn testsuite_end() {
	os.rmdir_all(root) or {}
}

fn serve_downloads(mut listener net.TcpListener, bodies []string) int {
	defer { listener.close() or {} }
	for i, body in bodies {
		mut conn := listener.accept() or { return i }
		conn.set_read_timeout(3 * time.second)
		mut buffer := []u8{len: 2048}
		conn.read(mut buffer) or { panic(err) }
		conn.write_string('HTTP/1.1 200 OK\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}') or { panic(err) }
		conn.close() or {}
	}
	return bodies.len
}

fn download(path string, bodies []string, options ...string) !string {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	listener.set_accept_timeout(3 * time.second)
	url := 'http://${listener.addr()!}/${path}'
	server := spawn serve_downloads(mut listener, bodies)
	result := cmdexec.run_in_merged_with_env(tool, ['-d', '0', ...options, url], root, {
		'VEXE': @VEXE
	})
	count := server.wait()
	assert result.exit_code == 0 && count == bodies.len, result.output
	return result.output
}

fn test_download_uses_the_url_path_for_the_filename() {
	download('app.zip?next=/a/b#fragment', ['data'], '-r', '1')!
	assert os.is_file(os.join_path(root, 'app.zip'))
	assert os.read_file(os.join_path(root, 'app.zip'))! == 'data'
	download('archive.zip#section/part', ['bytes'], '-r', '0')!
	assert os.read_file(os.join_path(root, 'archive.zip'))! == 'bytes'
}

fn test_download_runs_and_deletes_in_relative_folder() {
	out := download('hello.v', ["println('local fixture')\n"], '-t', 'out', '-R', '-D', '-r', '1')!
	assert out.contains('local fixture'), out
	assert !os.exists(os.join_path(root, 'out', 'hello.v'))
}

fn test_download_retries_follow_the_initial_attempt() {
	download('zero.txt', ['ok'], '-r', '0')!
	download('retry.txt', ['', 'ok'], '-r', '1')!
	assert os.read_file(os.join_path(root, 'retry.txt'))! == 'ok'
}

fn test_download_hashes_before_removing_the_file() {
	out := download('hash.v', ["println('hash fixture')\n"], '-R', '-D', '--sha256', '-r', '1')!
	assert out.all_before('Executing:').contains('SHA256:'), out
	assert !os.exists(os.join_path(root, 'hash.v'))
}

fn test_download_rejects_negative_retries() {
	res := cmdexec.run_in_merged_with_env(tool, ['--retries=-1', 'http://127.0.0.1:0/none'], root, {})
	assert res.exit_code == 1 && res.output.contains('--retries must be nonnegative'), res.output
}
