module ini

import os

fn test_parse_file_reads_and_parses() {
	path := os.join_path(os.vtmp_dir(), 'ini_parse_file_${os.getpid()}.ini')
	os.write_file(path, '[server]\nhost = example.com\nport: 8080\n')!
	defer {
		os.rm(path) or {}
	}
	f := parse_file(path)!
	assert f.get('server', 'host') or { '' } == 'example.com'
	assert f.get('server', 'port') or { '' } == '8080'
}
