import os

fn test_process_ids_match_host() {
	$if windows {
		return
	}
	assert os.getpid() == int(C.getpid())
	assert os.getppid() == int(C.getppid())
	assert os.getuid() == int(C.getuid())
	assert os.geteuid() == int(C.geteuid())
}
