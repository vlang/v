/* Test oracle: fails fork with EAGAIN, and records signals without sending them,
 * so a regression cannot signal the runner's own processes. */
#include <errno.h>
#include <fcntl.h>
#include <sys/types.h>

static int fail_fork = 1;
static int kill_calls = 0;
static int last_kill_pid = 0;
static int last_kill_signal = 0;

void process_wrap_set_fail_fork(int fail) {
	fail_fork = fail;
}
int process_wrap_kill_calls(void) {
	return kill_calls;
}
int process_wrap_last_kill_pid(void) {
	return last_kill_pid;
}
int process_wrap_last_kill_signal(void) {
	return last_kill_signal;
}
int process_wrap_open_fds(void) {
	int count = 0;
	for (int fd = 0; fd < 256; ++fd) {
		if (fcntl(fd, F_GETFD) >= 0) {
			++count;
		}
	}
	return count;
}

pid_t __real_fork(void);
pid_t __wrap_fork(void) {
	if (fail_fork) {
		errno = EAGAIN;
		return -1;
	}
	return __real_fork();
}

int __real_kill(pid_t pid, int sig);
int __wrap_kill(pid_t pid, int sig) {
	++kill_calls;
	last_kill_pid = (int)pid;
	last_kill_signal = sig;
	return 0;
}
