// Helpers for vlib/builtin/gc_stop_signal_vgc_test.c.v.
#if defined(__linux__) && (defined(__GNUC__) || defined(__clang__) || defined(__TINYC__))
#include <signal.h>
static void vgc_test_ignore(int sig) { (void)sig; }
// The program handles both signals that vgc tries first before vgc_init runs.
__attribute__((constructor)) static void vgc_test_take_signals(void) {
	signal(SIGPWR, vgc_test_ignore);
	signal(SIGXCPU, vgc_test_ignore);
}
// vgc_test_stop_signal_from_top returns how far below SIGRTMAX the signal with vgc's handler is,
// or -1 when none of the real-time signals has it.
static int vgc_test_stop_signal_from_top(void) {
	for (int i = 0; SIGRTMAX - i >= SIGRTMIN; i++) {
		struct sigaction action;
		if (sigaction(SIGRTMAX - i, NULL, &action) == 0 && (action.sa_flags & SA_SIGINFO) != 0) return i;
	}
	return -1;
}
#else
static int vgc_test_stop_signal_from_top(void) { return 0; }
#endif
