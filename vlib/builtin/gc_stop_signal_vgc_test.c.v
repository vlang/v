// vtest vflags: -gc vgc
// vtest build: !race?
// Which signal vgc stops threads with, when the program handles the ones it tries first.
module builtin

#include "@VEXEROOT/vlib/builtin/testdata/vgc_stop_signal.h"

fn C.vgc_test_stop_signal_from_top() int

fn test_vgc_takes_the_highest_free_real_time_signal() {
	$if vgc ? {
		// On Linux a constructor took SIGPWR and SIGXCPU; elsewhere the helper returns 0.
		assert C.vgc_test_stop_signal_from_top() == 0
	}
}

fn C.vgc_test_no_free_stop_signal() int

fn test_vgc_leaves_owned_signals_alone() {
	$if vgc ? {
		assert C.vgc_test_no_free_stop_signal() == 1
	}
}
