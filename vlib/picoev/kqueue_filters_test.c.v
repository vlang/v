// vtest build: macos || freebsd || openbsd
module picoev

fn test_kqueue_registers_each_filter_separately() {
	$if macos || freebsd || openbsd {
		mut pv := &Picoev{
			loop: &LoopType{ changed_fds: -1 }
		}
		pv.init()
		assert pv.update_events(3, picoev_add | picoev_readwrite) == 0
		assert pv.apply_pending_changes(false) == 2
		assert pv.loop.changelist[0].filter == C.EVFILT_READ
		assert pv.loop.changelist[1].filter == C.EVFILT_WRITE
		assert pv.update_events(3, picoev_read) == 0
		assert pv.apply_pending_changes(false) == 1
		assert pv.loop.changelist[0].filter == C.EVFILT_WRITE
		assert pv.loop.changelist[0].flags == C.EV_DISABLE
	}
}
