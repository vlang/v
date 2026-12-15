import aerr
import loop

fn on_tick(ud voidptr, l &loop.Loop, r ?loop.ErrorKind) loop.CallbackAction {
	if _ := r {
		return .disarm
	}
	return if l.inner.n == 41 { .rearm } else { .disarm }
}

fn test_closure_capturing_callback_with_optional_enum_of_shared_name() {
	mut l := loop.Loop{
		inner: loop.InnerLoop{
			n: 41
		}
	}
	t := loop.Timer{}
	assert t.run(mut l, unsafe { nil }, none, on_tick) == .rearm
	assert t.run(mut l, unsafe { nil }, loop.ErrorKind.closed, on_tick) == .disarm
	assert aerr.kind(true) or { aerr.ErrorKind.unknown } == .cannot_open
}
