module bytes

import arena

const oom_input = 'a,b,c,d,e,f,g,h,i,j,k,l,m,n,o,p,q,r,s,t,u,v,w,x,y,z'.bytes()

fn assert_allocation_error(kind int, s []u8, sep []u8) {
	if kind == 0 {
		split_safe(s, sep) or {
			assert err.msg() == allocation_error_message
			return
		}
	} else if kind == 1 {
		split_n_safe(s, sep, 30) or {
			assert err.msg() == allocation_error_message
			return
		}
	} else if kind == 2 {
		split_after_safe(s, sep) or {
			assert err.msg() == allocation_error_message
			return
		}
	} else {
		split_after_n_safe(s, sep, 30) or {
			assert err.msg() == allocation_error_message
			return
		}
	}
	assert false, 'expected an allocation error'
}

fn run_allocation_error_case(kind int, s []u8, sep []u8) {
	mut owner := arena.new(chunk_size: 8192, limits: arena.ChunkLimits{ max_total_bytes: 8192 })
	owner.push()
	defer {
		owner.pop()
		owner.free()
	}
	// Exhaust nearly all of the budget up front, leaving enough for the panic
	// recovery record while leaving the split result unable to fit.
	unsafe { owner.allocator().calloc(7500) }
	assert_allocation_error(kind, s, sep)
}

fn test_split_safe_reports_allocation_failure() {
	sep := [u8(44)]
	for kind in 0 .. 4 {
		run_allocation_error_case(kind, oom_input, sep)
	}
}
