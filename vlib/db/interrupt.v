module db

// InterruptDriver optionally aborts the statement running on a Driver's
// connection. Like TransactionDriver, it extends Driver without changing it, so
// drivers that cannot abort a running statement simply do not implement it.
//
// interrupt is called from another thread while exec, exec_one, or
// exec_param_many is blocked on the same connection. An implementation must be
// safe for that concurrent use, for example sqlite3_interrupt or PQcancel.
// It is best effort: the context-aware operations still wait for the running
// statement to return before releasing or discarding the connection.
pub interface InterruptDriver {
	Driver
mut:
	interrupt()
}

// InterruptResult is the single message an interruptible query worker sends.
struct InterruptResult {
	rows []DriverRow
	err  IError = none
}

fn interrupt_exec_worker(driver InterruptDriver, query string, result chan InterruptResult) {
	mut d := driver
	rows := d.exec(query) or {
		result <- InterruptResult{ err: err }
		return
	}
	result <- InterruptResult{ rows: rows }
}

fn interrupt_exec_one_worker(driver InterruptDriver, query string, result chan InterruptResult) {
	mut d := driver
	row := d.exec_one(query) or {
		result <- InterruptResult{ err: err }
		return
	}
	result <- InterruptResult{ rows: [row] }
}

fn interrupt_exec_param_many_worker(driver InterruptDriver, query string, params []string, result chan InterruptResult) {
	mut d := driver
	rows := d.exec_param_many(query, params) or {
		result <- InterruptResult{ err: err }
		return
	}
	result <- InterruptResult{ rows: rows }
}
