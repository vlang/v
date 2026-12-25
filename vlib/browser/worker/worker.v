module worker

// WorkerKind selects how the browser loads a worker script.
pub enum WorkerKind {
	classic
	module
}

// worker_js_type returns the value expected by the browser Worker constructor.
pub fn worker_js_type(kind WorkerKind) string {
	return match kind {
		.classic { 'classic' }
		.module { 'module' }
	}
}
