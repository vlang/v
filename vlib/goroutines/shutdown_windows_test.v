// vtest build: windows
// Copyright (c) 2026 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
// Shutdown coverage for the goroutines module. This file is separate because
// shutdown() stops the scheduler for the whole test process.
module goroutines

fn test_shutdown_stops_the_scheduler() {
	assert !gsched.stopped
	shutdown()
	assert gsched.stopped
}
