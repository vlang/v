// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module coroutines

import time

// sleep suspends the current coroutine, or sleeps the calling OS thread when
// running outside the coroutine scheduler.
pub fn sleep(duration time.Duration) {
	$if is_coroutine ? {
		if photon_active() {
			photon_sleep_ms(i32(duration.milliseconds()))
			return
		}
	}
	time.sleep(duration)
}
