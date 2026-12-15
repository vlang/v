// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module coroutines

import time

$if is_coroutine ? {
	import goroutines
}

// sleep yields to the local coroutine scheduler, or sleeps the calling OS thread.
pub fn sleep(duration time.Duration) {
	$if is_coroutine ? {
		if goroutines.sleep_local(duration) {
			return
		}
	}
	time.sleep(duration)
}
