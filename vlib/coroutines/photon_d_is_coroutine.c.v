// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module coroutines

import dl
import os
import sync.stdatomic

$if macos {
	fn C.pthread_self() voidptr
} $else {
	fn C.pthread_self() uint
}

type PhotonStart = fn (voidptr) voidptr

type PhotonCreate = fn (PhotonStart, voidptr)

type PhotonInit = fn () i32

type PhotonSetLogOutput = fn ()

type PhotonSleep = fn (i32)

__global (
	photon_owner    u64
	photon_create   PhotonCreate
	photon_sleep_ms PhotonSleep
)

// Called by the generated thread wrapper before touching its signal stack.
@[export: '__v_photon_active'; markused]
fn photon_active() bool {
	return stdatomic.load_u64(&photon_owner) == u64(C.pthread_self())
}

@[export: '__v_photon_try_spawn'; markused]
fn photon_try_spawn(start PhotonStart, arg voidptr) bool {
	if !photon_active() {
		return false
	}
	photon_create(start, arg)
	return true
}

// A program can start coroutines without explicitly importing this module.
@[markused]
fn init() {
	path := os.getenv_opt('V_PHOTON_LIBRARY') or {
		os.join_path(@VEXEROOT, 'thirdparty', 'photon', 'photonwrapper.so')
	}
	handle := dl.open_opt(path, dl.rtld_now | dl.rtld_local) or {
		panic('could not load Photon from ${path}: ${err}; see vlib/coroutines/README.md')
	}
	create := dl.sym_opt(handle, 'photon_thread_create') or { panic(err) }
	sleep := dl.sym_opt(handle, 'photon_sleep_ms') or { panic(err) }
	set_log := dl.sym_opt(handle, 'photon_set_log_output_null') or { panic(err) }
	init_default := dl.sym_opt(handle, 'photon_init_default') or { panic(err) }
	// The wrapper exports these C ABI functions under the names above.
	unsafe {
		PhotonSetLogOutput(set_log)()
		if PhotonInit(init_default)() < 0 {
			panic('could not initialize Photon')
		}
		photon_create = PhotonCreate(create)
		photon_sleep_ms = PhotonSleep(sleep)
	}
	stdatomic.store_u64(&photon_owner, u64(C.pthread_self()))
}
