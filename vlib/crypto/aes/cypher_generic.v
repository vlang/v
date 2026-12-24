// Copyright (c) 2019-2024 Alexander Medvednikov. All rights reserved.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
module aes

// new_cipher_generic creates and returns a new cipher for a key of a valid size.
// this is the generiv v version, no arch optimisations
fn new_cipher_generic(key []u8) &AesCipher {
	n := key.len + 28
	mut keys := &RoundKeys{
		enc: []u32{len: n}
		dec: []u32{len: n}
	}
	expand_key_generic(key, mut keys.enc, mut keys.dec)
	return &AesCipher{
		keys: keys
	}
}
