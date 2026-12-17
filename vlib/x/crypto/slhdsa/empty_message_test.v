// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
// vtest build: has_modern_openssl?
module slhdsa

import crypto.sha256
import encoding.hex

// FIPS 205 allows messages of any length, including the empty byte string.
// An empty message is encoded as M' = 00 00 when the context is empty, and
// must be signed and verified just like any other message.
fn test_sign_and_verify_empty_message() ! {
	// SLH-DSA-SHA2-128f private key, NIST ACVP tgId 1 / tcId 2.
	priv := hex.decode('96933BBFBAA46828BD4CF83A8CD2419D7863D69CF3EAFC91E47B33CED9985459C58383F7579C26AFA6FE3E607DA0D047BEAE389D9E2F9FF17A69F4E0D7F4D829')!
	mut pv := PrivateKey.new(kind: .sha2_128f, flag: 2, priv: priv)!

	sig := pv.sign([]u8{}, deterministic: 1)!
	assert sig.len == 17088
	assert sha256.sum(sig).hex() == 'c8cd576439c1d6151cf1015c63d15aaf3eb67bc55e9ca602a1c88c6abef9186d'

	mut pb := pv.public_key()!
	assert pb.verify(sig, []u8{}, deterministic: 1)!

	pv.free()
	pb.free()
}
