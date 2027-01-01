module slh_dsa

import crypto.rand
import crypto.sha256
import crypto.sha512
import crypto.subtle as stdsubtle

const adrs_wots_hash = u32(0)
const adrs_wots_pk = u32(1)
const adrs_tree = u32(2)
const adrs_fors_tree = u32(3)
const adrs_fors_roots = u32(4)
const adrs_wots_prf = u32(5)
const adrs_fors_prf = u32(6)

const pure_w = 16
const pure_lg_w = 4
const pure_len2 = 3
const max_wots_len = 67
const max_n_bytes = 32
const max_wots_bytes = max_wots_len * max_n_bytes // 2144
const max_fors_k = 35
const max_fors_roots_bytes = max_fors_k * max_n_bytes // 1120

struct PureParams {
	kind     Kind
	is_sha2  bool
	n        int
	len1     int
	len      int
	h        int
	d        int
	hp       int
	a        int
	k        int
	m        int
	sig_size int
}

fn pure_params(kind Kind) PureParams {
	return match kind {
		.sha2_128s {
			PureParams{kind, true, 16, 32, 35, 63, 7, 9, 12, 14, 30, 7856}
		}
		.sha2_128f {
			PureParams{kind, true, 16, 32, 35, 66, 22, 3, 6, 33, 34, 17088}
		}
		.sha2_192s {
			PureParams{kind, true, 24, 48, 51, 63, 7, 9, 14, 17, 39, 16224}
		}
		.sha2_192f {
			PureParams{kind, true, 24, 48, 51, 66, 22, 3, 8, 33, 42, 35664}
		}
		.sha2_256s {
			PureParams{kind, true, 32, 64, 67, 64, 8, 8, 14, 22, 47, 29792}
		}
		.sha2_256f {
			PureParams{kind, true, 32, 64, 67, 68, 17, 4, 9, 35, 49, 49856}
		}
		.shake_128s {
			PureParams{kind, false, 16, 32, 35, 63, 7, 9, 12, 14, 30, 7856}
		}
		.shake_128f {
			PureParams{kind, false, 16, 32, 35, 66, 22, 3, 6, 33, 34, 17088}
		}
		.shake_192s {
			PureParams{kind, false, 24, 48, 51, 63, 7, 9, 14, 17, 39, 16224}
		}
		.shake_192f {
			PureParams{kind, false, 24, 48, 51, 66, 22, 3, 8, 33, 42, 35664}
		}
		.shake_256s {
			PureParams{kind, false, 32, 64, 67, 64, 8, 8, 14, 22, 47, 29792}
		}
		.shake_256f {
			PureParams{kind, false, 32, 64, 67, 68, 17, 4, 9, 35, 49, 49856}
		}
	}
}

// PurePrivateKey holds a 100% Pure-V FIPS 205 SLH-DSA private key for any of the 12 parameter sets.
pub struct PurePrivateKey {
	kind Kind
mut:
	raw      []u8 // 4*n bytes: SK.seed || SK.prf || PK.seed || PK.root
	zeroized bool
}

// PurePublicKey holds a 100% Pure-V FIPS 205 SLH-DSA public key for any of the 12 parameter sets.
pub struct PurePublicKey {
	kind Kind
	raw  []u8 // 2*n bytes: PK.seed || PK.root
}

// is_pure_v_available reports whether Pure-V FIPS 205 SLH-DSA is available.
pub fn is_pure_v_available() bool {
	return true
}

// is_pure_v_supported returns true for all 12 standardized FIPS 205 parameter sets in Pure V.
pub fn (k Kind) is_pure_v_supported() bool {
	return true
}

// pure_generate creates a fresh Pure-V SLH-DSA keypair using `crypto.rand.bytes`.
pub fn pure_generate(kind Kind) !PurePrivateKey {
	p := pure_params(kind)
	mut seed := rand.bytes(3 * p.n)!
	defer {
		zeroize(mut seed)
	}
	return pure_from_seed(seed, kind)
}

// pure_from_seed deterministically derives a Pure-V SLH-DSA keypair from `3 * n` seed bytes.
// WARNING: Deterministic seed derivation is intended for NIST KATs and reproducible tests;
// production callers should use `pure_generate`.
pub fn pure_from_seed(seed []u8, kind Kind) !PurePrivateKey {
	p := pure_params(kind)
	if seed.len != 3 * p.n {
		return error('slhdsa: invalid seed length ${seed.len} for ${kind.name()}, expected ${3 * p.n}')
	}
	sk_seed := seed[0..p.n]
	sk_prf := seed[p.n..2 * p.n]
	pk_seed := seed[2 * p.n..3 * p.n]
	pk_root := slh_keygen_root(sk_seed, pk_seed, p)

	mut raw := []u8{cap: 4 * p.n}
	raw << sk_seed
	raw << sk_prf
	raw << pk_seed
	raw << pk_root
	return PurePrivateKey{
		kind: kind
		raw:  raw
	}
}

// pure_private_key_from_bytes decodes a `4 * n`-byte Pure-V SLH-DSA private key.
pub fn pure_private_key_from_bytes(raw []u8, kind Kind) !PurePrivateKey {
	p := pure_params(kind)
	if raw.len != 4 * p.n {
		return error('slhdsa: invalid private key length ${raw.len} for ${kind.name()}, expected ${4 * p.n}')
	}
	return PurePrivateKey{
		kind: kind
		raw:  raw.clone()
	}
}

// pure_public_key_from_bytes decodes a `2 * n`-byte Pure-V SLH-DSA public key.
pub fn pure_public_key_from_bytes(raw []u8, kind Kind) !PurePublicKey {
	p := pure_params(kind)
	if raw.len != 2 * p.n {
		return error('slhdsa: invalid public key length ${raw.len} for ${kind.name()}, expected ${2 * p.n}')
	}
	return PurePublicKey{
		kind: kind
		raw:  raw.clone()
	}
}

// kind returns the SLH-DSA parameter set for this Pure-V private key.
pub fn (sk &PurePrivateKey) kind() Kind {
	return sk.kind
}

// bytes returns a copy of the `4 * n`-byte private key (`SK.seed || SK.prf || PK.seed || PK.root`).
// Call `zeroize(mut b)` after serialization.
pub fn (sk &PurePrivateKey) bytes() ![]u8 {
	if sk.zeroized {
		return error('slhdsa: private key has been zeroized')
	}
	return sk.raw.clone()
}

// public_key extracts the `2 * n`-byte Pure-V verification key.
pub fn (sk &PurePrivateKey) public_key() !PurePublicKey {
	if sk.zeroized {
		return error('slhdsa: private key has been zeroized')
	}
	p := pure_params(sk.kind)
	return PurePublicKey{
		kind: sk.kind
		raw:  sk.raw[2 * p.n..4 * p.n].clone()
	}
}

// zeroize wipes the Pure-V private key material from memory.
pub fn (mut sk PurePrivateKey) zeroize() {
	if sk.zeroized {
		return
	}
	zeroize(mut sk.raw)
	sk.zeroized = true
}

// is_zeroized reports whether `zeroize` has been called on this Pure-V private key.
pub fn (sk &PurePrivateKey) is_zeroized() bool {
	return sk.zeroized
}

// sign creates a FIPS 205 pure SLH-DSA signature over `msg` in 100% Pure V.
pub fn (sk &PurePrivateKey) sign(msg []u8, opts SignerOpts) ![]u8 {
	if sk.zeroized {
		return error('slhdsa: private key has been zeroized')
	}
	validate_context(opts.context)!
	p := pure_params(sk.kind)
	m_prime := encode_pure_message(msg, opts.context)
	mut addrnd := if opts.deterministic {
		sk.raw[2 * p.n..3 * p.n].clone()
	} else {
		rand.bytes(p.n)!
	}
	defer {
		zeroize(mut addrnd)
	}
	return slh_sign_internal(m_prime, sk.raw, addrnd, p)
}

// verify checks a signature against `msg` using this Pure-V private key's public component.
pub fn (sk &PurePrivateKey) verify(sig []u8, msg []u8, opts SignerOpts) !bool {
	pk := sk.public_key()!
	return pk.verify(sig, msg, opts)
}

// kind returns the SLH-DSA parameter set for this Pure-V public key.
pub fn (pk &PurePublicKey) kind() Kind {
	return pk.kind
}

// bytes returns a copy of the `2 * n`-byte encoded public key (`PK.seed || PK.root`).
pub fn (pk &PurePublicKey) bytes() []u8 {
	return pk.raw.clone()
}

// equal compares two Pure-V public keys in constant time.
pub fn (pk &PurePublicKey) equal(other &PurePublicKey) bool {
	return pk.kind == other.kind && stdsubtle.constant_time_compare(pk.raw, other.raw) == 1
}

// verify verifies a FIPS 205 pure SLH-DSA signature against `msg` in 100% Pure V.
pub fn (pk &PurePublicKey) verify(sig []u8, msg []u8, opts SignerOpts) !bool {
	validate_context(opts.context)!
	p := pure_params(pk.kind)
	if sig.len != p.sig_size || pk.raw.len != 2 * p.n {
		return false
	}
	m_prime := encode_pure_message(msg, opts.context)
	return slh_verify_internal(m_prime, sig, pk.raw, p)
}

// FIPS 205 Algorithm 22 / 24 domain-separation prefix: 0x00 || |ctx| || ctx || M.
fn encode_pure_message(msg []u8, ctx string) []u8 {
	mut out := []u8{cap: 2 + ctx.len + msg.len}
	out << u8(0)
	out << u8(ctx.len)
	out << ctx.bytes()
	out << msg
	return out
}

// --- ADRS helpers (32 bytes, big-endian fields) ---

@[direct_array_access; inline]
fn adrs_copy(src &[32]u8, mut dst [32]u8) {
	for i in 0 .. 32 {
		dst[i] = src[i]
	}
}

@[direct_array_access; inline]
fn adrs_set_layer(mut adrs [32]u8, layer u32) {
	adrs[0] = u8(layer >> 24)
	adrs[1] = u8(layer >> 16)
	adrs[2] = u8(layer >> 8)
	adrs[3] = u8(layer)
}

@[direct_array_access; inline]
fn adrs_set_tree(mut adrs [32]u8, tree u64) {
	adrs[4] = 0
	adrs[5] = 0
	adrs[6] = 0
	adrs[7] = 0
	adrs[8] = u8(tree >> 56)
	adrs[9] = u8(tree >> 48)
	adrs[10] = u8(tree >> 40)
	adrs[11] = u8(tree >> 32)
	adrs[12] = u8(tree >> 24)
	adrs[13] = u8(tree >> 16)
	adrs[14] = u8(tree >> 8)
	adrs[15] = u8(tree)
}

@[direct_array_access; inline]
fn adrs_set_type_and_clear(mut adrs [32]u8, typ u32) {
	adrs[16] = u8(typ >> 24)
	adrs[17] = u8(typ >> 16)
	adrs[18] = u8(typ >> 8)
	adrs[19] = u8(typ)
	for i in 20 .. 32 {
		adrs[i] = 0
	}
}

@[direct_array_access; inline]
fn adrs_set_keypair(mut adrs [32]u8, kp u32) {
	adrs[20] = u8(kp >> 24)
	adrs[21] = u8(kp >> 16)
	adrs[22] = u8(kp >> 8)
	adrs[23] = u8(kp)
}

@[direct_array_access; inline]
fn adrs_get_keypair(adrs &[32]u8) u32 {
	return (u32(adrs[20]) << 24) | (u32(adrs[21]) << 16) | (u32(adrs[22]) << 8) | u32(adrs[23])
}

@[direct_array_access; inline]
fn adrs_set_chain_or_height(mut adrs [32]u8, val u32) {
	adrs[24] = u8(val >> 24)
	adrs[25] = u8(val >> 16)
	adrs[26] = u8(val >> 8)
	adrs[27] = u8(val)
}

@[direct_array_access; inline]
fn adrs_set_hash_or_index(mut adrs [32]u8, val u32) {
	adrs[28] = u8(val >> 24)
	adrs[29] = u8(val >> 16)
	adrs[30] = u8(val >> 8)
	adrs[31] = u8(val)
}

// FIPS 205 Section 11.2 22-byte compressed address ADRS_c.
@[direct_array_access; inline]
fn compress_adrs(adrs &[32]u8, mut out [22]u8) {
	out[0] = adrs[3]
	for i in 0 .. 8 {
		out[1 + i] = adrs[8 + i]
	}
	out[9] = adrs[19]
	for i in 0 .. 12 {
		out[10 + i] = adrs[20 + i]
	}
}

// --- Pre-absorbed Tweakable Hash Context (SHAKE-256 + SHA-256/SHA-512) ---

struct SlhCtx {
	p PureParams
mut:
	shake_pk_base Shake256State
	sha256_base   &sha256.Digest = unsafe { nil }
	sha256_work   &sha256.Digest = unsafe { nil }
	sha512_base   &sha512.Digest = unsafe { nil }
	sha512_work   &sha512.Digest = unsafe { nil }
	digest32      [32]u8
	digest64      [64]u8
	adrs_c        [22]u8
}

fn new_slh_ctx(pk_seed []u8, p PureParams) SlhCtx {
	mut ctx := SlhCtx{
		p: p
	}
	if !p.is_sha2 {
		ctx.shake_pk_base.absorb(pk_seed[..p.n])
		return ctx
	}
	mut pad64 := [64]u8{}
	for i in 0 .. p.n {
		pad64[i] = pk_seed[i]
	}
	mut d256 := sha256.new()
	d256.write(pad64[..]) or { panic(err) }
	ctx.sha256_base = d256
	ctx.sha256_work = sha256.new()

	if p.n > 16 {
		mut pad128 := [128]u8{}
		for i in 0 .. p.n {
			pad128[i] = pk_seed[i]
		}
		mut d512 := sha512.new()
		d512.write(pad128[..]) or { panic(err) }
		ctx.sha512_base = d512
		ctx.sha512_work = sha512.new()
	}
	return ctx
}

@[direct_array_access]
fn (mut ctx SlhCtx) prf(sk_seed []u8, adrs &[32]u8, mut out [32]u8) {
	n := ctx.p.n
	if !ctx.p.is_sha2 {
		mut s := ctx.shake_pk_base
		s.absorb(adrs[..])
		s.absorb(sk_seed[..n])
		s.finalize_and_squeeze(mut out[..n], n)
		return
	}
	compress_adrs(adrs, mut ctx.adrs_c)
	ctx.sha256_work.copy_from(ctx.sha256_base)
	ctx.sha256_work.write(ctx.adrs_c[..]) or { panic(err) }
	ctx.sha256_work.write(sk_seed[..n]) or { panic(err) }
	ctx.sha256_work.checksum_into(mut ctx.digest32[..])
	for i in 0 .. n {
		out[i] = ctx.digest32[i]
	}
}

@[direct_array_access]
fn (mut ctx SlhCtx) f(adrs &[32]u8, m1 []u8, mut out [32]u8) {
	n := ctx.p.n
	if !ctx.p.is_sha2 {
		mut s := ctx.shake_pk_base
		s.absorb(adrs[..])
		s.absorb(m1[..n])
		s.finalize_and_squeeze(mut out[..n], n)
		return
	}
	compress_adrs(adrs, mut ctx.adrs_c)
	ctx.sha256_work.copy_from(ctx.sha256_base)
	ctx.sha256_work.write(ctx.adrs_c[..]) or { panic(err) }
	ctx.sha256_work.write(m1[..n]) or { panic(err) }
	ctx.sha256_work.checksum_into(mut ctx.digest32[..])
	for i in 0 .. n {
		out[i] = ctx.digest32[i]
	}
}

@[direct_array_access]
fn (mut ctx SlhCtx) h(adrs &[32]u8, m_left []u8, m_right []u8, mut out [32]u8) {
	n := ctx.p.n
	if !ctx.p.is_sha2 {
		mut s := ctx.shake_pk_base
		s.absorb(adrs[..])
		s.absorb(m_left[..n])
		s.absorb(m_right[..n])
		s.finalize_and_squeeze(mut out[..n], n)
		return
	}
	compress_adrs(adrs, mut ctx.adrs_c)
	if n == 16 {
		ctx.sha256_work.copy_from(ctx.sha256_base)
		ctx.sha256_work.write(ctx.adrs_c[..]) or { panic(err) }
		ctx.sha256_work.write(m_left[..n]) or { panic(err) }
		ctx.sha256_work.write(m_right[..n]) or { panic(err) }
		ctx.sha256_work.checksum_into(mut ctx.digest32[..])
		for i in 0 .. n {
			out[i] = ctx.digest32[i]
		}
		return
	}
	ctx.sha512_work.copy_from(ctx.sha512_base)
	ctx.sha512_work.write(ctx.adrs_c[..]) or { panic(err) }
	ctx.sha512_work.write(m_left[..n]) or { panic(err) }
	ctx.sha512_work.write(m_right[..n]) or { panic(err) }
	ctx.sha512_work.checksum_into(mut ctx.digest64[..])
	for i in 0 .. n {
		out[i] = ctx.digest64[i]
	}
}

@[direct_array_access]
fn (mut ctx SlhCtx) t_flat(adrs &[32]u8, ml []u8, mut out [32]u8) {
	n := ctx.p.n
	if !ctx.p.is_sha2 {
		mut s := ctx.shake_pk_base
		s.absorb(adrs[..])
		s.absorb(ml)
		s.finalize_and_squeeze(mut out[..n], n)
		return
	}
	compress_adrs(adrs, mut ctx.adrs_c)
	if n == 16 {
		ctx.sha256_work.copy_from(ctx.sha256_base)
		ctx.sha256_work.write(ctx.adrs_c[..]) or { panic(err) }
		ctx.sha256_work.write(ml) or { panic(err) }
		ctx.sha256_work.checksum_into(mut ctx.digest32[..])
		for i in 0 .. n {
			out[i] = ctx.digest32[i]
		}
		return
	}
	ctx.sha512_work.copy_from(ctx.sha512_base)
	ctx.sha512_work.write(ctx.adrs_c[..]) or { panic(err) }
	ctx.sha512_work.write(ml) or { panic(err) }
	ctx.sha512_work.checksum_into(mut ctx.digest64[..])
	for i in 0 .. n {
		out[i] = ctx.digest64[i]
	}
}

@[direct_array_access]
fn slh_prf_msg(sk_prf []u8, opt_rand []u8, msg []u8, p PureParams) []u8 {
	mut out := []u8{len: p.n}
	if !p.is_sha2 {
		mut s := Shake256State{}
		s.absorb(sk_prf[..p.n])
		s.absorb(opt_rand[..p.n])
		s.absorb(msg)
		s.finalize_and_squeeze(mut out, p.n)
		return out
	}
	if p.n == 16 {
		mut ipad := [64]u8{init: 0x36}
		mut opad := [64]u8{init: 0x5c}
		for i in 0 .. p.n {
			ipad[i] ^= sk_prf[i]
			opad[i] ^= sk_prf[i]
		}
		mut d := sha256.new()
		d.write(ipad[..]) or { panic(err) }
		d.write(opt_rand[..p.n]) or { panic(err) }
		d.write(msg) or { panic(err) }
		mut inner := [32]u8{}
		d.checksum_into(mut inner[..])
		d.reset()
		d.write(opad[..]) or { panic(err) }
		d.write(inner[..]) or { panic(err) }
		mut mac := [32]u8{}
		d.checksum_into(mut mac[..])
		for i in 0 .. p.n {
			out[i] = mac[i]
		}
		zeroize_fixed32(mut inner)
		zeroize_fixed32(mut mac)
		zeroize_fixed64(mut ipad)
		zeroize_fixed64(mut opad)
		return out
	}
	mut ipad := [128]u8{init: 0x36}
	mut opad := [128]u8{init: 0x5c}
	for i in 0 .. p.n {
		ipad[i] ^= sk_prf[i]
		opad[i] ^= sk_prf[i]
	}
	mut d := sha512.new()
	d.write(ipad[..]) or { panic(err) }
	d.write(opt_rand[..p.n]) or { panic(err) }
	d.write(msg) or { panic(err) }
	mut inner := [64]u8{}
	d.checksum_into(mut inner[..])
	d.reset()
	d.write(opad[..]) or { panic(err) }
	d.write(inner[..]) or { panic(err) }
	mut mac := [64]u8{}
	d.checksum_into(mut mac[..])
	for i in 0 .. p.n {
		out[i] = mac[i]
	}
	zeroize_fixed64(mut inner)
	zeroize_fixed64(mut mac)
	unsafe {
		wipe_bytes(&ipad[0], 128)
		wipe_bytes(&opad[0], 128)
	}
	return out
}

@[direct_array_access]
fn mgf1_sha256(seed []u8, out_len int) []u8 {
	mut out := []u8{len: out_len}
	mut d := sha256.new()
	mut blk := [32]u8{}
	mut ctr_buf := [4]u8{}
	mut off := 0
	mut ctr := u32(0)
	for off < out_len {
		ctr_buf[0] = u8(ctr >> 24)
		ctr_buf[1] = u8(ctr >> 16)
		ctr_buf[2] = u8(ctr >> 8)
		ctr_buf[3] = u8(ctr)
		d.reset()
		d.write(seed) or { panic(err) }
		d.write(ctr_buf[..]) or { panic(err) }
		d.checksum_into(mut blk[..])
		take := if out_len - off < 32 { out_len - off } else { 32 }
		for i in 0 .. take {
			out[off + i] = blk[i]
		}
		off += take
		ctr++
	}
	return out
}

@[direct_array_access]
fn mgf1_sha512(seed []u8, out_len int) []u8 {
	mut out := []u8{len: out_len}
	mut d := sha512.new()
	mut blk := [64]u8{}
	mut ctr_buf := [4]u8{}
	mut off := 0
	mut ctr := u32(0)
	for off < out_len {
		ctr_buf[0] = u8(ctr >> 24)
		ctr_buf[1] = u8(ctr >> 16)
		ctr_buf[2] = u8(ctr >> 8)
		ctr_buf[3] = u8(ctr)
		d.reset()
		d.write(seed) or { panic(err) }
		d.write(ctr_buf[..]) or { panic(err) }
		d.checksum_into(mut blk[..])
		take := if out_len - off < 64 { out_len - off } else { 64 }
		for i in 0 .. take {
			out[off + i] = blk[i]
		}
		off += take
		ctr++
	}
	return out
}

@[direct_array_access]
fn slh_h_msg(r []u8, pk_seed []u8, pk_root []u8, msg []u8, p PureParams) []u8 {
	if !p.is_sha2 {
		mut out := []u8{len: p.m}
		mut s := Shake256State{}
		s.absorb(r[..p.n])
		s.absorb(pk_seed[..p.n])
		s.absorb(pk_root[..p.n])
		s.absorb(msg)
		s.finalize_and_squeeze(mut out, p.m)
		return out
	}
	if p.n == 16 {
		mut d := sha256.new()
		d.write(r[..p.n]) or { panic(err) }
		d.write(pk_seed[..p.n]) or { panic(err) }
		d.write(pk_root[..p.n]) or { panic(err) }
		d.write(msg) or { panic(err) }
		mut digest := [32]u8{}
		d.checksum_into(mut digest[..])
		mut mgf_seed := []u8{cap: 2 * p.n + 32}
		mgf_seed << r[..p.n]
		mgf_seed << pk_seed[..p.n]
		mgf_seed << digest[..]
		return mgf1_sha256(mgf_seed, p.m)
	}
	mut d := sha512.new()
	d.write(r[..p.n]) or { panic(err) }
	d.write(pk_seed[..p.n]) or { panic(err) }
	d.write(pk_root[..p.n]) or { panic(err) }
	d.write(msg) or { panic(err) }
	mut digest := [64]u8{}
	d.checksum_into(mut digest[..])
	mut mgf_seed := []u8{cap: 2 * p.n + 64}
	mgf_seed << r[..p.n]
	mgf_seed << pk_seed[..p.n]
	mgf_seed << digest[..]
	return mgf1_sha512(mgf_seed, p.m)
}

// --- FIPS 205 Algorithms 4-8: base_2b & WOTS+ (zero-alloc stack buffers) ---

@[direct_array_access]
fn base_2b_into(x []u8, b int, out_len int, mut out []u32) {
	mut in_idx := 0
	mut bits := 0
	mut total := u32(0)
	mask := (u32(1) << u32(b)) - 1
	for i in 0 .. out_len {
		for bits < b {
			total = (total << 8) + u32(x[in_idx])
			in_idx++
			bits += 8
		}
		bits -= b
		out[i] = (total >> u32(bits)) & mask
	}
}

@[direct_array_access]
fn chain_into(mut ctx SlhCtx, x []u8, i_start u32, steps u32, adrs_in &[32]u8, mut out [32]u8) {
	n := ctx.p.n
	for k in 0 .. n {
		out[k] = x[k]
	}
	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)
	mut next := [32]u8{}
	for j := i_start; j < i_start + steps; j++ {
		adrs_set_hash_or_index(mut adrs, j)
		ctx.f(&adrs, out[..n], mut next)
		for k in 0 .. n {
			out[k] = next[k]
		}
	}
}

@[direct_array_access]
fn wots_message_with_checksum(msg []u8, p PureParams, mut digits [67]u32) {
	base_2b_into(msg[..p.n], pure_lg_w, p.len1, mut digits[..p.len1])
	mut csum := u32(0)
	for i in 0 .. p.len1 {
		csum += u32(pure_w - 1) - digits[i]
	}
	// len2 * lg_w = 12 for all n in {16, 24, 32}; shift = 8 - (12 mod 8) = 4.
	csum <<= 4
	csum_bytes := [u8(csum >> 8), u8(csum)]
	base_2b_into(csum_bytes, pure_lg_w, pure_len2, mut digits[p.len1..p.len])
}

@[direct_array_access]
fn wots_pk_gen_into(mut ctx SlhCtx, sk_seed []u8, adrs_in &[32]u8, mut out [32]u8) {
	n := ctx.p.n
	wlen := ctx.p.len
	kp := adrs_get_keypair(adrs_in)

	mut sk_adrs := [32]u8{}
	adrs_copy(adrs_in, mut sk_adrs)
	adrs_set_type_and_clear(mut sk_adrs, adrs_wots_prf)
	adrs_set_keypair(mut sk_adrs, kp)

	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)

	mut tmp := [max_wots_bytes]u8{}
	mut sk_i := [32]u8{}
	mut pk_i := [32]u8{}
	for i in 0 .. wlen {
		adrs_set_chain_or_height(mut sk_adrs, u32(i))
		ctx.prf(sk_seed, &sk_adrs, mut sk_i)
		adrs_set_chain_or_height(mut adrs, u32(i))
		chain_into(mut ctx, sk_i[..n], 0, u32(pure_w - 1), &adrs, mut pk_i)
		off := i * n
		for k in 0 .. n {
			tmp[off + k] = pk_i[k]
		}
	}
	zeroize_fixed32(mut sk_i)

	mut pk_adrs := [32]u8{}
	adrs_copy(adrs_in, mut pk_adrs)
	adrs_set_type_and_clear(mut pk_adrs, adrs_wots_pk)
	adrs_set_keypair(mut pk_adrs, kp)
	ctx.t_flat(&pk_adrs, tmp[..wlen * n], mut out)
}

// Computes WOTS+ signature directly into `sig_out[sig_off..]` AND finishes the remaining
// chain steps to produce the WOTS+ public key in `pk_out` in a single pass.
@[direct_array_access]
fn wots_sign_and_pk(mut ctx SlhCtx, msg []u8, sk_seed []u8, adrs_in &[32]u8, mut sig_out []u8, sig_off int, mut pk_out [32]u8) {
	n := ctx.p.n
	wlen := ctx.p.len
	mut digits := [max_wots_len]u32{}
	wots_message_with_checksum(msg, ctx.p, mut digits)

	kp := adrs_get_keypair(adrs_in)
	mut sk_adrs := [32]u8{}
	adrs_copy(adrs_in, mut sk_adrs)
	adrs_set_type_and_clear(mut sk_adrs, adrs_wots_prf)
	adrs_set_keypair(mut sk_adrs, kp)

	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)

	mut tmp := [max_wots_bytes]u8{}
	mut sk_i := [32]u8{}
	mut chain_buf := [32]u8{}
	mut pk_i := [32]u8{}
	for i in 0 .. wlen {
		adrs_set_chain_or_height(mut sk_adrs, u32(i))
		ctx.prf(sk_seed, &sk_adrs, mut sk_i)
		adrs_set_chain_or_height(mut adrs, u32(i))
		d_i := digits[i]
		chain_into(mut ctx, sk_i[..n], 0, d_i, &adrs, mut chain_buf)
		off := i * n
		for k in 0 .. n {
			sig_out[sig_off + off + k] = chain_buf[k]
		}
		rem := u32(pure_w - 1) - d_i
		chain_into(mut ctx, chain_buf[..n], d_i, rem, &adrs, mut pk_i)
		for k in 0 .. n {
			tmp[off + k] = pk_i[k]
		}
	}
	zeroize_fixed32(mut sk_i)

	mut pk_adrs := [32]u8{}
	adrs_copy(adrs_in, mut pk_adrs)
	adrs_set_type_and_clear(mut pk_adrs, adrs_wots_pk)
	adrs_set_keypair(mut pk_adrs, kp)
	ctx.t_flat(&pk_adrs, tmp[..wlen * n], mut pk_out)
}

@[direct_array_access]
fn wots_pk_from_sig_into(mut ctx SlhCtx, sig []u8, msg []u8, adrs_in &[32]u8, mut out [32]u8) {
	n := ctx.p.n
	wlen := ctx.p.len
	mut digits := [max_wots_len]u32{}
	wots_message_with_checksum(msg, ctx.p, mut digits)

	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)

	mut tmp := [max_wots_bytes]u8{}
	mut pk_i := [32]u8{}
	for i in 0 .. wlen {
		adrs_set_chain_or_height(mut adrs, u32(i))
		off := i * n
		chain_into(mut ctx, sig[off..off + n], digits[i], u32(pure_w - 1) - digits[i],
			&adrs, mut pk_i)
		for k in 0 .. n {
			tmp[off + k] = pk_i[k]
		}
	}
	mut pk_adrs := [32]u8{}
	kp := adrs_get_keypair(adrs_in)
	adrs_copy(adrs_in, mut pk_adrs)
	adrs_set_type_and_clear(mut pk_adrs, adrs_wots_pk)
	adrs_set_keypair(mut pk_adrs, kp)
	ctx.t_flat(&pk_adrs, tmp[..wlen * n], mut out)
}

// --- FIPS 205 Algorithms 9-13: Iterative TreeHash XMSS & Hypertree ---

// Iterative TreeHash over 2^hp leaves: computes root without recursion or heap allocations.
@[direct_array_access]
fn xmss_treehash_root(mut ctx SlhCtx, sk_seed []u8, adrs_in &[32]u8, mut root_out [32]u8) {
	n := ctx.p.n
	hp := ctx.p.hp
	leaves := u32(1) << u32(hp)

	mut stack := [10][32]u8{}
	mut heights := [10]int{}
	mut sp := 0

	mut leaf_adrs := [32]u8{}
	mut tree_adrs := [32]u8{}
	adrs_copy(adrs_in, mut leaf_adrs)
	adrs_copy(adrs_in, mut tree_adrs)
	adrs_set_type_and_clear(mut leaf_adrs, adrs_wots_hash)
	adrs_set_type_and_clear(mut tree_adrs, adrs_tree)

	mut node := [32]u8{}
	mut merged := [32]u8{}
	for i in u32(0) .. leaves {
		adrs_set_keypair(mut leaf_adrs, i)
		wots_pk_gen_into(mut ctx, sk_seed, &leaf_adrs, mut node)

		mut z := 0
		for sp > 0 && heights[sp - 1] == z {
			sp--
			z++
			adrs_set_chain_or_height(mut tree_adrs, u32(z))
			adrs_set_hash_or_index(mut tree_adrs, i >> u32(z))
			ctx.h(&tree_adrs, stack[sp][..n], node[..n], mut merged)
			for k in 0 .. n {
				node[k] = merged[k]
			}
		}
		for k in 0 .. n {
			stack[sp][k] = node[k]
		}
		heights[sp] = z
		sp++
	}
	for k in 0 .. n {
		root_out[k] = stack[0][k]
	}
}

// Iterative TreeHash XMSS signing: writes WOTS+ signature and auth path directly into `sig_out[sig_off..]`
// AND returns the XMSS root in `root_out` in a single bottom-up pass.
@[direct_array_access]
fn xmss_sign_and_root(mut ctx SlhCtx, msg []u8, sk_seed []u8, idx u32, adrs_in &[32]u8, mut sig_out []u8, sig_off int, mut root_out [32]u8) {
	n := ctx.p.n
	hp := ctx.p.hp
	wots_bytes := ctx.p.len * n
	leaves := u32(1) << u32(hp)

	mut stack := [10][32]u8{}
	mut heights := [10]int{}
	mut sp := 0

	mut leaf_adrs := [32]u8{}
	mut tree_adrs := [32]u8{}
	adrs_copy(adrs_in, mut leaf_adrs)
	adrs_copy(adrs_in, mut tree_adrs)
	adrs_set_type_and_clear(mut leaf_adrs, adrs_wots_hash)
	adrs_set_type_and_clear(mut tree_adrs, adrs_tree)

	mut node := [32]u8{}
	mut merged := [32]u8{}
	for i in u32(0) .. leaves {
		adrs_set_keypair(mut leaf_adrs, i)
		if i == idx {
			wots_sign_and_pk(mut ctx, msg, sk_seed, &leaf_adrs, mut sig_out, sig_off, mut
				node)
		} else {
			wots_pk_gen_into(mut ctx, sk_seed, &leaf_adrs, mut node)
		}

		if i == (idx ^ u32(1)) {
			auth_off := sig_off + wots_bytes
			for k in 0 .. n {
				sig_out[auth_off + k] = node[k]
			}
		}

		mut z := 0
		for sp > 0 && heights[sp - 1] == z {
			sp--
			z++
			node_idx := i >> u32(z)
			adrs_set_chain_or_height(mut tree_adrs, u32(z))
			adrs_set_hash_or_index(mut tree_adrs, node_idx)
			ctx.h(&tree_adrs, stack[sp][..n], node[..n], mut merged)
			for k in 0 .. n {
				node[k] = merged[k]
			}
			if z < hp && node_idx == ((idx >> u32(z)) ^ u32(1)) {
				auth_off := sig_off + wots_bytes + z * n
				for k in 0 .. n {
					sig_out[auth_off + k] = node[k]
				}
			}
		}
		for k in 0 .. n {
			stack[sp][k] = node[k]
		}
		heights[sp] = z
		sp++
	}
	for k in 0 .. n {
		root_out[k] = stack[0][k]
	}
}

@[direct_array_access]
fn xmss_pk_from_sig_into(mut ctx SlhCtx, idx u32, sig_xmss []u8, msg []u8, adrs_in &[32]u8, mut out [32]u8) {
	n := ctx.p.n
	hp := ctx.p.hp
	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)
	adrs_set_type_and_clear(mut adrs, adrs_wots_hash)
	adrs_set_keypair(mut adrs, idx)
	sig_len_wots := ctx.p.len * n
	wots_pk_from_sig_into(mut ctx, sig_xmss[..sig_len_wots], msg, &adrs, mut out)

	adrs_set_type_and_clear(mut adrs, adrs_tree)
	mut next := [32]u8{}
	for j in 0 .. hp {
		adrs_set_chain_or_height(mut adrs, u32(j + 1))
		auth_j := sig_xmss[sig_len_wots + j * n..sig_len_wots + (j + 1) * n]
		if ((idx >> u32(j)) & 1) == 0 {
			adrs_set_hash_or_index(mut adrs, idx >> u32(j + 1))
			ctx.h(&adrs, out[..n], auth_j, mut next)
		} else {
			adrs_set_hash_or_index(mut adrs, (idx - 1) >> u32(j + 1))
			ctx.h(&adrs, auth_j, out[..n], mut next)
		}
		for k in 0 .. n {
			out[k] = next[k]
		}
	}
}

@[direct_array_access]
fn ht_sign_into(mut ctx SlhCtx, msg []u8, sk_seed []u8, idx_tree_in u64, idx_leaf_in u32, mut sig_out []u8, ht_off int) {
	p := ctx.p
	n := p.n
	xmss_len := (p.len + p.hp) * n

	mut adrs := [32]u8{}
	adrs_set_tree(mut adrs, idx_tree_in)

	mut root := [32]u8{}
	xmss_sign_and_root(mut ctx, msg, sk_seed, idx_leaf_in, &adrs, mut sig_out, ht_off, mut
		root)

	mut idx_tree := idx_tree_in
	leaf_mask := u64((u64(1) << u64(p.hp)) - 1)
	mut next_root := [32]u8{}
	for j in 1 .. p.d {
		idx_leaf := u32(idx_tree & leaf_mask)
		idx_tree >>= u64(p.hp)
		adrs_set_layer(mut adrs, u32(j))
		adrs_set_tree(mut adrs, idx_tree)
		xmss_sign_and_root(mut ctx, root[..n], sk_seed, idx_leaf, &adrs, mut sig_out,
			ht_off + j * xmss_len, mut next_root)
		for k in 0 .. n {
			root[k] = next_root[k]
		}
	}
}

@[direct_array_access]
fn ht_verify(mut ctx SlhCtx, msg []u8, sig_ht []u8, idx_tree_in u64, idx_leaf_in u32, pk_root []u8) bool {
	p := ctx.p
	n := p.n
	xmss_len := (p.len + p.hp) * n
	if sig_ht.len != p.d * xmss_len {
		return false
	}
	mut adrs := [32]u8{}
	adrs_set_tree(mut adrs, idx_tree_in)
	mut node := [32]u8{}
	xmss_pk_from_sig_into(mut ctx, idx_leaf_in, sig_ht[0..xmss_len], msg, &adrs, mut
		node)

	mut idx_tree := idx_tree_in
	leaf_mask := u64((u64(1) << u64(p.hp)) - 1)
	mut next_node := [32]u8{}
	for j in 1 .. p.d {
		idx_leaf := u32(idx_tree & leaf_mask)
		idx_tree >>= u64(p.hp)
		adrs_set_layer(mut adrs, u32(j))
		adrs_set_tree(mut adrs, idx_tree)
		sig_j := sig_ht[j * xmss_len..(j + 1) * xmss_len]
		xmss_pk_from_sig_into(mut ctx, idx_leaf, sig_j, node[..n], &adrs, mut next_node)
		for k in 0 .. n {
			node[k] = next_node[k]
		}
	}
	return stdsubtle.constant_time_compare(node[..n], pk_root[..n]) == 1
}

// --- FIPS 205 Algorithms 14-17: Iterative TreeHash FORS ---

@[direct_array_access]
fn fors_sk_gen_into(mut ctx SlhCtx, sk_seed []u8, adrs_in &[32]u8, idx u32, mut out [32]u8) {
	mut sk_adrs := [32]u8{}
	kp := adrs_get_keypair(adrs_in)
	adrs_copy(adrs_in, mut sk_adrs)
	adrs_set_type_and_clear(mut sk_adrs, adrs_fors_prf)
	adrs_set_keypair(mut sk_adrs, kp)
	adrs_set_hash_or_index(mut sk_adrs, idx)
	ctx.prf(sk_seed, &sk_adrs, mut out)
}

// Iterative TreeHash FORS signing: writes FORS secret values and auth paths directly into
// `sig_out[fors_off..]` AND returns `pk_fors` in `pk_out` in a single pass.
@[direct_array_access]
fn fors_sign_and_pk(mut ctx SlhCtx, md []u8, sk_seed []u8, adrs_in &[32]u8, mut sig_out []u8, fors_off int, mut pk_out [32]u8) {
	p := ctx.p
	n := p.n
	mut indices := [max_fors_k]u32{}
	base_2b_into(md, p.a, p.k, mut indices[..p.k])

	t := u32(1) << u32(p.a)
	stride := (1 + p.a) * n
	mut roots := [max_fors_roots_bytes]u8{}
	mut stack := [15][32]u8{}
	mut heights := [15]int{}

	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)

	mut sk := [32]u8{}
	mut node := [32]u8{}
	mut merged := [32]u8{}
	for i in 0 .. p.k {
		tree_off := fors_off + i * stride
		target := indices[i]
		mut sp := 0
		for local_idx in u32(0) .. t {
			global_idx := u32(i) * t + local_idx
			fors_sk_gen_into(mut ctx, sk_seed, adrs_in, global_idx, mut sk)
			if local_idx == target {
				for k in 0 .. n {
					sig_out[tree_off + k] = sk[k]
				}
			}
			adrs_set_chain_or_height(mut adrs, 0)
			adrs_set_hash_or_index(mut adrs, global_idx)
			ctx.f(&adrs, sk[..n], mut node)

			if local_idx == (target ^ u32(1)) {
				auth_off := tree_off + n
				for k in 0 .. n {
					sig_out[auth_off + k] = node[k]
				}
			}

			mut z := 0
			for sp > 0 && heights[sp - 1] == z {
				sp--
				z++
				local_node_idx := local_idx >> u32(z)
				global_node_idx := u32(i) * (t >> u32(z)) + local_node_idx
				adrs_set_chain_or_height(mut adrs, u32(z))
				adrs_set_hash_or_index(mut adrs, global_node_idx)
				ctx.h(&adrs, stack[sp][..n], node[..n], mut merged)
				for k in 0 .. n {
					node[k] = merged[k]
				}
				if z < p.a && local_node_idx == ((target >> u32(z)) ^ u32(1)) {
					auth_off := tree_off + (1 + z) * n
					for k in 0 .. n {
						sig_out[auth_off + k] = node[k]
					}
				}
			}
			for k in 0 .. n {
				stack[sp][k] = node[k]
			}
			heights[sp] = z
			sp++
		}
		root_off := i * n
		for k in 0 .. n {
			roots[root_off + k] = stack[0][k]
		}
	}
	zeroize_fixed32(mut sk)

	mut pk_adrs := [32]u8{}
	kp := adrs_get_keypair(adrs_in)
	adrs_copy(adrs_in, mut pk_adrs)
	adrs_set_type_and_clear(mut pk_adrs, adrs_fors_roots)
	adrs_set_keypair(mut pk_adrs, kp)
	ctx.t_flat(&pk_adrs, roots[..p.k * n], mut pk_out)
}

@[direct_array_access]
fn fors_pk_from_sig_into(mut ctx SlhCtx, sig_fors []u8, md []u8, adrs_in &[32]u8, mut out [32]u8) {
	p := ctx.p
	n := p.n
	mut indices := [max_fors_k]u32{}
	base_2b_into(md, p.a, p.k, mut indices[..p.k])

	mut adrs := [32]u8{}
	adrs_copy(adrs_in, mut adrs)
	t := u32(1) << u32(p.a)
	stride := (1 + p.a) * n
	mut roots := [max_fors_roots_bytes]u8{}

	mut node := [32]u8{}
	mut next := [32]u8{}
	for i in 0 .. p.k {
		off := i * stride
		sk := sig_fors[off..off + n]
		adrs_set_chain_or_height(mut adrs, 0)
		adrs_set_hash_or_index(mut adrs, u32(i) * t + indices[i])
		ctx.f(&adrs, sk, mut node)

		for j in 0 .. p.a {
			auth_j := sig_fors[off + (1 + j) * n..off + (2 + j) * n]
			adrs_set_chain_or_height(mut adrs, u32(j + 1))
			val := u32(i) * (u32(1) << u32(p.a - j - 1)) + (indices[i] >> u32(j + 1))
			adrs_set_hash_or_index(mut adrs, val)
			if ((indices[i] >> u32(j)) & 1) == 0 {
				ctx.h(&adrs, node[..n], auth_j, mut next)
			} else {
				ctx.h(&adrs, auth_j, node[..n], mut next)
			}
			for k in 0 .. n {
				node[k] = next[k]
			}
		}
		root_off := i * n
		for k in 0 .. n {
			roots[root_off + k] = node[k]
		}
	}
	mut pk_adrs := [32]u8{}
	kp := adrs_get_keypair(adrs_in)
	adrs_copy(adrs_in, mut pk_adrs)
	adrs_set_type_and_clear(mut pk_adrs, adrs_fors_roots)
	adrs_set_keypair(mut pk_adrs, kp)
	ctx.t_flat(&pk_adrs, roots[..p.k * n], mut out)
}

// --- FIPS 205 Algorithms 18-20: KeyGen / Sign / Verify internals ---

fn slh_keygen_root(sk_seed []u8, pk_seed []u8, p PureParams) []u8 {
	mut ctx := new_slh_ctx(pk_seed, p)
	mut adrs := [32]u8{}
	adrs_set_layer(mut adrs, u32(p.d - 1))
	mut root := [32]u8{}
	xmss_treehash_root(mut ctx, sk_seed, &adrs, mut root)
	return root[..p.n].clone()
}

fn bytes_to_u64(b []u8) u64 {
	mut v := u64(0)
	for x in b {
		v = (v << 8) | u64(x)
	}
	return v
}

fn split_digest(digest []u8, p PureParams) ([]u8, u64, u32) {
	ka_bytes := (p.k * p.a + 7) / 8
	tree_bytes := (p.h - p.hp + 7) / 8
	leaf_bytes := (p.hp + 7) / 8

	md := digest[0..ka_bytes]
	tree_raw := digest[ka_bytes..ka_bytes + tree_bytes]
	leaf_raw := digest[ka_bytes + tree_bytes..ka_bytes + tree_bytes + leaf_bytes]

	tree_bits := p.h - p.hp
	tree_mask := if tree_bits >= 64 { max_u64 } else { (u64(1) << u64(tree_bits)) - 1 }
	idx_tree := bytes_to_u64(tree_raw) & tree_mask
	idx_leaf := u32(bytes_to_u64(leaf_raw) & ((u64(1) << u64(p.hp)) - 1))
	return md, idx_tree, idx_leaf
}

@[direct_array_access]
fn slh_sign_internal(m_prime []u8, sk []u8, addrnd []u8, p PureParams) []u8 {
	n := p.n
	sk_seed := sk[0..n]
	sk_prf := sk[n..2 * n]
	pk_seed := sk[2 * n..3 * n]
	pk_root := sk[3 * n..4 * n]

	r := slh_prf_msg(sk_prf, addrnd, m_prime, p)
	digest := slh_h_msg(r, pk_seed, pk_root, m_prime, p)
	md, idx_tree, idx_leaf := split_digest(digest, p)

	mut ctx := new_slh_ctx(pk_seed, p)
	mut adrs := [32]u8{}
	adrs_set_tree(mut adrs, idx_tree)
	adrs_set_type_and_clear(mut adrs, adrs_fors_tree)
	adrs_set_keypair(mut adrs, idx_leaf)

	mut sig := []u8{len: p.sig_size}
	for i in 0 .. n {
		sig[i] = r[i]
	}

	mut pk_fors := [32]u8{}
	fors_sign_and_pk(mut ctx, md, sk_seed, &adrs, mut sig, n, mut pk_fors)
	fors_len := p.k * (1 + p.a) * n
	ht_sign_into(mut ctx, pk_fors[..n], sk_seed, idx_tree, idx_leaf, mut sig, n + fors_len)
	return sig
}

@[direct_array_access]
fn slh_verify_internal(m_prime []u8, sig []u8, pk []u8, p PureParams) bool {
	n := p.n
	if sig.len != p.sig_size || pk.len != 2 * n {
		return false
	}
	pk_seed := pk[0..n]
	pk_root := pk[n..2 * n]

	r := sig[0..n]
	fors_len := p.k * (1 + p.a) * n
	sig_fors := sig[n..n + fors_len]
	sig_ht := sig[n + fors_len..]

	digest := slh_h_msg(r, pk_seed, pk_root, m_prime, p)
	md, idx_tree, idx_leaf := split_digest(digest, p)

	mut ctx := new_slh_ctx(pk_seed, p)
	mut adrs := [32]u8{}
	adrs_set_tree(mut adrs, idx_tree)
	adrs_set_type_and_clear(mut adrs, adrs_fors_tree)
	adrs_set_keypair(mut adrs, idx_leaf)

	mut pk_fors := [32]u8{}
	fors_pk_from_sig_into(mut ctx, sig_fors, md, &adrs, mut pk_fors)
	return ht_verify(mut ctx, pk_fors[..n], sig_ht, idx_tree, idx_leaf, pk_root)
}
