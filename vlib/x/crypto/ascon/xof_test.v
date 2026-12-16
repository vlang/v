// Copyright ©2025 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
module ascon

import arrays
import encoding.hex

// This test for Xof128 with 512-bits outputs
struct XofTest {
	count int
	msg   string
	md    string
}

fn test_xof128() ! {
	for item in xof128_test_data {
		msg := hex.decode(item.msg)!
		md := hex.decode(item.md)!
		out := xof128_64(msg)!
		assert out == md

		// With Xof128Digest opaque
		mut x := new_xof128(default_xof_size)
		md0 := x.sum(msg)
		assert md0 == md

		// test .read()
		x.reset()
		mut dst := []u8{len: 64}
		_ := x.write(msg)!
		nr := x.read(mut dst)!
		assert nr == 64
		assert dst == md

		// with chunked messages
		x.reset()
		chunks := arrays.chunk[u8](msg, 20)
		mut tot := 0
		for chunk in chunks {
			n := x.write(chunk)!
			tot += n
		}
		assert msg.len == tot

		chunked_md := x.sum([]u8{})
		assert chunked_md == md
	}
}

const xof128_test_data = [
	XofTest{
		count: 1
		msg:   ''
		md:    '473d5e6164f58b39dfd84aacdb8ae42ec2d91fed33388ee0d960d9b3993295c6ad77855a5d3b13fe6ad9e6098988373af7d0956d05a8f1665d2c67d1a3ad10ff'
	},
	XofTest{
		count: 2
		msg:   '00'
		md:    '51430e0438ecdf642b393630d977625f5f337656ba58ab1e960784ac32a16e0d446405551f5469384f8ea283cf12e64fa72c426bfebaea3aa1529e2c4ab23a2f'
	},
	XofTest{
		count: 3
		msg:   '0001'
		md:    'a05383077af971d3830bd37e7b981497a773d441db077c6494cc73125953846eb6427fba4cd308ff90a11385d51101341bf5379249217bfdace9cca1148cc966'
	},
	XofTest{
		count: 4
		msg:   '000102'
		md:    '9c96f31c3e7bdfdc5ef6ba836f760a0d6548d94dd0a512033022c9242e8ba916c30c3961d37d7dd7282e2191494d60dc5058588b276c60c90be2aaa7e7013d96'
	},
	XofTest{
		count: 5
		msg:   '00010203'
		md:    '21f7fd74588e244af45f9016b8db19b857ec5e6208978cfc1b4611ed91fb38f87e8f82a6409fb2b77acfbba8862aa22a7b0c98c1c01d5a4fdf64827b450fa1eb'
	},
	XofTest{
		count: 6
		msg:   '0001020304'
		md:    'd647cc91aafff06a486f00a33fdfe9222f08b94da3b17804da9aaae167b4285dd6395e2a61fded3cf73c99774aff7066f74f7698f4824ba538602087d7c267fa'
	},
	XofTest{
		count: 7
		msg:   '000102030405'
		md:    '4793fbe6aa7688e52cd3a97a2685c68b218e0ca8754307956509974ab107d8ba19070424d5dfd336c3fc1250a273b9146f9f26d7658b9e213c37aebbe74abc6e'
	},
	XofTest{
		count: 8
		msg:   '00010203040506'
		md:    '7ae562db37212a9acd2673ecfd5b4f1c5cb2e6f64ebf00aa7f6ef8dc82c448d5fe11cd91f4368c37690d79e5de0ca8ad419e1918ce8dab2d42363e9476638a7b'
	},
	XofTest{
		count: 9
		msg:   '0001020304050607'
		md:    '8d1886f5d3ec4af8d15b44bc62b74da6ea91bc28fb82f9c34079b5ed6e38b6c951803d7dfb3c5e512a0ef5e4060062a6fd067f9c73ef9bee527411bda67fc896'
	},
	XofTest{
		count: 10
		msg:   '000102030405060708'
		md:    'db3013bfbbd132dc1d3152fd955ed48f7cbb675e9ad2a2fecf92b74c957592e0c89959e81c16fd07ead9eeb8e40359c497aa20258b43d87ec69ad0bb0993fd38'
	},
	XofTest{
		count: 601
		msg:   '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f5051525354555657'
		md:    '8fbbce48a72faf257e06df9408d4b6e11d35a86dfc29c0f106cb86128a2fe94208dcc8df4a439978cdb77f53317cbe5507b7f33da590be10a424d4ef60b37036'
	},
	XofTest{
		count: 602
		msg:   '000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758595a5b5c5d5e5f606162636465666768696a6b6c6d6e6f707172737475767778797a7b7c7d7e7f808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9fa0a1a2a3a4a5a6a7a8a9aaabacadaeafb0b1b2b3b4b5b6b7b8b9babbbcbdbebfc0c1c2c3c4c5c6c7c8c9cacbcccdcecfd0d1d2d3d4d5d6d7d8d9dadbdcdddedfe0e1e2e3e4e5e6e7e8e9eaebecedeeeff0f1f2f3f4f5f6f7f8f9fafbfcfdfeff000102030405060708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363738393a3b3c3d3e3f404142434445464748494a4b4c4d4e4f505152535455565758'
		md:    'b4ca30047dc94ed770e45f4fa07b25a049d4a149a78227e25625cec2cbee7cfdd7d3cfb2635a38770e04009de348726364f648984ef47e9bc90c2a3c0526b227'
	},
]

fn test_xof128_read_advances() {
	msg := hex.decode('00')!
	md := hex.decode('51430e0438ecdf642b393630d977625f5f337656ba58ab1e960784ac32a16e0d446405551f5469384f8ea283cf12e64fa72c426bfebaea3aa1529e2c4ab23a2f')!
	mut x := new_xof128(64)
	x.write(msg)!
	// two consecutive reads must continue the stream, not restart it
	mut d1 := []u8{len: 32}
	mut d2 := []u8{len: 32}
	x.read(mut d1)!
	x.read(mut d2)!
	assert d1 == md[..32]
	assert d2 == md[32..]
	// reading the same stream in one go must give the same bytes
	mut whole := []u8{len: 64}
	x.reset()
	x.write(msg)!
	x.read(mut whole)!
	assert whole == md
}

fn test_xof128_read_in_eight_byte_blocks() {
	msg := hex.decode('00')!
	md := hex.decode('51430e0438ecdf642b393630d977625f5f337656ba58ab1e960784ac32a16e0d446405551f5469384f8ea283cf12e64fa72c426bfebaea3aa1529e2c4ab23a2f')!
	mut x := new_xof128(64)
	x.write(msg)!
	mut acc := []u8{}
	for _ in 0 .. 8 {
		mut c := []u8{len: 8}
		x.read(mut c)!
		acc << c
	}
	assert acc == md
}

fn test_xof128_read_partial_blocks() ! {
	for item in xof128_test_data {
		msg := hex.decode(item.msg)!
		md := hex.decode(item.md)!
		for size in [1, 3, 7, 8, 9] {
			mut x := new_xof128(64)
			x.write(msg)!
			mut empty := []u8{}
			assert x.read(mut empty)! == 0
			mut out := []u8{}
			for out.len < md.len {
				n := if md.len - out.len < size { md.len - out.len } else { size }
				mut part := []u8{len: n}
				assert x.read(mut part)! == n
				out << part
				assert x.read(mut empty)! == 0
			}
			assert out == md
			x.reset()
			x.write(msg)!
			mut whole := []u8{len: md.len}
			x.read(mut whole)!
			assert whole == md
		}
	}
}

fn test_xof_clone_preserves_partial_output_position() ! {
	msg := [u8(0)]
	md := xof128(msg, 64)!
	mut parent := new_xof128(64)
	parent.write(msg)!
	mut start := []u8{len: 3}
	parent.read(mut start)!
	mut child := parent.clone()
	mut part := []u8{len: 9}
	child.read(mut part)!
	assert part == md[3..12]
	parent.reset()
	parent.write([u8(0xff)])!
	mut rest := []u8{len: 52}
	child.read(mut rest)!
	assert rest == md[12..]
}

fn test_cxof_clone_preserves_partial_output_position() ! {
	msg := [u8(0)]
	cs := [u8(0x10), 0x11]
	md := cxof128(msg, 64, cs)!
	mut parent := new_cxof128(64, cs)!
	parent.write(msg)!
	mut start := []u8{len: 3}
	parent.read(mut start)!
	mut child := parent.clone()
	mut part := []u8{len: 9}
	child.read(mut part)!
	assert part == md[3..12]
	parent.reset()
	parent.write([u8(0xff)])!
	mut rest := []u8{len: 52}
	child.read(mut rest)!
	assert rest == md[12..]
}

struct CxofTest {
	count int
	msg   string
	z     string
	md    string
}

// Known Answer Tests (KAT) with 512-bits output for Ascon-CXOF128
fn test_cxof128() ! {
	for item in cxof128_test_data {
		msg := hex.decode(item.msg)!
		z := hex.decode(item.z)!
		md := hex.decode(item.md)!

		out := cxof128_64(msg, z)!
		assert md == out

		// With Xof128Digest opaque
		mut cx := new_cxof128(default_xof_size, z)!
		md0 := cx.sum(msg)
		assert md0 == md

		// test .read()
		cx.reset()
		mut dst := []u8{len: 64}
		_ := cx.write(msg)!
		nr := cx.read(mut dst)!
		assert nr == 64
		assert dst == md

		// with chunked messages
		cx.reset()
		chunks := arrays.chunk[u8](msg, 20)
		mut tot := 0
		for chunk in chunks {
			n := cx.write(chunk)!
			tot += n
		}
		assert msg.len == tot

		chunked_md := cx.sum([]u8{})
		assert chunked_md == md
	}
}

const cxof128_test_data = [
	CxofTest{
		count: 1
		msg:   ''
		z:     ''
		md:    '4f50159ef70bb3dad8807e034eaebd44c4fa2cbbc8cf1f05511ab66cdcc529905ca12083fc186ad899b270b1473dc5f7ec88d1052082dcdfe69fb75d269e7b74'
	},
	CxofTest{
		count: 2
		msg:   ''
		z:     '10'
		md:    '0c93a483e7d574d49fe52cce03ee646117977d57a8aa57704ab4daf44b501430ff6ac11a5d1fd6f2154b5c65728268270c8bb578508487b8965718ada6272fd6'
	},
	CxofTest{
		count: 3
		msg:   ''
		z:     '1011'
		md:    'd1106c7622e79fe955bd9d79e03b918e770fe0e0cddde28beb924b02c5fc936b33acca299c89eca5d71886cbbfa4d54a21c55fde2b679f5e2488063a1719dc32'
	},
	CxofTest{
		count: 4
		msg:   ''
		z:     '101112'
		md:    '6a53a6dbf1bec15a79ce1214ff76a4d6bb16f60cfa56bf2c218aec5e160372117d2a2e647b128624e9b1d2259faf083f2bedd0fc751a2e2ff268d0ee026b6449'
	},
	CxofTest{
		count: 5
		msg:   ''
		z:     '10111213'
		md:    'cc333dd5b4ea61abe4376d61058b16df5eda7056299865ed7d25f43ac5b8541574608bd95ab0a3c3b74abd4abf9e50e63be6efe1b836b58595d8c47705c4dffb'
	},
	CxofTest{
		count: 6
		msg:   ''
		z:     '1011121314'
		md:    '8ee69d28b1bf3eafacf1e169fd10b6b7b72a7e2aaf0625e8e7c00153833b7224ed8c8c127b9808352c5647f9e862958d6de9eb93c4a236d59ecd84665e7164d9'
	},
	CxofTest{
		count: 7
		msg:   ''
		z:     '101112131415'
		md:    '3681695c40d83f60b401ecfa14bc03780ad474438f74b823eec9f0d5a375c13488803d3b4b8c8d4acd03186039f905fa15c7860dd0e9d566f31cd9e5822a937c'
	},
	CxofTest{
		count: 8
		msg:   ''
		z:     '10111213141516'
		md:    '717a9ba3b3c00f4078572b2d3fb3f0a86d45f70bc4e1cd89cb7a952bfa64162383735534ecbe0a7e62e7592cf447404db0361d98c2237245688ead15c05ae59b'
	},
	CxofTest{
		count: 9
		msg:   ''
		z:     '1011121314151617'
		md:    '61324766441dd6c11e1736bad1d2185820885ed76fe2ce537775a6e855eeafd2a6651b5e862a44982765f8b4c7cbe9c8b354f569ead6abc62cc9b7cdd72e0cb3'
	},
	CxofTest{
		count: 10
		msg:   ''
		z:     '101112131415161718'
		md:    '32fde6b9d290f56fc74aac9368f32c69973e1bab35d96118db7181aae577687673c01a9e35327aded556987eed3441d4f42ec36b0c198498d9e7f357b948d560'
	},
	CxofTest{
		count: 11
		msg:   ''
		z:     '10111213141516171819'
		md:    '690fc893055910d7d1d38055cf5589bbbe6b82bf175847ab3e0fd9a578b044dcb42be2932067eaa563a09e634581f34c2b4cfb38e1b06841b45b7b34c746d6dd'
	},
	CxofTest{
		count: 12
		msg:   ''
		z:     '101112131415161718191a'
		md:    'ecdab5b15324f99a1709be26fc329d305bd475e5f39bc2b63788792166ad08fe720ccd14e0a4de7d83ede1c7744929dc509c73748d6661a3d3215995357d3f88'
	},
	CxofTest{
		count: 13
		msg:   ''
		z:     '101112131415161718191a1b'
		md:    'ec2ba3309cfa6d6d0b581374e7c020ad17c330ea2b76d48724a415dceca3859c11146c2f64e52e44d27b1c44fd27476990a2e959b9998827a527a7e69089895f'
	},
	CxofTest{
		count: 14
		msg:   ''
		z:     '101112131415161718191a1b1c'
		md:    '659a59bc7fdece2f1bafa9f1bfb4c262043f74da550f85c902c9c4302adfcf898fbcd74c92d67bded153137e0d32ccba88767354be99103dfeb59c686ca98dea'
	},
	CxofTest{
		count: 15
		msg:   ''
		z:     '101112131415161718191a1b1c1d'
		md:    '17756044b742028b508d797c2c75a0722dde763c59d3fe5f70435b82faca5a80fe9c5ec9f3c59072ae48f37a241281c25d2e903c9d9290128265f1fe92b80bed'
	},
]

fn test_cxof128_read_partial_blocks() ! {
	for item in cxof128_test_data {
		msg := hex.decode(item.msg)!
		cs := hex.decode(item.z)!
		md := hex.decode(item.md)!
		for size in [1, 3, 7, 8, 9] {
			mut x := new_cxof128(64, cs)!
			x.write(msg)!
			mut empty := []u8{}
			assert x.read(mut empty)! == 0
			mut out := []u8{}
			for out.len < md.len {
				n := if md.len - out.len < size { md.len - out.len } else { size }
				mut part := []u8{len: n}
				assert x.read(mut part)! == n
				out << part
				assert x.read(mut empty)! == 0
			}
			assert out == md
			x.reset()
			x.write(msg)!
			mut whole := []u8{len: md.len}
			x.read(mut whole)!
			assert whole == md
		}
	}
}
