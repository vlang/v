// Copyright (c) 2025 blackshirt.
// Use of this source code is governed by an MIT license
// that can be found in the LICENSE file.
//
module chacha20poly1305

import encoding.hex
import os
import rand
import x.crypto.chacha20
import x.crypto.poly1305

// Example and Test Vector for AEAD_CHACHA20_POLY1305
// https://datatracker.ietf.org/doc/html/rfc8439#section-2.8.2
fn test_encrypt_example_test() ! {
	plaintext :=
		"Ladies and Gentlemen of the class of '99: If I could offer you only one tip for the future, sunscreen would be it.".bytes()
	aad := hex.decode('50515253c0c1c2c3c4c5c6c7')!
	key := hex.decode('808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f')!

	iv := '4041424344454647'
	fixed := '07000000'
	nonce := hex.decode(fixed + iv)!

	exp_onetime_key :=
		hex.decode('7bac2b252db447af09b67a55a4e955840ae1d6731075d9eb2a9375783ed553ff')!

	ncsize := nonce.len
	mut c := new(key, ncsize)!
	mut cs := chacha20.new_cipher(key, nonce)!

	// and then performing Chacha20 block function
	mut polykey := []u8{len: key_size}
	cs.xor_key_stream(mut polykey, polykey)

	assert polykey == exp_onetime_key

	exp_ciphertext :=
		hex.decode('d31a8d34648e60db7b86afbc53ef7ec2a4aded51296e08fea9e2b5a736ee62d63dbea45e8ca9671282fafb69da92728b1a71de0a9e060b2905d6a5b67ecd3b3692ddbd7f2d778b8c9803aee328091b58fab324e4fad675945585808b4831d7bc3ff4def08e4b7a9de576d26586cec64b6116')!
	expected_tag := hex.decode('1ae10b594f09e26a7e902ecbd0600691')!

	cipherout := c.encrypt(plaintext, nonce, aad)!
	// cipherout is concatenation of ciphertext and overhead (tag) bytes
	ciphertext := cipherout[0..cipherout.len - tag_size]
	mac := cipherout[cipherout.len - tag_size..]

	assert ciphertext == exp_ciphertext
	assert mac == expected_tag
}

// A.5.  ChaCha20-Poly1305 AEAD Decryption test
fn test_aead_decrypt_vector_test_51() ! {
	key := hex.decode('1c9240a5eb55d38af333888604f6b5f0473917c1402b80099dca5cbc207075c0')!
	aad := hex.decode('f33388860000000000004e91')!
	nonce := hex.decode('000000000102030405060708')!
	ciphertext :=
		hex.decode('64a0861575861af460f062c79be643bd5e805cfd345cf389f108670ac76c8cb24c6cfc18755d43eea09ee94e382d26b0bdb7b73c321b0100d4f03b7f355894cf332f830e710b97ce98c8a84abd0b948114ad176e008d33bd60f982b1ff37c8559797a06ef4f0ef61c186324e2b3506383606907b6a7c02b0f9f6157b53c867e4b9166c767b804d46a59b5216cde7a4e99040c5a40433225ee282a1b0a06c523eaf4534d7f83fa1155b0047718cbc546a0d072b04b3564eea1b422273f548271a0bb2316053fa76991955ebd63159434ecebb4e466dae5a1073a6727627097a1049e617d91d361094fa68f0ff77987130305beaba2eda04df997b714d6c6f2c29a6ad5cb4022b02709b')!
	// Received Tag
	expected_tag := hex.decode('eead9d67890cbb22392336fea1851f38')!
	// Ciphertext msg is concatenation of ciphertext and tag
	mut ciphertext_msg := []u8{cap: ciphertext.len + expected_tag.len}
	ciphertext_msg << ciphertext
	ciphertext_msg << expected_tag

	ncsize := nonce.len
	mut c := new(key, ncsize)!
	mut cs := chacha20.new_cipher(key, nonce)!

	// and then performing Chacha20 block function
	mut polykey := []u8{len: key_size}
	cs.xor_key_stream(mut polykey, polykey)

	expected_otk := hex.decode('bdf04aa95ce4de8995b14bb6a18fecaf26478f50c054f563dbc0a21e261572aa')!
	assert polykey == expected_otk

	constructed_msg :=
		hex.decode('f33388860000000000004e910000000064a0861575861af460f062c79be643bd5e805cfd345cf389f108670ac76c8cb24c6cfc18755d43eea09ee94e382d26b0bdb7b73c321b0100d4f03b7f355894cf332f830e710b97ce98c8a84abd0b948114ad176e008d33bd60f982b1ff37c8559797a06ef4f0ef61c186324e2b3506383606907b6a7c02b0f9f6157b53c867e4b9166c767b804d46a59b5216cde7a4e99040c5a40433225ee282a1b0a06c523eaf4534d7f83fa1155b0047718cbc546a0d072b04b3564eea1b422273f548271a0bb2316053fa76991955ebd63159434ecebb4e466dae5a1073a6727627097a1049e617d91d361094fa68f0ff77987130305beaba2eda04df997b714d6c6f2c29a6ad5cb4022b02709b000000000000000c000000000000000901000000000000')!

	mut mac := []u8{len: tag_size}
	poly1305.create_tag(mut mac, constructed_msg, polykey)!
	assert mac == expected_tag

	expected_plaintext :=
		hex.decode('496e7465726e65742d4472616674732061726520647261667420646f63756d656e74732076616c696420666f722061206d6178696d756d206f6620736978206d6f6e74687320616e64206d617920626520757064617465642c207265706c616365642c206f72206f62736f6c65746564206279206f7468657220646f63756d656e747320617420616e792074696d652e20497420697320696e617070726f70726961746520746f2075736520496e7465726e65742d447261667473206173207265666572656e6365206d6174657269616c206f7220746f2063697465207468656d206f74686572207468616e206173202fe2809c776f726b20696e2070726f67726573732e2fe2809d')!
	plaintext := c.decrypt(ciphertext_msg, nonce, aad)!
	assert plaintext == expected_plaintext
}

fn test_decrypt_and_verify_tag() ! {
	for i, c in aead_cases {
		key := hex.decode(c.key)!
		aad := hex.decode(c.aad)!
		nonce := hex.decode(c.nonce)!
		msg := hex.decode(c.msg)!

		ncsize := nonce.len
		mut co := new(key, ncsize)!
		ciphertext := co.encrypt(msg, nonce, aad)!

		text0 := ciphertext[0..ciphertext.len - co.overhead()]
		mac0 := ciphertext[ciphertext.len - co.overhead()..]
		assert text0.hex() == c.out
		assert mac0.hex() == c.mac

		plaintext := co.decrypt(ciphertext, nonce, aad)!

		assert plaintext == msg
	}
}

struct AeadCase {
	key   string
	aad   string
	nonce string
	msg   string
	out   string
	mac   string
}

// from libressl vector test at https://fossies.org/linux/libressl/tests/aeadtests.txt
const aead_cases = [
	AeadCase{
		key:   '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f'
		aad:   '50515253c0c1c2c3c4c5c6c7'
		nonce: '404142434445464748494a4b4c4d4e4f5051525354555657'
		msg:   '4c616469657320616e642047656e746c656d656e206f662074686520636c617373206f66202739393a204966204920636f756c64206f6666657220796f75206f6e6c79206f6e652074697020666f7220746865206675747572652c2073756e73637265656e20776f756c642062652069742e'
		out:   'bd6d179d3e83d43b9576579493c0e939572a1700252bfaccbed2902c21396cbb731c7f1b0b4aa6440bf3a82f4eda7e39ae64c6708c54c216cb96b72e1213b4522f8c9ba40db5d945b11b69b982c1bb9e3f3fac2bc369488f76b2383565d3fff921f9664c97637da9768812f615c68b13b52e'
		mac:   'c0875924c1c7987947deafd8780acf49'
	},
	AeadCase{
		key:   '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f'
		aad:   'c0c1c2c3c4c5c6c7d0d1d2d3d4d5d6d72e202500000000090000004529000029'
		nonce: 'a0a1a2a31011121314151617'
		msg:   '0000000c000040010000000a00'
		out:   '610394701f8d017f7c12924889'
		mac:   '6b71bfe25236efd7cdc67066906315b2'
	},
	AeadCase{
		// Test vector from RFC7539 2.8.2
		// AEAD: chacha20-poly1305
		key:   '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f'
		nonce: '070000004041424344454647'
		msg:   '4c616469657320616e642047656e746c656d656e206f662074686520636c617373206f66202739393a204966204920636f756c64206f6666657220796f75206f6e6c79206f6e652074697020666f7220746865206675747572652c2073756e73637265656e20776f756c642062652069742e'
		aad:   '50515253c0c1c2c3c4c5c6c7'
		out:   'd31a8d34648e60db7b86afbc53ef7ec2a4aded51296e08fea9e2b5a736ee62d63dbea45e8ca9671282fafb69da92728b1a71de0a9e060b2905d6a5b67ecd3b3692ddbd7f2d778b8c9803aee328091b58fab324e4fad675945585808b4831d7bc3ff4def08e4b7a9de576d26586cec64b6116'
		mac:   '1ae10b594f09e26a7e902ecbd0600691'
	},
	AeadCase{
		//# Test vector from RFC7539 Appendix A.5
		// AEAD: chacha20-poly1305
		key:   '1c9240a5eb55d38af333888604f6b5f0473917c1402b80099dca5cbc207075c0'
		nonce: '000000000102030405060708'
		msg:   '496e7465726e65742d4472616674732061726520647261667420646f63756d656e74732076616c696420666f722061206d6178696d756d206f6620736978206d6f6e74687320616e64206d617920626520757064617465642c207265706c616365642c206f72206f62736f6c65746564206279206f7468657220646f63756d656e747320617420616e792074696d652e20497420697320696e617070726f70726961746520746f2075736520496e7465726e65742d447261667473206173207265666572656e6365206d6174657269616c206f7220746f2063697465207468656d206f74686572207468616e206173202fe2809c776f726b20696e2070726f67726573732e2fe2809d'
		aad:   'f33388860000000000004e91'
		out:   '64a0861575861af460f062c79be643bd5e805cfd345cf389f108670ac76c8cb24c6cfc18755d43eea09ee94e382d26b0bdb7b73c321b0100d4f03b7f355894cf332f830e710b97ce98c8a84abd0b948114ad176e008d33bd60f982b1ff37c8559797a06ef4f0ef61c186324e2b3506383606907b6a7c02b0f9f6157b53c867e4b9166c767b804d46a59b5216cde7a4e99040c5a40433225ee282a1b0a06c523eaf4534d7f83fa1155b0047718cbc546a0d072b04b3564eea1b422273f548271a0bb2316053fa76991955ebd63159434ecebb4e466dae5a1073a6727627097a1049e617d91d361094fa68f0ff77987130305beaba2eda04df997b714d6c6f2c29a6ad5cb4022b02709b'
		mac:   'eead9d67890cbb22392336fea1851f38'
	},
	AeadCase{
		//# Test vector from RFC7634 Appendix A
		// AEAD: chacha20-poly1305
		key:   '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f'
		nonce: 'a0a1a2a31011121314151617'
		msg:   '45000054a6f200004001e778c6336405c000020508005b7a3a080000553bec100007362708090a0b0c0d0e0f101112131415161718191a1b1c1d1e1f202122232425262728292a2b2c2d2e2f303132333435363701020204'
		aad:   '0102030400000005'
		out:   '24039428b97f417e3c13753a4f05087b67c352e6a7fab1b982d466ef407ae5c614ee8099d52844eb61aa95dfab4c02f72aa71e7c4c4f64c9befe2facc638e8f3cbec163fac469b502773f6fb94e664da9165b82829f641e0'
		mac:   '76aaa8266b7fb0f7b11b369907e1ad43'
	},
]

struct ChapolyTest {
	plaintext string
	aad       string
	key       string
	nonce     string
	out       string
}

// this test data come from golang vector tests of the same module
fn test_cha20poly1305_vector_data() ! {
	for i, t in chapoly_testcases {
		plaintext := hex.decode(t.plaintext)!
		aad := hex.decode(t.aad)!
		key := hex.decode(t.key)!
		nonce := hex.decode(t.nonce)!

		ncsize := nonce.len
		mut co := new(key, ncsize)!

		ciphertext := co.encrypt(plaintext, nonce, aad)!
		assert ciphertext.len == plaintext.len + co.overhead()
		assert ciphertext.hex() == t.out
		message := co.decrypt(ciphertext, nonce, aad)!

		assert message == plaintext
	}
}

const chapoly_testcases = [
	ChapolyTest{'', '', '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f', '070000004041424344454647', 'a0784d7a4716f3feb4f64e7f4b39bf04'},
	ChapolyTest{'4c616469657320616e642047656e746c656d656e206f662074686520636c617373206f66202739393a204966204920636f756c64206f6666657220796f75206f6e6c79206f6e652074697020666f7220746865206675747572652c2073756e73637265656e20776f756c642062652069742e', '50515253c0c1c2c3c4c5c6c7', '808182838485868788898a8b8c8d8e8f909192939495969798999a9b9c9d9e9f', '404142434445464748494a4b4c4d4e4f5051525354555657', 'bd6d179d3e83d43b9576579493c0e939572a1700252bfaccbed2902c21396cbb731c7f1b0b4aa6440bf3a82f4eda7e39ae64c6708c54c216cb96b72e1213b4522f8c9ba40db5d945b11b69b982c1bb9e3f3fac2bc369488f76b2383565d3fff921f9664c97637da9768812f615c68b13b52ec0875924c1c7987947deafd8780acf49'},
	ChapolyTest{'1400000cebccee3bf561b292340fec60', '00000000000000001603030010', 'a5117e70953568bf750862df9e6f92af81677c3a188e847917a4a915bda7792e', '129039b5572e8a7a8131f76a', '2b487a2941bc07f3cc76d1a531662588ee7c2598e59778c24d5b27559a80d163'},
	ChapolyTest{'0000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000000', '00000000000000000000000000', 'a5117e70953568bf750862df9e6f92af81677c3a188e847917a4a915bda7792e', '129039b5572e8a7a8131f76a', '3f487a25aa70e9c8391763370569c9e83b7650dd1921c8b78869f241f25d2096c910b180930c5b8747fd90959fe8ca2dcadb4fa50fa1439f916b2301e1cc0810d6725775d3ab86721700f96e22709b0a7a8bef32627dd929b2dd3ba15772b669062bb558bc92e6c241a1d60d9f0035e80c335f854815fe1138ab8af653eab3e122135feeec7dfaba1cc24af82a2b7acccdd824899a7e03cc29c25be8a4f56a66673845b93bae1556f09dafc89a0d22af207718e2a6bb022e9d917597295992ea3b750cc0e7a7c3d33b23c5a8aeab45f5bb542f6c9e6c1747ae5a344aff483ba38577ad534b33b3abc7d284776ea33ed488c2a2475648a4fcda561745ea7787ed60f2368deb27c75adce6ff9b6cc6de1f5e72a741e2d59f64751b3ae482d714e0c90e83c671ff98ed611823afb39e6e5019a6ba548a2a72e829c7b7b4a101ac9deb90a25d3e0c50d22e1fc26c7c02296fa13c6d9c14767f68aaf46450a8d0fd5feb60d9d73c6e68623425b4984a79d619dd6bf896459aa77a681ec9c1a97f645e121f47779b051f8948a817f84d1f55da170d5bbbaf2f64e18b97ed3fd822db2819f523314f1e5ac72e8f69bbe6c87c22daddb0e1ac6790f8534071de2f258064b99789bfb165b065b8fe96f9127cd7dca9f7cb0368420f1e802faa3ca23792f2a5b93773dd405e71c320b211b54f7a26626b03c060e1ab87f32ac588abfa056ce090bd7c69913a700c80f325bfe824fa'},
	ChapolyTest{'0967de57eefe1aaa999b9b746d88a1a248000d8734e0e938c6aa87', 'e4f0a3a4f90a8250f8806aa319053e8d73c62f150e2f239563037e9cc92823ad18c65111d0d462c954cc6c6ed2aafb45702a5a7e597d13bd8091594ab97cf7d1', 'f2db28620582e05f00f31c808475ca3df1c20e340bf14828352499466d79295f', '4349e2131d44dc711148dfe3', 'bd06cc144fdc0d8b735fa4452eabbf78fd4ad2966ea41a84f68da40ca2da439777bc2ba6c4ec2de0d003eb'},
	ChapolyTest{'135a28170fe89066da7bcff3a9ccc1b27dfe942a6f47b23835ef746aaea63dc10066d90f4e697528e5451b8e11dd408fdbd4b94a1c6c82515bf7bc099df9cb9d5fa4acad0d22d5f267f18078cec107a995c1f3b12d7603886dbf910ab85ca7180053c50e759b00dc8c81555a425c03d71df6894a6c8cd2d94b64e303c08a1bc1dee1cf537ccf300850856292e1656aff5bf349c87f1ca1ca8085cd400fe901edcad04146a0714ef0f6b083d715edd670e020385f3cda29bc5ff6fc6edffe5ca9ce9def6e0e3d5f04ede2db02cfb2', '73afd2ab0e0e8537cae42dc6530dc4afb6934ca6', 'a5117e70953568bf750862df9e6f92af81677c3a188e847917a4a915bda7792e', '129039b5572e8a7a8131f76a', '2c125232a59879aee36cacc4aca5085a4688c4f776667a8fbd86862b5cfb1d57c976688fdd652eafa2b88b1b8e358aa2110ff6ef13cdc1ceca9c9f087c35c38d89d6fbd8de89538070f17916ecb19ca3ef4a1c834f0bdaa1df62aaabef2e117106787056c909e61ecd208357dd5c363f11c5d6cf24992cc873cf69f59360a820fcf290bd90b2cab24c47286acb4e1033962b6d41e562a206a94796a8ab1c6b8bade804ff9bdf5ba6062d2c1f8fe0f4dfc05720bd9a612b92c26789f9f6a7ce43f5e8e3aee99a9cd7d6c11eaa611983c36935b0dda57d898a60a0ab7c4b54'},
	// some XChaCha20-Poly1305 vectors
	ChapolyTest{'000000000000000000000000000000', '', '0000000000000000000000000000000000000000000000000000000000000000', '000000000000000000000000000000000000000000000000', '789e9689e5208d7fd9e1f3c5b5341fb2f7033812ac9ebd3745e2c99c7bbfeb'},
	ChapolyTest{'02dc819b71875e49f5e1e5a768141cfd3f14307ae61a34d81decd9a3367c00c7', '', 'b7bbfe61b8041658ddc95d5cbdc01bbe7626d24f3a043b70ddee87541234cff7', 'e293239d4c0a07840c5f83cb515be7fd59c333933027e99c', '7a51f271bd2e547943c7be3316c05519a5d16803712289aa2369950b1504dd8267222e47b13280077ecada7b8795d535'},
	ChapolyTest{'7afc5f3f24155002e17dc176a8f1f3a097ff5a991b02ff4640f70b90db0c15c328b696d6998ea7988edfe3b960e47824e4ae002fbe589be57896a9b7bf5578599c6ba0153c7c', 'd499bb9758debe59a93783c61974b7', '4ea8fab44a07f7ffc0329b2c2f8f994efdb6d505aec32113ae324def5d929ba1', '404d5086271c58bf27b0352a205d21ce4367d7b6a7628961', '26d2b46ad58b6988e2dcf1d09ba8ab6f532dc7e0847cdbc0ed00284225c02bbdb278ee8381ebd127a06926107d1b731cfb1521b267168926492e8f77219ad922257a5be2c5e52e6183ca4dfd0ad3912d7bd1ec968065'},
	ChapolyTest{'', '', '48d8bd02c2e9947eae58327114d35e055407b5519c8019535efcb4fc875b5e2b', 'cc0a587a475caba06f8dbc09afec1462af081fe1908c2cba', 'fc3322d0a9d6fac3eb4a9e09b00b361e'},
	ChapolyTest{'e0862731e5', '', '6579e7ee96151131a1fcd06fe0d52802c0021f214960ecceec14b2b8591f62cd', 'e2230748649bc22e2b71e46a7814ecabe3a7005e949bd491', 'e991efb85d8b1cfa3f92cb72b8d3c882e88f4529d9'},
	ChapolyTest{'00c7dd8f440af1530b44', '', 'ffb733657c849d50ab4ab40c4ae18f8ee2f0acf7c907afefdc04dff3537fdff3', '02c6fd8032a8d89edbedcd1db024c09d29f08b1e74325085', '13dbcdb8c60c3ed28449a57688edfaea89e309ab4faa6d51e532'},
	ChapolyTest{'f7e11b4d372ed7cb0c0e157f2f9488d8efea0f9bbe089a345f51bdc77e30d1392813c5d22ca7e2c7dfc2e2d0da67efb2a559058d4de7a11bd2a2915e', '', '194b1190fa31d483c222ec475d2d6117710dd1ac19a6f1a1e8e894885b7fa631', '6b07ea26bb1f2d92e04207b447f2fd1dd2086b442a7b6852', '25ae14585790d71d39a6e88632228a70b1f6a041839dc89a74701c06bfa7c4de3288b7772cb2919818d95777ab58fe5480d6e49958f5d2481431014a8f88dab8f7e08d2a9aebbe691430011d'},
	ChapolyTest{'', '1e2b11e3', '70cd96817da85ede0efdf03a358103a84561b25453dee73735e5fb0161b0d493', '5ddeba49f7266d11827a43931d1c300dd47a3c33f9f8bf9b', '592fc4c19f3cddec517b2a00f9df9665'},
	ChapolyTest{'81b3cb7eb3', 'efcfd0cf', 'a977412f889281a6d75c24186f1bfaa00dcc5132f0929f20ef15bbf9e63c4c91', '3f26ca997fb9166d9c615babe3e543ca43ab7cab20634ac5', '8e4ade3e254cf52e93eace5c46667f150832725594'},
	ChapolyTest{'f955183b1f762d4536d3f6885ea7f5ac27414caf46c2e24a2fd3bd56b91c53d840fb657224565e0a6f686f8ba320e04a401057399d9a3d995ab17c13', 'c372ddc5', 'a188be3795b2ca2e69b6aa263244f0963c492d694cf6c9b705a1d7045f3f2a26', '51bb484ea094ee140474681e1c838e4442fd148de2cc345a', '48759a5ddfdd829d11de8e0c538ce4a9c475faab6912039b568ad92d737d172fc1eb0c00c3793de6dddbfacfdbbc7f44aeba33684e18005aa982b6fc6c556e63bb90ff7a1dde8153a63eabe0'},
	ChapolyTest{'', 'e013cd0bfafd486d', 'af3d3ba094d38299ecb91c17bfe3d085da5bd42e11acf8acb5bc26a4be9a7583', '7dd63c14173831f109761b1c1abe18f6ba937d825957011b', '8bc685a7d9d501952295cd25d8c92517'},
	ChapolyTest{'284b64597e', '31d013e53aa3ea79', '93c77409d7f805f97fe683b2dd6ee06152a5e918b3eed5b731acccffdcb2cc04', '3d331e90c4597cf0c30d1b7cfbd07bcb6ab927eda056873c', '3538a449d6c18d148a8c6cb76f1bc288657ac7036a'},
	ChapolyTest{'acd08d4938a224b4cb2d723bf75420f3ea27b698fadd815bb7db9548a05651398644354334e69f8e4e5503bf1a6f92b38e860044a7edca6874038ce1', '28a137808d0225b8', 'a031203b963a395b08be55844d81af39d19b23b7cc24b21afa31edc1eea6edd6', 'e8b31c52b6690f10f4ae62ba9d50ba39fb5edcfb78400e35', '35cf39ba31da95ac9b661cdbd5e9c9655d13b8ff065c4ec10c810833a47a87d8057dd1948a7801bfe6904b49fed0aabfb3cd755a1a262d372786908ddcf64cae9f71cb9ed199c3ddacc50116'},
	ChapolyTest{'', 'cda7ee2857e09e9054ef6806', 'd91dffb18132d8dd3d144a2f10ba28bc5df36cb60369f3b19893ec91db3cf904', 'ee56f19c62b0438da6a0d9e01844313902be44f84a6a4ce7', 'ccd48b61a5683c195d4424009eb1d147'},
	ChapolyTest{'350f4c7ac2', '7c104b539c1d2ae022434cd6', 'cbb61e369117f9250f68fa707240c554359262a4d66c757f80e3aeb6920894fb', 'fbb14c9943444eac5413c6f5c8095451eddece02c9461043', 'b5c6a35865ed8e5216ff6c77339ee1ab570de50e51'},
	ChapolyTest{'66234d7a5b71eef134d60eccf7d5096ee879a33983d6f7a575e3a5e3a4022edccffe7865dde20b5b0a37252e31cb9a3650c63e35b057a1bc200a5b5b', 'ccc2406f997bcae737ddd0f5', 'd009eeb5b9b029577b14d200b7687b655eedb7d74add488f092681787999d66d', '99319712626b400f9458dbb7a9abc9f5810f25b47fc90b39', '543a2bbf52fd999027ae7c297353f3ce986f810bc2382583d0a81fda5939e4c87b6e8d262790cd614d6f753d8035b32adf43acc7f6d4c2c44289538928564b6587c2fcb99de1d8e34ffff323'},
]

// Check nonce_size() against the constants for all three supported nonce sizes.
// The one-shot and object entry points are also cross-checked, and the
// rejection paths that return errors rather than panicking are asserted against
// their exact messages.

// rfc8439_key is the AEAD key from the RFC 8439 section 2.8.2 test vector, which
// usage_test.v also uses.
fn rfc8439_key() ![]u8 {
	return hex.decode('1c9240a5eb55d38af333888604f6b5f0473917c1402b80099dca5cbc207075c0')!
}

// rfc8439_nonce12 is that vector's 96-bit nonce.
fn rfc8439_nonce12() ![]u8 {
	return hex.decode('000000000102030405060708')!
}

const test_message = 'In the end, we remember only the struggle'.bytes()
const test_ad = 'some ad'.bytes()

fn test_chacha20poly1305_nonce_size_matches_the_constant() {
	key := rfc8439_key()!

	// Each accepted nonce size gets its own instance, and its nonce_size()
	// accessor has to report what the instance was built with.
	for n in [nonce_size, x_nonce_size, orig_nonce_size]! {
		c := new(key, n)!
		assert c.nonce_size() == n, 'instance built for ${n}-byte nonces'
		assert c.overhead() == tag_size
		assert c.overhead() == 16
	}
}

fn test_chacha20poly1305_rejects_unaccepted_nonce_size() {
	key := rfc8439_key()!

	// The constructor validates nsize, not the nonce itself: 9 and 16 bytes are
	// not sizes it accepts.
	for n in [0, 11, 13, 16, 32]! {
		new(key, n) or {
			assert err.msg() == 'chacha20poly1305: bad nonce size supplied, its should 8, 12 or 24'
			continue
		}
		assert false, 'new() accepted a declared nonce size of ${n}'
	}
}

fn test_chacha20poly1305_rejects_wrong_key_size() {
	bad := []u8{len: 31}
	for n in [nonce_size, x_nonce_size, orig_nonce_size]! {
		new(bad, n) or {
			assert err.msg() == 'chacha20poly1305: bad key size'
			continue
		}
		assert false, 'new() accepted a 31-byte key'
	}
}

// The ciphertext is the plaintext plus the tag, and that holds for every accepted
// nonce size, including the two the existing tests do not use together.
fn test_chacha20poly1305_ciphertext_length_is_msg_plus_tag() ! {
	key := rfc8439_key()!
	msg := test_message
	ad := test_ad

	for n in [nonce_size, x_nonce_size, orig_nonce_size]! {
		nonce := []u8{len: n, init: u8(0x42)}

		c := new(key, n)!
		assert c.nonce_size() == n

		ct := c.encrypt(msg, nonce, ad)!
		assert ct.len == msg.len + c.overhead(), 'nonce size ${n}'
		assert ct.len == msg.len + tag_size, 'nonce size ${n}'
		assert c.decrypt(ct, nonce, ad)! == msg, 'nonce size ${n}'

		// The one-shot path agrees with the instance path.
		oneshot := encrypt(msg, key, nonce, ad)!
		assert oneshot.len == ct.len, 'nonce size ${n}'
		assert decrypt(oneshot, key, nonce, ad)! == msg, 'nonce size ${n}'
	}
}

// The object API checks the nonce length against what it was constructed with,
// so a nonce of the right size for the scheme but the wrong size for this
// instance is rejected rather than silently used.
fn test_chacha20poly1305_rejects_wrong_nonce_length_for_instance() ! {
	key := rfc8439_key()!
	msg := test_message
	ad := []u8{}

	c := new(key, nonce_size)!
	for n in [0, 8, 24]! {
		c.encrypt(msg, []u8{len: n}, ad) or {
			assert err.msg() == 'chacha20poly1305: unmatching nonce size', 'nonce length ${n}'
			continue
		}
		assert false, 'encrypt accepted a ${n}-byte nonce on a 12-byte instance'
	}

	// A ciphertext shorter than the tag fails its own check before the nonce is
	// even looked at.
	short := []u8{len: tag_size - 1}
	c.decrypt(short, rfc8439_nonce12()!, ad) or {
		assert err.msg() == 'chacha20poly1305: ciphertext length does not meet minimum required length'
		return
	}
	assert false, 'decrypt accepted a 15-byte ciphertext'
}

// Tampering with any byte of the ciphertext body or of the appended tag has to
// fail the Poly1305 tag check rather than return a plausible message.
fn test_chacha20poly1305_rejects_any_flipped_byte() ! {
	key := rfc8439_key()!
	nonce := rfc8439_nonce12()!
	msg := test_message
	ad := test_ad
	ct := encrypt(msg, key, nonce, ad)!

	mut bad := ct.clone()
	for i in 0 .. ct.len {
		bad[i] ^= u8(0x01)
		decrypt(bad, key, nonce, ad) or {
			assert err.msg() == 'chacha20poly1305: unmatching tag', 'byte ${i}'
			bad[i] = ct[i]
			continue
		}
		assert false, 'decrypt accepted a flip at byte ${i}'
	}
}

// ChaCha20-Poly1305-PSIV test.
// The test was adapted from Rust reference implementation of ChaCha20-Poly1305-PSIV
struct PsivKatTest {
	key   string
	nonce string
	ad    string
	tag   string
	pt    string
	ct    string
}

// This Konwn Answer Test (KAT) test material was adapted from this link:
// https://codeberg.org/Gusted/chacha20-poly1305-psiv/raw/branch/main/testdata/KAT/chacha20-poly1305-psiv.json
//
const psiv_kattest_data = [
	PsivKatTest{
		key:   'da5e8b4dc96a45cbf6868996cf9374968639a0e462993a5a4ce0f50c30387b4d'
		nonce: 'baf068c8aa4fecc4485f0673'
		ad:    'fb69bf2be138f95831e2f80cd6'
		tag:   'b414135310ce4430cddcdc883d0b8533'
		pt:    '53bc'
		ct:    'be6d'
	},
	PsivKatTest{
		key:   '8c5f631e8f9d29efa780d031232022a1d388aeb3f4d50592dd0d05d7cc5d4bc1'
		nonce: 'e5ddfb49845b9dc73dfa4b10'
		ad:    '126ce447818b55571d725495e6614a6f'
		tag:   '6d5c42a83ad867653625c10f6ef05385'
		pt:    '31d5c270085a9f80ef90ebf732d928e8'
		ct:    'ae44247314351bfca354474c71998195'
	},
	PsivKatTest{
		key:   '81432e9fa573a3e0aaa352f668a15b754c81502ed14c8ee6fc9ec0fb7100344d'
		nonce: '78904fc961c52e65e13d302e'
		ad:    '663f149d40338426e81e5257991630202dd06ced12a2bca83f89dc7296541782'
		tag:   '4e43af952bb555961f2910633ece24fc'
		pt:    'd0037b9ad2e00b2f698c26a791c0a67ee5a298929ce5ce2ba4999a5d89befa92'
		ct:    '6266ba8132a9193af5e9d8511c27166050e01571e55a3d27d3ab98e5b6a3c11b'
	},
	PsivKatTest{
		key:   'faad2687fe7fcaad896a50dd005089a8fee8d95e79e3705d8136b5c45ef03d1a'
		nonce: '2748826716da2a887ff63885'
		ad:    'e85d908a97f6673421e1c4ad674d792e914972147191be9e2b1158f489eb47a41a594112cc74854c521d84029a959cfd'
		tag:   '5bf71bbda8e147f51524395009d1bbd2'
		pt:    '93dd95401f779b9fcd64261c94e861ed0947c378654dfe8cda6776a0a5e5d35e83cbb595cbd1b449b2278f17e81ac83f'
		ct:    'e898487b800760a38f2727161264ac3e439606a94a0525f8eb0f4ade565cccbd25e3df2415b5cf71fbf9e871816de8d7'
	},
	PsivKatTest{
		key:   '6df081bcb85c439a1def71c8aaf69d3c885b992ba9c8271fd6c969f48e0b11c6'
		nonce: 'ebb85860f597fc51715eb5d6'
		ad:    '3e00e080c3bffc3ec4b2e45dc09faaf9caae0a92fb74eb4b245c0a6aa0109d4932208478022ed98a6815cd57cd34e0cc2ad0b85a37cd03d955012e2f69e6a030'
		tag:   '8beaf75797d5f4c316b946cfb0de31ee'
		pt:    '8525879de99305c0fdc4edeb66dc229faaaebf111804253afba2a2878313dda53009531fee0ff5613e39ea694efe7093ae7b349851700e5f6075cd5cbd784df0'
		ct:    'f194e1e2f8288afd6a8013d8a14eb32851fedb97ce9151c25ca7678ec7eb7eb62652e1176666799f379307e92c79263c948bc3b6cd9aeeded02d98fcedb1c94f'
	},
	PsivKatTest{
		key:   'fce8cb2c75f84f98f44ae5a48dbbebe46536ebae80a054aeeaefbdceb3a1a956'
		nonce: '86c43a87f6082ca50a2cf552'
		ad:    'c1d6753875f2f1a7223ef8769b2136f171124ce1bf502ded1429439407f91fabcb16a354d958dba41a475de6137b2cbd4e4c2dcf3334e351d09f504db6f78ed783c92b622637304e4e50faab674040f8'
		tag:   '056b0315e62c7925d20495f5ee1824cc'
		pt:    'caa171079f29612875d0bac2772e563add27281d91376bc72c1e9ad7fbff3af3910fe2c1d6432df3cda86ccf931fb439f22c492d3e1cc1dd5aecbd312045aacafffabf3d4ef8cadafa685a371f299c38'
		ct:    '19c86459a6b3aa8ce0a99849e995a633461642553c0b8b5935d67d796b3bfc46888575636dfa7c4f8343a302dcc0296089115d0713c8a84376dbdd3afdb15b41b494c35feab382a876dec957abf6990a'
	},
	PsivKatTest{
		key:   '8b119e13f8ad308e0d2a15284b45dad10de7c700f30148e3bf12c137eaa4125b'
		nonce: 'ce81fc611e7f1160413e6d52'
		ad:    '65536d29922a97570818bda61970f2130260bd404447552dc1b8be4f4fb3a7d403479926c82e18846bed7c326b43b605cdd9a589f5467bbac21735ae8d6000477936e294dde2ab0e58da59aa847be8b85207e437c53c61c879e2365e62357203'
		tag:   'c463dea4dc1b6ccd711aef9823da39e9'
		pt:    '4e38a5eda409058b6ccfc9759f73042b3a91fa7f85757346f8199567b92c4702524942753e3f1b06aa2bd0a65b60fc555bd6e737e121ef27084938c5149e42d9421feba9201d9a553128b84c7de17fe34754829307f11a184057a05fc408a2fb'
		ct:    'd70af5d8999d64ac57cf477e5b49b22ef39c0b9cde96b10312bfda93bbe4f2d0901dc3081c0439df34fe991383c1773f27e7c13a04d7c52ff2696fc60d076428ab03d3e7ef19618861fa99577da350ec7745779660f093c0bec764b7afd2a7df'
	},
	PsivKatTest{
		key:   '9d1efe472184bcedc72fc0ef1e1462d8f1e5a62a7430e08df26d04026e6135d8'
		nonce: 'b5141ce04e81f40113337293'
		ad:    'dbb0d72f901383b584eb7ab4cd070ad0dae9de2904fb03ae39d09bf96b9d1cd75cbb196154323321b2ed8ecb7dc14ece42008c889cab063250d15050f3281e4df55afcef1f411837a8ccc7546f4c571846e38c5afd846eadae7171b01f93f57c841ad02819bc2bfc7de607ef19a73ec3'
		tag:   '4d12a32e158b02657bd4a7c9fa676529'
		pt:    'd1e946809fb78c7e4e145870f70982cf950dcb18856fb96477f5fdfc3e542227456cb3c501494facd3c2f08a31bdb5198993db98346241fb54559a650067d97e45227fd89408d33c322b70eb081f5b5b3ddd084147bb0cf8826790deb4bb0b5cd34e92475f141353e6dbdc839ff44697'
		ct:    'fd1422017e046f8940669371ed905eda2cc8f0b33586794bdbd99625ae7694c9c6bb0f6d3cf3353d0ed732241800063b45c16ca0ddf616d1f82ac1fbb2a42a96e6fde25e7439c064d45766bbcd277b8908e6561cb52bc494635a6d1b7c4d86b05bac9f647f9197efee25ebaa1ab9a22c'
	},
	PsivKatTest{
		key:   'af8ce66d984e6507f1a810bf372324cd91e1d52a2d232148f4ad240ac1620059'
		nonce: '7d2a7c08cdc00e531bd8ef56'
		ad:    '88d029543383ecbb02783ddd4419d0e5af3b389a666dff57882b5c49a1e0fb50bc78f7c8b2f0d5cabd832d3a10d8ee2d06a414ce4f5e645bb8b6c032e3f9d17cbe31b1313d5345f109c8251759c6a415dcc0340779b6bb40aea06ca323c6ab5690b713e1dea52fc3fe99926bacaca9d7888b6dd39569d534494a63cc602dcc9b'
		tag:   '12c1ee0e495c42ef85fc602fa4393934'
		pt:    '505c5d76005285cd7f4dd9196023d466b4bdae3e03a9ad5ef6b63def0a74442fe27132496935e010a6a15f785eaaa7367bc0b2ca9381873dbb80eb22701113ca5a996faf3d97c85bb16d62c581ee90ff73ebaa6f7a34f7a1acf784a854d73aecbb5aede2c197a73b1ad057a8d1c7e798e7a686a94dcfb8b1047bc9442d42c535'
		ct:    'ce98619c023027e08eeb67c44b3801547191c01db1bb840164490da254f2196669347b9db669feb505a7126fe29c2c3eb1a5aeb7a46dbc8f3966316bfb39b8e189d5e5be09e42ac668a6dd218b72652d3851c2895982bb52f055a172b729aaa351dc213db04738395565b3e31b4a4bb84823e33066dda7aca1c473dff2eaf964'
	},
	PsivKatTest{
		key:   'd58e34f08258aadad1cdf264b893c34b6d8c9ea4048640310b96b937e3e344e3'
		nonce: '2b0a958f3e2dfc64431b3410'
		ad:    '88b216f01541dd888e4fd04443e638b4498758643583a7b04d13277d48e6096f3f4d33e3e387a1d90ac6d1a53c0574c1290099386834f803f48ff8c21b68d9650dcebd2232c9c2775bdf0fe28765bd1f5bf1392f9ba262264ef19f371fa1351055a74c8566098e9e861759ffe58e14cacc909fcaaeac4fbe7466613ddc09ded32cec9e4a014d64ab7eccafd58914ed1b'
		tag:   '91329d284bad6b733d3d48467d4cce45'
		pt:    '4be34f526d428683def93efc38d2c4f710ee7637aba54ff086d278128d3b68420c31982a772b15c5438158ed090d65c6f8f5cba4e8a320eea7d500d1c490fc6c59f8991ef58164f46c8b2685c08b2d85bff6b480d30d5ba14e3d1e96e28e880ed63a6c1738b6575334076a42522fb9b22c9164faa9fcc69881976e3773345dacf232a6b7e1a852ee6ddf8dd51f84e6b0'
		ct:    '06e5d414215a1e2aefdfae18c54fe721e21f163dcf6454babce5b3a5be2f219a110e9b893addc5177b6ad48ddd6a6f4981c6309f67e3101387646a8970ab13593c3ac62cd57c608fa7f5f4be8c214171eaa223e7d291c9ee2979339d74438ad7084526224e8df5909b37d6a0fb2a97be1b2f1d26ac8a8024edabe05ac8828f1eb8bb0a9236669bf75613264272e81f2a'
	},
]

// Test for Known Answert Test (KAT) of ChaCha20-Poly1305-PSIV
// based on https://codeberg.org/Gusted/chacha20-poly1305-psiv/raw/branch/main/testdata/KAT/chacha20-poly1305-psiv.json
// Thanks to @tankf33der to point this test vectors.
fn test_aead_psiv_for_kat_tests() ! {
	for i, item in psiv_kattest_data {
		key := hex.decode(item.key)!
		nonce := hex.decode(item.nonce)!
		ad := hex.decode(item.ad)!
		pt := hex.decode(item.pt)!

		// psiv encryption
		enc_msg := psiv_encrypt(pt, key, nonce, ad)!
		assert enc_msg[..enc_msg.len - tag_size].hex() == item.ct
		assert enc_msg[enc_msg.len - tag_size..].hex() == item.tag

		// decrypts it back
		dec_msg := psiv_decrypt(enc_msg, key, nonce, ad)!
		assert dec_msg == pt
	}
}

// test for internal encryption routine
fn test_psiv_insternal_encryption_of_encrypted_text_is_plaintext() ! {
	mut input_buffer := []u8{len: 1024}
	mut encrypted_buffer := []u8{len: 1024}
	mut output_buffer := []u8{len: 1024}
	mut key := []u8{len: 36}
	mut dkey := [36]u8{}
	mut tag := []u8{len: tag_size}
	mut nonce := []u8{len: nonce_size}
	for i in 0 .. input_buffer.len {
		rand.read(mut input_buffer[..i])
		rand.read(mut key)
		// Copy the test key into the fixed-size input required by the internal routine.
		unsafe { vmemcpy(dkey, key.data, key.len) }
		rand.read(mut tag)
		rand.read(mut nonce)

		psiv_encrypt_internal(mut encrypted_buffer[..i], input_buffer[..i], dkey, tag, nonce)!
		psiv_encrypt_internal(mut output_buffer[..i], encrypted_buffer[..i], dkey, tag, nonce)!
		assert output_buffer[..i] == input_buffer[..i]
	}
}

// test for AEAD of ChaCha20Poly1305-PSIV encrypt and decrypt
fn test_psiv_aead_encryption_of_encrypted_text_is_plaintext() ! {
	mut input_buffer := []u8{len: 1024}
	mut ad_buffer := []u8{len: input_buffer.len}
	mut key := []u8{len: key_size}
	mut nonce := []u8{len: nonce_size}
	for i in 0 .. input_buffer.len {
		rand.read(mut input_buffer[..i])
		rand.read(mut key)
		rand.read(mut nonce)
		rand.read(mut ad_buffer[..i])

		// encrypt the message
		out := psiv_encrypt(input_buffer[..i], key, nonce, ad_buffer[..i])!
		awal := psiv_decrypt(out, key, nonce, ad_buffer[..i])!
		assert awal == input_buffer[..i]

		// test with object-based construct
		mut c := new_psiv(key)!
		out1 := c.encrypt(input_buffer[..i], nonce, ad_buffer[..i])!
		back1 := c.decrypt(out1, nonce, ad_buffer[..i])!
		assert back1 == input_buffer[..i]
		unsafe { c.free() }
	}
}

fn test_for_wrong_tag() ! {
	mut input_buffer := []u8{len: 1024}
	mut ad_buffer := []u8{len: input_buffer.len}
	mut key := []u8{len: key_size}
	mut nonce := []u8{len: nonce_size}
	for i in 0 .. input_buffer.len {
		rand.read(mut input_buffer[..i])
		rand.read(mut key)
		rand.read(mut nonce)
		rand.read(mut ad_buffer[..i])

		mut out := psiv_encrypt(input_buffer[..i], key, nonce, ad_buffer[..i])!
		out[out.len - tag_size] ^= 1

		// decrypting would fail
		_ := psiv_decrypt(out, key, nonce, ad_buffer[..i]) or {
			assert err == error('unmatching tag')
			continue
		}
	}
}

fn test_chacha20_core() ! {
	// null input
	s := [16]u32{}
	x0 := chacha20_core(s)
	assert x0 == s

	// u32 input
	u32input := [u32(0x61707865), 0x3320646e, 0x79622d32, 0x6b206574, 0x03020100, 0x07060504,
		0x0b0a0908, 0x0f0e0d0c, 0x13121110, 0x17161514, 0x1b1a1918, 0x1f1e1d1c, 0x00000001, 0x09000000,
		0x4a000000, 0x00000000]!
	// expected output
	exp_x1 := [u32(0xe4e7f110), 0x15593bd1, 0x1fdd0f50, 0xc47120a3, 0xc7f4d1c7, 0x0368c033, 0x9aaa2204,
		0x4e6cd4c3, 0x466482d2, 0x09aa9f07, 0x05d7c214, 0xa2028bd9, 0xd19c12b5, 0xb94e16de, 0xe883d0cb,
		0x4e3c50a2]!
	x1 := chacha20_core(u32input)
	assert x1 == exp_x1
}

fn test_aead_decrypt_rejects_bad_tag_and_wipes_otkey() ! {
	key := []u8{len: key_size, init: u8(index + 1)}
	nonce := []u8{len: nonce_size, init: u8(index + 2)}
	plaintext := 'sensitive payload'.bytes()
	ad := 'header'.bytes()

	ct := encrypt(plaintext, key, nonce, ad)!
	assert decrypt(ct, key, nonce, ad)! == plaintext

	mut tampered := ct.clone()
	tampered[tampered.len - 1] ^= 0x01
	if _ := decrypt(tampered, key, nonce, ad) {
		assert false, 'expected tampered tag to fail decryption'
	} else {
		assert err.msg() == 'chacha20poly1305: unmatching tag'
	}
}

// function_body returns the generated C of the function `name` in `source`.
fn function_body(source string, name string) !string {
	sig := '${name}('
	mut search_from := 0
	for {
		found := source.index_after(sig, search_from) or { break }
		line_end := source.index_after('\n', found) or { source.len }
		if source[found..line_end].ends_with('{') {
			body_end := source.index_after('\n}\n', found) or { source.len }
			return source[found..body_end]
		}
		search_from = found + sig.len
	}
	return error('${name}: definition missing from generated C')
}

// assert_contains_all asserts that the generated C of the function `name` has every one of `parts`.
fn assert_contains_all(source string, name string, parts []string) ! {
	body := function_body(source, name)!
	for part in parts {
		assert body.contains(part), '${name}: no ${part}'
	}
}

// No test can read a local array after its function returned, so for those this looks at the
// generated C: every local that holds a secret must be passed to `crypto.subtle`.
fn test_generated_c_wipes_every_local_secret() ! {
	probe_path := os.join_path(os.vtmp_dir(), 'chacha20poly1305_zero_cgen_${os.getpid()}.v')
	// clones, since with `-autofree` a call takes over its arguments
	os.write_file(probe_path, 'import x.crypto.chacha20
import x.crypto.chacha20poly1305

fn main() {
	key := []u8{len: 32}
	x_nonce := []u8{len: 24}
	nonce := []u8{len: 12}
	ct := chacha20poly1305.encrypt([u8(1)], key.clone(), x_nonce.clone(), [])!
	_ := chacha20poly1305.decrypt(ct, key.clone(), x_nonce.clone(), [])!
	psiv := chacha20poly1305.psiv_encrypt([u8(1)], key.clone(), nonce.clone(), [])!
	_ := chacha20poly1305.psiv_decrypt(psiv, key.clone(), nonce.clone(), [])!
	stream := chacha20.encrypt(key.clone(), nonce.clone(), [u8(1)])!
	_ := chacha20.decrypt(key.clone(), nonce.clone(), stream)!
}
')!
	defer {
		os.rm(probe_path) or {}
	}
	// the flags of the test run must not reach the compiler run below
	for name in ['VFLAGS', 'VOSARGS'] {
		value := os.getenv(name)
		os.unsetenv(name)
		defer(fn) {
			if value != '' {
				os.setenv(name, value, true)
			}
		}
	}
	for autofree in [false, true] {
		mut args := [@VEXE]
		if autofree {
			args << '-autofree'
		}
		args << ['-o', '-', probe_path]
		res := os.exec(args)
		assert res.exit_code == 0, res.output
		// with `-autofree` the compiler releases the cipher, so only its content is wiped
		cipher_end := if autofree { 'chacha20__Cipher__wipe(' } else { 'chacha20__Cipher__free(' }
		expected := {
			'chacha20poly1305__Chacha20Poly1305__generic_crypt': [
				'subtle__secure_zero(&otkey);',
				'subtle__secure_zero(&dst);',
				'subtle__secure_zero(&tag);',
				cipher_end,
			]
			'chacha20poly1305__new_psiv':                        [
				'secure_zero_memory((void*)(&pol_key[0])',
				'secure_zero_memory((void*)(&s[0])',
				'secure_zero_memory((void*)(&ws[0])',
			]
			'chacha20poly1305__psiv_encrypt_internal':           [
				'secure_zero_memory((void*)(&s[0])',
				'secure_zero_memory((void*)(&b64[0])',
				'secure_zero_memory((void*)(&tt[0])',
			]
			'chacha20poly1305__psiv_gen_tag':                    [
				'secure_zero_memory((void*)(&drv_key[0])',
				'secure_zero_memory((void*)(&ws[0])',
				'secure_zero_memory((void*)(&x[0])',
			]
			'chacha20__Stream__keystream_full':                  [
				'secure_zero_memory((void*)(&ks[0])',
			]
			'chacha20__hchacha20':                               [
				'secure_zero_memory((void*)(&x[0])',
			]
			'chacha20__encrypt':                                 ['chacha20__Stream__reset(']
			'chacha20__decrypt':                                 ['chacha20__Stream__reset(']
		}
		for name, wipes in expected {
			assert_contains_all(res.output, name, wipes)!
		}
		if !autofree {
			// the scratch Poly1305 state must be released too
			assert_contains_all(res.output, 'chacha20poly1305__Chacha20Poly1305__generic_crypt', [
				'poly1305__Poly1305__free(',
			])!
		}
	}
}

// Some of the code runs only with `-autofree`, and no other test run uses that flag.
fn test_key_wipe_tests_pass_with_autofree() {
	$if autofree {
		return
	}
	dir := os.join_path(@VEXEROOT, 'vlib', 'x', 'crypto')
	mut args := [@VEXE, '-autofree', 'test']
	for name in ['chacha20', 'poly1305', 'chacha20poly1305'] {
		args << os.join_path(dir, name, 'key_wipe_test.c.v')
	}
	res := os.exec(args)
	assert res.exit_code == 0, res.output
}
