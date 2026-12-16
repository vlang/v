// These tests are derived from the Secure Hash Algorithm Validation System
// test vectors contained in:
// https://csrc.nist.gov/CSRC/media/Projects/Cryptographic-Algorithm-Validation-Program/documents/shs/shabytetestvectors.zip
//
// For SHA224, the test vectors come from:
//     SHA224ShortMsg.rsp
//     SHA224LongMsg.rsp
//     SHA224Monte.rsp
module sha256

import encoding.hex

// This structure deals with both the short message and long message tests
struct SHA224TestCase {
	name    string
	message string
	digest  string
}

// short message test cases
const short_cases = [
	SHA224TestCase{
		name:    'test case 0'
		message: ''
		digest:  'd14a028c2a3a2bc9476102bb288234c415a2b01f828ea62ac5b3e42f'
	},
	SHA224TestCase{
		name:    'test case 1'
		message: '84'
		digest:  '3cd36921df5d6963e73739cf4d20211e2d8877c19cff087ade9d0e3a'
	},
	SHA224TestCase{
		name:    'test case 2'
		message: '5c7b'
		digest:  'daff9bce685eb831f97fc1225b03c275a6c112e2d6e76f5faf7a36e6'
	},
	SHA224TestCase{
		name:    'test case 3'
		message: '51ca3d'
		digest:  '2c8959023515476e38388abb43599a29876b4b33d56adc06032de3a2'
	},
	SHA224TestCase{
		name:    'test case 4'
		message: '6084347e'
		digest:  'ae57c0a6d49739ba338adfa53bdae063e5c09122b77604780a8eeaa3'
	},
	SHA224TestCase{
		name:    'test case 5'
		message: '493e14623c'
		digest:  '7f631f295e024e74552083245ca8f988a3fb65680ae97c3040d2e65c'
	},
	SHA224TestCase{
		name:    'test case 6'
		message: 'd729d8cd1631'
		digest:  '342e8e6b23c1c6a54910631f098e08e836259c57e49c1b1d023d166d'
	},
	SHA224TestCase{
		name:    'test case 7'
		message: 'cbf2061e10faa5'
		digest:  '3aa702b1b66dc57d7aec3ccdbdfbd88592d7520f843ba5d0fa481168'
	},
	SHA224TestCase{
		name:    'test case 8'
		message: '5f77b3664823c33e'
		digest:  'bdf21ff325f754157ccf417f4855360a72e8fd117d28c8fe7da3ea38'
	},
	SHA224TestCase{
		name:    'test case 9'
		message: '10713b894de4a734c0'
		digest:  '03842600c86f5cd60c3a2147a067cb962a05303c3488b05cb45327bd'
	},
	SHA224TestCase{
		name:    'test case 10'
		message: '006470d57dad9893dc03'
		digest:  'c90026cda5ad24115059c62ae9add57793ade445d4742273288bbce7'
	},
	SHA224TestCase{
		name:    'test case 11'
		message: '6f29ca274190400720bba2'
		digest:  'ac53157947aa4b2a19089182382a4363d182dd8e4ca79cd8571390be'
	},
	SHA224TestCase{
		name:    'test case 12'
		message: '17e8556176fcca2addbdde29'
		digest:  'cc6ad0488db0222066f740557b5758a19b30372b302332295d8c3aff'
	},
	SHA224TestCase{
		name:    'test case 13'
		message: 'dbf163601db9a122a4026824de'
		digest:  '9849845f4e47e1ece9a1c1e01a0d896ffea61c6c8894a75a11ce5f49'
	},
	SHA224TestCase{
		name:    'test case 14'
		message: '5e1ef2ad86ceaf5439fe87d2ec9b'
		digest:  '223c5d5d4a0116b32cea044f9af0fe44babea1c5ab201502591bcd5f'
	},
	SHA224TestCase{
		name:    'test case 15'
		message: '65f3b9866fb8002b53cfaf806f702f'
		digest:  'b1e0806a218d593821fde8e9eacc44ab5287c32209a94f011ab66b75'
	},
	SHA224TestCase{
		name:    'test case 16'
		message: 'b776708ffb91b3515ac46598ab9fa796'
		digest:  '427311b1d7ab2488791c4deeb4251d783fe5f9806bfdfb5188c5443d'
	},
	SHA224TestCase{
		name:    'test case 17'
		message: 'a4bc10b1a62c96d459fbaf3a5aa3face73'
		digest:  'd7e6634723ac25cb1879bdb1508da05313530419013fe255967a39e1'
	},
	SHA224TestCase{
		name:    'test case 18'
		message: '9e8f3c6645c1749b55c50d2018ce40dc2427'
		digest:  '2f5a583bf588c8988a572d128a95bea5ef1b66780a7d4be9c29efc31'
	},
	SHA224TestCase{
		name:    'test case 19'
		message: '2db6d207c0b7d9117f24d78ee59abf2f316978'
		digest:  '35681fce28307cae19522c23cbd4a77969347f7d8ee4a3088ba90ada'
	},
	SHA224TestCase{
		name:    'test case 20'
		message: '3df5e7f399f6dd61a12a9d4e9464fc4997c1f37b'
		digest:  'a3e68076e30751085a843a6cbfbf0f3dee63d9c4219c914372e50b28'
	},
	SHA224TestCase{
		name:    'test case 21'
		message: '65781d018f27ca0c72a9fa9ab4648ed369646dd3ce'
		digest:  'd15ef0d872d02da6427b8d0349dea2f204e67133b7365b4b150efc3c'
	},
	SHA224TestCase{
		name:    'test case 22'
		message: 'af48eeddd93fee69d1bd7de428a63986011d10945eaf'
		digest:  'b89d428ee42e397cf11029ecbb27baddd036c8938f51c8ab56b875ac'
	},
	SHA224TestCase{
		name:    'test case 23'
		message: 'df2bf0d5f9c994ac69d78baa0d512eceb74d8a047531c1'
		digest:  'db8e1ce68c8c6b84d6db755c2b8bf54f3c4b081a881efcddaf303294'
	},
	SHA224TestCase{
		name:    'test case 24'
		message: '48d2f20955ea2d13433c20bc0404eb2e6ad79ed28f7cb4c0'
		digest:  '3617cc3179f8b59adce181eebeed5e2763f62650949224a67e53694b'
	},
	SHA224TestCase{
		name:    'test case 25'
		message: '218f74a42d3a47ef3b806601fba024b078cbff4e4b85772e0e'
		digest:  'b5f40b95dcc363b97e9d00b67c5d7c37f17ab563297d2d67a4df20c9'
	},
	SHA224TestCase{
		name:    'test case 26'
		message: 'ef55b1e797000b04fcdb9b3021b09327e3b4e269d20cabdf418f'
		digest:  '827b223d51240c2e3271c534c19c5637b6fe10083e85bcf06761ef21'
	},
	SHA224TestCase{
		name:    'test case 27'
		message: '96df4387dc2c40297043bea36483f65e4eb1e07e93359cb7e68610'
		digest:  '98e430a63fcdedafc9419010f7f59a4d816a45b4f973beb62530ff8c'
	},
	SHA224TestCase{
		name:    'test case 28'
		message: '3ec0aa8d30d5ed825b77dc7095f421b1e608158797a377ff8bed641b'
		digest:  '3108321eb7ff857f6aae69101b937f32a51ea279a6c14ba5232ac8c1'
	},
	SHA224TestCase{
		name:    'test case 29'
		message: '8b0239712039f077ce323b35f4e306787b9b35270096e57735cff45d84'
		digest:  'a5c740d3ce46bb2e0a048488f2b0605c6d0ca0ea2f382d043d13db97'
	},
	SHA224TestCase{
		name:    'test case 30'
		message: '044be30167a9758c46c727921dc4eb4e0dcb965623423e6fdd44e7a4ea52'
		digest:  '6eb78313c743ea8769d8340f284dda6ded64a1db64392f21abb82c5c'
	},
	SHA224TestCase{
		name:    'test case 31'
		message: '57f6118bacce47ecc31ce8b0c083d3c9219e0dbe9e4fbea154537c41231acc'
		digest:  '0dbb53c866d63af44c222c76c825df0e379dcedfb958db03b6fd29a5'
	},
	SHA224TestCase{
		name:    'test case 32'
		message: 'fe1f0fb02c9011f4c8c5905934ed15136771737ce31c5859e67f235fe594f5f6'
		digest:  'bbeaacc632c2a3db2a9b47f157ab54aa27776c6e74cf0bcaa91b06d5'
	},
	SHA224TestCase{
		name:    'test case 33'
		message: '14fb01ae9d6015ecb3e56d6ecdfa4bc0533186adf8457f5e4a5c57c687895f3db3'
		digest:  '178272c7d7cc71b15074c27e3b7997d4a3ba99626986a1a16cf30030'
	},
	SHA224TestCase{
		name:    'test case 34'
		message: 'ff6c49712f044f4063c14125c0cdfba18ed8b7138453768a45dfa2d82a05f1e84227'
		digest:  '403284c888a7280bc8bfc25f0c34182cd378306a21a1404d4e1c40cf'
	},
	SHA224TestCase{
		name:    'test case 35'
		message: 'f900bd7e0117247f97c8fc7a665c76a35f571c3366571d6c4a3ee5d7fb93f1d1f726e2'
		digest:  '48235b9820d66d8885faabf6a9ede63ba2a21b6177e987a33242373e'
	},
	SHA224TestCase{
		name:    'test case 36'
		message: '42d38188ac49440cfefb77db975e083e6b22348c4c67f0f8692e88ad140d861dc828d595'
		digest:  '615344f890e5bcf71b5efe39de1fc942ba1fe30dd9e9146adb6a41bf'
	},
	SHA224TestCase{
		name:    'test case 37'
		message: '74fdd7d958b8ae7c2c3c5cff4266dfb2b3b842c9f59ecbbcaff575edcbcda08ccd6e08b764'
		digest:  '66d7d6c54fc7775a0ba845ba3e11719fa535b9289f20b098c5f7a342'
	},
	SHA224TestCase{
		name:    'test case 38'
		message: '934416dd0581e22f2bfbece7bb64afe820451fa21342df7e6f9fb37c4103381a1f7cd379bcc4'
		digest:  'fae8f1aa22def4dbaa814c5b0babdec43394951792c937050d2963a6'
	},
	SHA224TestCase{
		name:    'test case 39'
		message: '102401c84a716ae72579c6ae79c359ea309ffd95abffae4c61884c03c9e99df77b6c92e492cacb'
		digest:  '8f34812d57a16ef8a51ad987660c5f8623e0fa9d89846e28d46d14d9'
	},
	SHA224TestCase{
		name:    'test case 40'
		message: '79bc8fb60f85d15a2386566e3e7314df284533085add1c7bb6ead3ff760c86d5633a66404761b544'
		digest:  '65c54014cfa30f0bc27d1c6efa96ae8481f4c2505bff272956eab0df'
	},
	SHA224TestCase{
		name:    'test case 41'
		message: 'db3121ea71294983b185207a9d8de3e484a66c0431bf07c962eb82977c4f834b7c3f1e7931a4a7f7a9'
		digest:  '9316d2f021c2913d63a7e66924c87c161c3cfde0ea7ba07f54772862'
	},
	SHA224TestCase{
		name:    'test case 42'
		message: '0dd51aa660c5cb4b7f78c46852c1db8707ab451c1367b6187388c8bb3873a1aa4210d0414cc6792a29a7'
		digest:  '31989e7a62a5132a5070d77250d8904bb82d457dc63469d06b50185e'
	},
	SHA224TestCase{
		name:    'test case 43'
		message: '487fd2e5b694b7071d3789a258a51e8604dc0d3e8f5d62f39131968e602abe1ddf6b0278962a512408b553'
		digest:  'e798683438284626d710877d9eea3a0e02f349fc43acb7f9f8f9e81c'
	},
	SHA224TestCase{
		name:    'test case 44'
		message: '11183bdebfef58e4da5b1cb73be0d30b20da304d8659d921da2e270fd14626799537e4d12119e809ee97004a'
		digest:  '96870657d6cb668be3995aa8bd31df77840d1d1915d72482e83b6b2c'
	},
	SHA224TestCase{
		name:    'test case 45'
		message: 'a239de5c8e2644e8f030d94d98f1a30664e6fd961dc2977a9c08be5c31d8de89450945a53d79299ea2a1edde7f'
		digest:  'e99743d4fd26c8800c36a67b6762247c29da6b62794123c59de06dc0'
	},
	SHA224TestCase{
		name:    'test case 46'
		message: '917c4577aa6b0f9df49999fc1c958cb09b7fd5fc80be949670f03545eb27dcaed052076b24f96f5e0f2e2f4527c0'
		digest:  '7ecd693d4d9cf43929464698efa0bac33c2e1424f816edc769260978'
	},
	SHA224TestCase{
		name:    'test case 47'
		message: 'c3f1e735a6741aa481ad577a98dbac1f03cc80ea0dae1b94db2369ed4e93facd29c64e4e77b25038279120bdfa3715'
		digest:  '86f0d89d8e14fd8b6606412d71a7a54a347b304ea5d49c208f2266ab'
	},
	SHA224TestCase{
		name:    'test case 48'
		message: 'de4fbfd553cdf37019f25afa82dc6b9970f4bb1ebbc37f80d3084c88a70722cdc523a9e3c2afbad0dc0221bfdec9a2f9'
		digest:  '4c5262acb4a2a44eaa9bc6757024fb202ef4d5a7a16fa37252a422b5'
	},
	SHA224TestCase{
		name:    'test case 49'
		message: 'db2e2eb636610cf42e9b33433acce1b3b925949f297dd83199f45d2861d64cd910c2db74a60b2089045e22cba0a536137d'
		digest:  '16bf4e45bcdc60447c68dcb30e6b08f55ce9f4124a29cf1f9a9d065d'
	},
	SHA224TestCase{
		name:    'test case 50'
		message: 'a8e729d336d5d6ac50e1e22f0b193b66e26042fc6459214129875e740ab2b142918c138aaf941863ad3b7e6065450613b273'
		digest:  '452bf2e5ebfc4e451cc434bc09e2a10032eed0b7627cf55e7e5ed0e2'
	},
	SHA224TestCase{
		name:    'test case 51'
		message: 'd05317d4b535f9d10f739d0c2dedf3ffb090c1ad9d205089b1346693f58273c4925c0face57ba45ad6fc687c66a88fc78878be'
		digest:  '4f03c439e097b51b00e314f675937c4d911505859fb7ab16adc65e44'
	},
	SHA224TestCase{
		name:    'test case 52'
		message: '26bb4ed4f0424c60fe4212ff8c955e89e2f553a7d7701be59416d2089af59fa1074724e214e919b1e30f33fb78374b4b055bbc9b'
		digest:  'e7c899e27009d4dc77c2d300f191b757e52c9e7eac4b023bfab2b52a'
	},
	SHA224TestCase{
		name:    'test case 53'
		message: 'f015ec83944f03292463c4345fdb1c26d1ea07645facbc9520ae244b6eb191e53dabadb4ac0fb15cda4ed77dfb9e1193abfafb1b81'
		digest:  '459e40b3fbd612912f0217c60099379ce077cd02505871b0c9c14e7a'
	},
	SHA224TestCase{
		name:    'test case 54'
		message: '0786706f680c27b792d054faa63f499a8e6b5ddb90502946235bf74c022d772c809cb4171bfa4791539aca1abd91900e53ba93ca0efd'
		digest:  'fadebab7c3d0fb8e97e429b79083087735e4ab385a789521260ef3ad'
	},
	SHA224TestCase{
		name:    'test case 55'
		message: '445e8698eeb8accbaac4ffa7d934fffd16014a430ef70f3a9174c6cfe96d1e3f6ab1377f4a7212dbb30146dd17d9f470c4dffc45b8e871'
		digest:  '4c7ae028c0fe61f2a9cada61fae30685b77f04c6442576e912af9fa6'
	},
	SHA224TestCase{
		name:    'test case 56'
		message: '52839f2f0853a30df14ec897a1914c685c1ac21470d00654c8c37663bfb65fa732dbb694d9dd09ced723b48d8f545846ba168988b61cc724'
		digest:  '2f755a57674b49d5c25cb37348f35b6fd2de2552c749f2645ba63d20'
	},
	SHA224TestCase{
		name:    'test case 57'
		message: '5fe8c2072d8900287ccaf07f3f66b0c22acd3e0bb91d9573754e19e373ac35271d8b43443436ac0c162850ef3d7f281409ad29a9bf716c77d1'
		digest:  '42909757f6e229f69f04cc7a863c4e70e48c7c3575057b455c959775'
	},
	SHA224TestCase{
		name:    'test case 58'
		message: 'e8064d83f3d643af8718c87e3ccd6a9733685eac61d572a22ab943f232fcb04f70858e8984449db14a76bb7eaf2458efc3ed2a32100622c52b7f'
		digest:  '1a1d8ed54cb45c97bc970754b43eb93d9eabde4c7b07f76ad82d8ede'
	},
	SHA224TestCase{
		name:    'test case 59'
		message: '87c9a517e28d1bb54ad20fca76460efd894d7786e68ee8d746b2f68208682157c8ad06cc324ad7a3189e09c6c39d4c768719c0a49a41669f2767d5'
		digest:  '605977cf87b9b309bbddaaa64e528ace66b04df9f72c0e7ec88be1da'
	},
	SHA224TestCase{
		name:    'test case 60'
		message: '59fdac3b6b32039291801c7d6f46ede8d26dc5b7a192e007116739b617569f2523680b3c0b6631af453e55805aa760c6970833ac06963bbc9dbd455e'
		digest:  'e9f0cb1dc8337e906385892f2348a8ba4412318ecad9b96e3711531f'
	},
	SHA224TestCase{
		name:    'test case 61'
		message: '30350a4df0b58ff49c0fa09e426fcd7007b290c760c825c1855d9b0023b82caa51e3cab4c60cfa61492be50568e5ac0f6db0fd468e39e4536403e3809f'
		digest:  '776cc6636c02408fbf65ace73ae80017108b917c16c5a912fd860241'
	},
	SHA224TestCase{
		name:    'test case 62'
		message: 'ef797a0d43c30b4fe1014bdb9420879c2ff845d27e73d55a7df22930c8ece73253d8bb265b4ef2ff9c69455cc56ff25229b4126bb7bb26ee2c9ff36187b1'
		digest:  'f5b9ffb102affac352a4a535a00f89b06c268cf4881d712668906025'
	},
	SHA224TestCase{
		name:    'test case 63'
		message: '716944de41710c29b659be10480bb25a351a39e577ee30e8f422d57cf62ad95bda39b6e70c61426e33fd84aca84cc7912d5eee45dc34076a5d2323a15c7964'
		digest:  '61645ac748db567ac862796b8d06a47afebfa2e1783d5c5f3bcd81e2'
	},
	SHA224TestCase{
		name:    'test case 64'
		message: 'a3310ba064be2e14ad32276e18cd0310c933a6e650c3c754d0243c6c61207865b4b65248f66a08edf6e0832689a9dc3a2e5d2095eeea50bd862bac88c8bd318d'
		digest:  'b2a5586d9cbf0baa999157b4af06d88ae08d7c9faab4bc1a96829d65'
	},
]

// long message test cases
const long_cases = [
	SHA224TestCase{
		name:    'test case 163'
		message: 'f149e41d848f59276cfddd743bafa9a90e1ee4a263a118142b33e3702176ef0a59f8237a1cb51b42f3ded6b202d9af0997898fdd03cf60bda951c514547a0850cec25444ae2f24cb711bfbafcc3956c941d3de69f155e3f8b10f06db5f37359b772ddd43e1035a0a0d3db33242d5843033833b0dd43b870c6bf60e8deab55f317cc3273f5e3ba747f0cb65050cb7228796210d9254873643008d45f29cfd6c5b060c9a'
		digest:  '9db6dc3a23abd7b6c3d72c38f4843c7de48a71d0ba91a86b18393e5f'
	},
	SHA224TestCase{
		name:    'test case 262'
		message: 'c39147fad02c6ed5876eb3257837c3f456008694fac94932aa521bae9c8e77abb65524e298595abbdc5b261e9c9f0f86359dfa584bf94b740eb54d09bba6d4ad652421adf50605a170ce4a4478204e831679f1d4b61db1c9735114e595cb47ae58670403f01bb8b0c92de64013a3c6137efc33b0421dc45b638e38eb33e617d61884968e8f80bb1071e1c3b97611c15cf78e8793f8e1c95265d480c29ce08d4c2ce59ff3dc1e56e8f053a958a75085890897b625de520bd6028bb512d89ff1391cf0e7dddfdbd160ccea5fc5b04a5ac03a7f890fff56d10dc01b9f85f00d8bc4710f35f29fa073a28f0dafa798e58a2913aec5f960d662222aed06c1eb11a216b2a952da2456'
		digest:  '2b05b170d4976409f23ce885a0a2c0a943226688d4f5bbaf35fabb46'
	},
]

fn test_short_messages() {
	for c in short_cases {
		message := hex.decode(c.message)!

		actual_result := sum224(message)

		actual_digest := actual_result.hex()
		assert actual_digest == c.digest, 'failed ${c.name}'
		// These intermediates are owned by this case.
		unsafe {
			actual_digest.free()
			actual_result.free()
			message.free()
		}
	}
}

fn test_long_messages() {
	for c in long_cases {
		message := hex.decode(c.message)!

		actual_result := sum224(message)

		actual_digest := actual_result.hex()
		assert actual_digest == c.digest, 'failed ${c.name}'
		// These intermediates are owned by this case.
		unsafe {
			actual_digest.free()
			actual_result.free()
			message.free()
		}
	}
}

const seed = 'ed2b70d575d9d0b4196ae84a03eed940057ea89cdd729b95b7d4e6a5'

struct MonteTestCase {
	name   string
	count  int
	digest string
}

const monte_cases = [
	MonteTestCase{
		name:   'checkpoint 0'
		count:  0
		digest: 'cd94d7da13c030208b2d0d78fcfe9ea22fa8906df66aa9a1f42afa70'
	},
	MonteTestCase{
		name:   'checkpoint 1'
		count:  1
		digest: '555846e884633639565d5e0c01dd93ba58edb01ee18e68ccca28f7b8'
	},
	MonteTestCase{
		name:   'checkpoint 2'
		count:  2
		digest: '44d5f4a179b33231f24cc209ed2542ddb931391f2a2d604f80ed460b'
	},
	MonteTestCase{
		name:   'checkpoint 3'
		count:  3
		digest: '18678e3c151f05f92a89fc5b2ec56bfc6fafa66d73ffc1937fcab4d0'
	},
	MonteTestCase{
		name:   'checkpoint 4'
		count:  4
		digest: 'b285f829b0499ff45f8454eda2d4e0997b3f438c2728f1a25cfbb05a'
	},
	MonteTestCase{
		name:   'checkpoint 5'
		count:  5
		digest: '206d442c6605be0e675b0efc76243c2f18f2260a93375fb36e469631'
	},
	MonteTestCase{
		name:   'checkpoint 6'
		count:  6
		digest: '1cd8ea34d8483b6a513c52a74e416bac2f322bbaeee02c6b0b05a781'
	},
	MonteTestCase{
		name:   'checkpoint 7'
		count:  7
		digest: '00cee48001fe8442ef39c3433ed05473179f34205d337940d4bfd3cd'
	},
	MonteTestCase{
		name:   'checkpoint 8'
		count:  8
		digest: 'ead3ad27819401912bc9abfdb50037672a3aed0e94fbaa1cc0560621'
	},
	MonteTestCase{
		name:   'checkpoint 9'
		count:  9
		digest: '8f4dd5aef9cea829d8802ffcced2e8ed6b48ac23bbfbb0fae2fad0fd'
	},
	MonteTestCase{
		name:   'checkpoint 10'
		count:  10
		digest: '03aeb918feab459e39af29ff3aaf406088bf06d793338bbd563641a2'
	},
	MonteTestCase{
		name:   'checkpoint 11'
		count:  11
		digest: 'de80c312b153fbd7241c8bc432d1ed253d26dcc6f458b953ac2d9259'
	},
	MonteTestCase{
		name:   'checkpoint 12'
		count:  12
		digest: '3eb8d347cc2565ddd71f7fc21cff7eb3a2cf8e85c5e1d4c751f69f26'
	},
	MonteTestCase{
		name:   'checkpoint 13'
		count:  13
		digest: 'dbfd7033a4f884ecf7053f07b4c51f3efb1c09084cc7bbe667196a3e'
	},
	MonteTestCase{
		name:   'checkpoint 14'
		count:  14
		digest: '5323fc60310fe29900eb7a500f29897001c37945c5f8849674725553'
	},
	MonteTestCase{
		name:   'checkpoint 15'
		count:  15
		digest: 'c3d9416549bebebf679c0122a9c5bb86c0b514c6a4e9eda1e9782040'
	},
	MonteTestCase{
		name:   'checkpoint 16'
		count:  16
		digest: '749fc9c8c21957ddcaf5eff69c297284d722c79be1fc6c910495a586'
	},
	MonteTestCase{
		name:   'checkpoint 17'
		count:  17
		digest: 'aa307d91c4037372ff0ca60eb17ec8f1faba862601b95754783ea808'
	},
	MonteTestCase{
		name:   'checkpoint 18'
		count:  18
		digest: '071e361909c38791e941d995b0b25a3294bdf39456cc012806ada3c5'
	},
	MonteTestCase{
		name:   'checkpoint 19'
		count:  19
		digest: '18751a765f3b06fc2c9a1888d4bb78b2d2226799a54dba72b5429f25'
	},
	MonteTestCase{
		name:   'checkpoint 20'
		count:  20
		digest: '54b39c96f6377e3fc2ae0ba4ec89049a6c04808da3fa0415c9053ce4'
	},
	MonteTestCase{
		name:   'checkpoint 21'
		count:  21
		digest: '58c1eda7eab2fc4046ae153ee95de5df036dbba25b9bb5c5428ea882'
	},
	MonteTestCase{
		name:   'checkpoint 22'
		count:  22
		digest: '3a02eaf55d04b6052b7d79b96d1e316f90f5dbbb3217dbfaea55faef'
	},
	MonteTestCase{
		name:   'checkpoint 23'
		count:  23
		digest: 'c8b5eac17f450458c60c075a8f75a24a1dbc58247fcd0ccfaf03e446'
	},
	MonteTestCase{
		name:   'checkpoint 24'
		count:  24
		digest: '53084cacfebbc4d1ff2db614b42714c18ddde36c6b7c2fbc3b1a8706'
	},
	MonteTestCase{
		name:   'checkpoint 25'
		count:  25
		digest: '528b867aa481d42fc4931a47d24c3c905aaafa8f6dd5820c67d3579c'
	},
	MonteTestCase{
		name:   'checkpoint 26'
		count:  26
		digest: 'f0a3cd3f53eb72df80ab67d264a973b6bb2f58bde8f636d9100e8864'
	},
	MonteTestCase{
		name:   'checkpoint 27'
		count:  27
		digest: '7912f20299d803ba917f408a5a59822d147bcd1008ad5c7b678e2390'
	},
	MonteTestCase{
		name:   'checkpoint 28'
		count:  28
		digest: '6f0e49505c15669302133d66e45d192e0c6ad02fc5b9aa128aa5517a'
	},
	MonteTestCase{
		name:   'checkpoint 29'
		count:  29
		digest: 'd06aed0f18e6c377174fd00cc74a92020b3df218c376eac0501a094a'
	},
	MonteTestCase{
		name:   'checkpoint 30'
		count:  30
		digest: 'cb1bbf7cc5dad591d32534c570e5bca93b8952832779dd6e0ccdc91c'
	},
	MonteTestCase{
		name:   'checkpoint 31'
		count:  31
		digest: '4775bc11834930118654a3e66e5b7f51871d6f5068f4305dc2845574'
	},
	MonteTestCase{
		name:   'checkpoint 32'
		count:  32
		digest: 'ce3b5703ed9f946ec4af62fade6e69c2751474ab8da570064ecd2ef6'
	},
	MonteTestCase{
		name:   'checkpoint 33'
		count:  33
		digest: '49a9e1aa84700874ac27eee43f193df69ed6718b131c4854f729a32e'
	},
	MonteTestCase{
		name:   'checkpoint 34'
		count:  34
		digest: 'd2c6592251a27cae7d819ac7b476c8a2ff608e57b018f79e0cf19b87'
	},
	MonteTestCase{
		name:   'checkpoint 35'
		count:  35
		digest: 'a861be4fe188858b913aad179ba575cec91bed54c1ca27608daa27dc'
	},
	MonteTestCase{
		name:   'checkpoint 36'
		count:  36
		digest: 'bf7975e63aa7f1bef84e7446f1c4a00a75c13285fd7c4a7a8318b1cf'
	},
	MonteTestCase{
		name:   'checkpoint 37'
		count:  37
		digest: '5d125b14e966c9e431bdc5592d3e6305fae678dc5d6dd064fa1345f9'
	},
	MonteTestCase{
		name:   'checkpoint 38'
		count:  38
		digest: '8c0fbb471404371145dbb66e8b1c6fc428e6dcfa263e3f5ddb47b30d'
	},
	MonteTestCase{
		name:   'checkpoint 39'
		count:  39
		digest: '7148b69b04457296fca18e6f7b7f2145d9af9e6bc8f48b8571af0e53'
	},
	MonteTestCase{
		name:   'checkpoint 40'
		count:  40
		digest: '0bd47a04fc42fb3d9643496e5b0719c22262f741e862adfcef91d61c'
	},
	MonteTestCase{
		name:   'checkpoint 41'
		count:  41
		digest: '3dbb14133351e5d4bc885d9594c07f7f0f99d4a7c745eff3e7aadc2c'
	},
	MonteTestCase{
		name:   'checkpoint 42'
		count:  42
		digest: '94f6ba7f94ba9903f7e9bde9b131353fce560c7de7159458f1a39cfa'
	},
	MonteTestCase{
		name:   'checkpoint 43'
		count:  43
		digest: '65fc03fabbf57904f572358c20f004aa16e0b5ae6530fa961ea10b9d'
	},
	MonteTestCase{
		name:   'checkpoint 44'
		count:  44
		digest: 'e46532e3e4bd0a0cb389abfba5d679e916a7c193324f1bac498ee1ee'
	},
	MonteTestCase{
		name:   'checkpoint 45'
		count:  45
		digest: '131d096c684345311cff958706eded139676a74d97a1beb861998485'
	},
	MonteTestCase{
		name:   'checkpoint 46'
		count:  46
		digest: 'fe3e03637088ac8ee2e035bfc1e7f4e944304663c832c26089e85f9f'
	},
	MonteTestCase{
		name:   'checkpoint 47'
		count:  47
		digest: 'd570c2b7040fc721b41f2d213f6ee87ac1e37f2b86526cf46c699aa7'
	},
	MonteTestCase{
		name:   'checkpoint 48'
		count:  48
		digest: '82ede72ad163b914be7c22c085cd99438b6d5557ddd3b752f0a9fb7b'
	},
	MonteTestCase{
		name:   'checkpoint 49'
		count:  49
		digest: '343c21a0cbde3cccdbbd66eee32c50f5a54b0ac267ec3f41ec07a67f'
	},
	MonteTestCase{
		name:   'checkpoint 50'
		count:  50
		digest: '94ad254f3b4a76f6140d0dd3775bd75eb3c081085fcb76c91b4cca92'
	},
	MonteTestCase{
		name:   'checkpoint 51'
		count:  51
		digest: '65fa84f358bc32caaff799129bc2cad883636826415703a2dd1a3cbe'
	},
	MonteTestCase{
		name:   'checkpoint 52'
		count:  52
		digest: '1c2f47c532856198d03dd85275357dce085c8f6c5a871aac4ff4ea28'
	},
	MonteTestCase{
		name:   'checkpoint 53'
		count:  53
		digest: '1d51c1019131b41a076cc603f4a8e56b2f4ee70dba326af30d926827'
	},
	MonteTestCase{
		name:   'checkpoint 54'
		count:  54
		digest: '9789daba3a8e9702d2d0b319878f88b08ebc5876dd5dff6414bf1922'
	},
	MonteTestCase{
		name:   'checkpoint 55'
		count:  55
		digest: '1968789785f1ef61f849bcb29fbc1491c006021f729718e72f29b80d'
	},
	MonteTestCase{
		name:   'checkpoint 56'
		count:  56
		digest: '62dca9550461f8a85e1abca4192a8a55a6e6663ebcda9ba6fb95f10c'
	},
	MonteTestCase{
		name:   'checkpoint 57'
		count:  57
		digest: 'ee190aa251c1a2ae0a376b4c6b6ab3bb09f743fa01eafaab68d170e3'
	},
	MonteTestCase{
		name:   'checkpoint 58'
		count:  58
		digest: '02273be94aaaf4a1d22496821e8abda8c418d3a4c278947c27d6c912'
	},
	MonteTestCase{
		name:   'checkpoint 59'
		count:  59
		digest: '3998a213e392978a38016545a59bd435180da66d2b3da373088f406a'
	},
	MonteTestCase{
		name:   'checkpoint 60'
		count:  60
		digest: '7308f2145d345bdb01c38a9993a0ec81ed5164ed0c6caabfa3b23fea'
	},
	MonteTestCase{
		name:   'checkpoint 61'
		count:  61
		digest: '3ccde61f4734978995b7489bad8c1e6bafe03f7c3886e9b4ef0f1aa0'
	},
	MonteTestCase{
		name:   'checkpoint 62'
		count:  62
		digest: 'cca9745f59f3ae2bbb8d65d31c171aa33960c8c6fa4689bb7e6d2152'
	},
	MonteTestCase{
		name:   'checkpoint 63'
		count:  63
		digest: 'c976de72db46c1a254293af6093c563ce43232077c249584c016ff6f'
	},
	MonteTestCase{
		name:   'checkpoint 64'
		count:  64
		digest: 'f1448af3cfe317aff1470f0a3de7bf533d77dc7f55e8dd790fd57727'
	},
	MonteTestCase{
		name:   'checkpoint 65'
		count:  65
		digest: 'd4be0ccfe4913851c9636ed036c625524e72891c5c0627aae50288ce'
	},
	MonteTestCase{
		name:   'checkpoint 66'
		count:  66
		digest: '6bd99c53693d4e2467ba6094710a6d2f48cc2ae907c4ae28604586a1'
	},
	MonteTestCase{
		name:   'checkpoint 67'
		count:  67
		digest: '2eb4fa0872ede2a378386e40002cb00b4d1c2fca3413b944ed210915'
	},
	MonteTestCase{
		name:   'checkpoint 68'
		count:  68
		digest: '48b624151c9d3a1cc8e9d6665d42d4e640ac91abcd3556a31ff0250c'
	},
	MonteTestCase{
		name:   'checkpoint 69'
		count:  69
		digest: '31159840b7cb040d819ebee1ed0e52d09f5805be523cccc22eeacba9'
	},
	MonteTestCase{
		name:   'checkpoint 70'
		count:  70
		digest: 'f9a67791dcae0aea00f77f8536ddba439e9fcf7e5b1ed827f83818a8'
	},
	MonteTestCase{
		name:   'checkpoint 71'
		count:  71
		digest: 'a5913105fba645ba0df942da96d271a1d5efb923a4f61eb463450ea9'
	},
	MonteTestCase{
		name:   'checkpoint 72'
		count:  72
		digest: '6ece291f81eceaa9eb5a5e228c9924f165b8b10e2cf0e143dd5fe601'
	},
	MonteTestCase{
		name:   'checkpoint 73'
		count:  73
		digest: 'e07ab143f09eb8ad0d381b888adb22229c2e2a8b067e0fd012ef67a7'
	},
	MonteTestCase{
		name:   'checkpoint 74'
		count:  74
		digest: '88a33980be5bc911c1713d5c2bd2e5ecca7fc87879501aefa9722c89'
	},
	MonteTestCase{
		name:   'checkpoint 75'
		count:  75
		digest: 'a709d188da8ee187d91bd17069f785ebb379df013d78844a45b2bfe5'
	},
	MonteTestCase{
		name:   'checkpoint 76'
		count:  76
		digest: '306fa7bd696b3e9841f84d1c861712acba0febddd7a952499b96579e'
	},
	MonteTestCase{
		name:   'checkpoint 77'
		count:  77
		digest: '61341dee2e2869112bba2e1077fb409375f755dcafc1457bf49e0e8e'
	},
	MonteTestCase{
		name:   'checkpoint 78'
		count:  78
		digest: '0959a6e3b727c6213119b9e8411132b5819eb848bec6ebda0b75578a'
	},
	MonteTestCase{
		name:   'checkpoint 79'
		count:  79
		digest: '11cef0312aaedb9d0b26de64656406c8f4c358e6d3db459d364481de'
	},
	MonteTestCase{
		name:   'checkpoint 80'
		count:  80
		digest: '5de71b191eec70e591c22ebe3a5d2973aa3172f1c272e926cc0d4873'
	},
	MonteTestCase{
		name:   'checkpoint 81'
		count:  81
		digest: 'ab218bf4268aec9b41dd2db80622e4c0319cc0de12a60e06d80414ea'
	},
	MonteTestCase{
		name:   'checkpoint 82'
		count:  82
		digest: '5c83874afe6da0443abfbbbf8ceef38f9400b63593ee7a29d467b4f5'
	},
	MonteTestCase{
		name:   'checkpoint 83'
		count:  83
		digest: 'ba0fd01f699a0d00a0dff4c63f6ad19e9530a7ad11fec504e6481816'
	},
	MonteTestCase{
		name:   'checkpoint 84'
		count:  84
		digest: '835ec2c57424baaeed09a7c0c0b6e8bf9d1cec83de4c719846c990fb'
	},
	MonteTestCase{
		name:   'checkpoint 85'
		count:  85
		digest: '64d95f2c92343d8fca6f6914fba8814478850b5d4c2eb227f4ae6fa1'
	},
	MonteTestCase{
		name:   'checkpoint 86'
		count:  86
		digest: 'f8dd5355827ac4bd040fc05ed6cb2914d013f126487a6d5f2c22f767'
	},
	MonteTestCase{
		name:   'checkpoint 87'
		count:  87
		digest: 'be5bbf68d6b99749edefa6b113638ca5cf5fddfd8fcd4d719aeb54b5'
	},
	MonteTestCase{
		name:   'checkpoint 88'
		count:  88
		digest: '3434d03e98d0af69281e7a7ff8301369c5bc6166cd29b83397ad3fd7'
	},
	MonteTestCase{
		name:   'checkpoint 89'
		count:  89
		digest: '747b2a7cfb8c4fef7de0a08499f8b19f37e9161b855a84bd50ef84c5'
	},
	MonteTestCase{
		name:   'checkpoint 90'
		count:  90
		digest: 'c1c1fa2bbb10c5672b040ed0c33d4d93e0fd210d1373fc7fd2312c0c'
	},
	MonteTestCase{
		name:   'checkpoint 91'
		count:  91
		digest: '671f67380b7676ee7c9fbfe71f3807e3575745ec3ae3128420a141fd'
	},
	MonteTestCase{
		name:   'checkpoint 92'
		count:  92
		digest: 'e88394adf710b9764a448abc6d62928b0268c6b119306f3c93d7b6d2'
	},
	MonteTestCase{
		name:   'checkpoint 93'
		count:  93
		digest: '711cc90bfdeed121bd5a8629a9cba6df7bf8df89184ec64ee918cc67'
	},
	MonteTestCase{
		name:   'checkpoint 94'
		count:  94
		digest: '3f63432484eaa1f389d27947a84e256618f9bc81015993cac386887a'
	},
	MonteTestCase{
		name:   'checkpoint 95'
		count:  95
		digest: 'e00e0bf2a32227461230a065bbd2eeb5364277e83a850c53ef5c92e9'
	},
	MonteTestCase{
		name:   'checkpoint 96'
		count:  96
		digest: '1977311cea23a681c83dc58a6863e362bf6c02e30f4c9c4c8439ab4e'
	},
	MonteTestCase{
		name:   'checkpoint 97'
		count:  97
		digest: '2853a64f56c6282de53e30eba9418dd62eccb8c9a662c313b4768265'
	},
	MonteTestCase{
		name:   'checkpoint 98'
		count:  98
		digest: 'ca9d0a2eeb484b9809c3850f166362d893f951f5e93cc7a3c72522e0'
	},
	MonteTestCase{
		name:   'checkpoint 99'
		count:  99
		digest: '27033d2d89329ba9d2a39c0292552a5f1f945c115d5abf2064e93754'
	},
]

fn test_monte_messages() {
	initial_seed := hex.decode(seed)!
	digest_size := initial_seed.len
	last_digest := 2 * digest_size
	mut message := []u8{len: 3 * digest_size}
	// Finalization writes into the last third of the message without resizing it.
	mut latest := unsafe { message[last_digest..] }
	copy(mut latest, initial_seed)
	// The message now owns a copy of the initial seed.
	unsafe { initial_seed.free() }
	mut digest := new224()
	defer {
		// The test owns the digest state and message buffer.
		unsafe {
			digest.free()
			message.free()
		}
	}

	for c in monte_cases {
		copy(mut message[..digest_size], latest)
		copy(mut message[digest_size..last_digest], latest)

		for _ in 0 .. 1000 {
			digest.reset()
			digest.write(message)!
			// The digest has consumed the message. Shift its last two digests down,
			// then write the new digest directly into the vacated slot.
			copy(mut message, message[digest_size..])
			digest.checksum_into(mut latest)
		}

		actual := latest.hex()
		assert actual == c.digest, 'failed ${c.name}'
		// Only the formatted checkpoint string belongs to this iteration.
		unsafe { actual.free() }
	}
}
