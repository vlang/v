module chacha20poly1305

import encoding.hex
import json2
import os

struct WycheproofFile {
	number_of_tests int               @[json: 'numberOfTests']
	groups          []WycheproofGroup @[json: 'testGroups']
}

struct WycheproofGroup {
	iv_size int @[json: 'ivSize']
	tests   []WycheproofCase
}

struct WycheproofCase {
	id     int @[json: 'tcId']
	key    string
	iv     string
	aad    string
	msg    string
	ct     string
	tag    string
	result string
}

// run_wycheproof runs every vector in `name`, for the nonce size that the file is about, and
// returns how many were valid and how many were not.
fn run_wycheproof(name string, nonce_len int) !(int, int) {
	path := os.join_path(os.dir(@FILE), 'testdata', name)
	file := json2.decode[WycheproofFile](os.read_file(path)!)!
	mut valid := 0
	mut invalid := 0
	for group in file.groups {
		for t in group.tests {
			key := hex.decode(t.key)!
			nonce := hex.decode(t.iv)!
			ad := hex.decode(t.aad)!
			msg := hex.decode(t.msg)!
			mut sealed := hex.decode(t.ct)!
			sealed << hex.decode(t.tag)!
			c := new(key, nonce_len)!
			if t.result == 'valid' {
				valid++
				assert encrypt(msg, key, nonce, ad)! == sealed, '${name} ${t.id}'
				assert decrypt(sealed, key, nonce, ad)! == msg, '${name} ${t.id}'
				assert c.encrypt(msg, nonce, ad)! == sealed, '${name} ${t.id}'
				assert c.decrypt(sealed, nonce, ad)! == msg, '${name} ${t.id}'
				continue
			}
			assert t.result == 'invalid', '${name} ${t.id}'
			invalid++
			if _ := decrypt(sealed, key, nonce, ad) {
				assert false, '${name} ${t.id}: decrypted an invalid message'
			}
			if _ := c.decrypt(sealed, nonce, ad) {
				assert false, '${name} ${t.id}: decrypted an invalid message'
			}
			if group.iv_size != nonce_len * 8 {
				if _ := c.encrypt(msg, nonce, ad) {
					assert false, '${name} ${t.id}: accepted a nonce of ${nonce.len} bytes'
				}
			}
		}
	}
	assert valid + invalid == file.number_of_tests
	return valid, invalid
}

fn test_wycheproof_chacha20_poly1305() ! {
	valid, invalid := run_wycheproof('chacha20_poly1305_test.json', nonce_size)!
	assert valid == 256
	assert invalid == 69
}

fn test_wycheproof_xchacha20_poly1305() ! {
	valid, invalid := run_wycheproof('xchacha20_poly1305_test.json', x_nonce_size)!
	assert valid == 246
	assert invalid == 69
}
