module ota

import crypto.ed25519
import crypto.sha256
import net
import os

// seeded_key_pair derives a deterministic Ed25519 key pair from `seed_byte`.
fn seeded_key_pair(seed_byte u8) (ed25519.PublicKey, ed25519.PrivateKey) {
	mut seed := []u8{len: ed25519.seed_size}
	for i in 0 .. seed.len {
		seed[i] = seed_byte + u8(i)
	}
	private_key := ed25519.new_key_from_seed(seed)
	return private_key.public_key(), private_key
}

fn sample_image() []u8 {
	return []u8{len: 128, init: u8(index)}
}

fn signed_parts(image []u8, private_key ed25519.PrivateKey) (string, string) {
	digest := sha256.sum(image)
	signature := private_key.sign(digest) or { panic(err) }
	return digest.hex(), signature.hex()
}

fn signed_manifest(image []u8, url string, private_key ed25519.PrivateKey) string {
	digest, signature := signed_parts(image, private_key)
	return manifest_text(url, digest, signature, image.len)
}

fn manifest_text(url string, digest string, signature string, size int) string {
	return '{"version":"2.1.0","url":"${url}","sha256":"${digest}","signature":"${signature}","size":${size}}'
}

fn expect_manifest_error(text string, fragment string) {
	parse_manifest(text) or {
		assert err.msg().contains(fragment), 'expected "${fragment}" in "${err.msg()}"'
		return
	}
	assert false, 'expected parse_manifest to fail for: ${text}'
}

fn expect_verify_error(image []u8, manifest Manifest, public_key []u8, fragment string) {
	verify_image(image, manifest, public_key) or {
		assert err.msg().contains(fragment), 'expected "${fragment}" in "${err.msg()}"'
		return
	}
	assert false, 'expected verify_image to fail with "${fragment}"'
}

fn temp_slot_dir(name string) string {
	dir := os.join_path(os.temp_dir(), 'v_ota_${os.getpid()}_${name}')
	os.rmdir_all(dir) or {}
	return dir
}

fn prepare_active_slot(dir string) !FileSlot {
	mut slot := new_file_slot(dir)!
	slot.write_image('old firmware'.bytes())!
	slot.mark_bootable()!
	slot.activate()!
	return slot
}

fn http_response(status string, body string) string {
	return 'HTTP/1.1 ${status}\r\nContent-Type: application/octet-stream\r\nContent-Length: ${body.len}\r\nConnection: close\r\n\r\n${body}'
}

fn http_ok(body string) string {
	return http_response('200 OK', body)
}

fn http_ok_without_content_length(body string) string {
	return 'HTTP/1.1 200 OK\r\nContent-Type: application/octet-stream\r\nConnection: close\r\n\r\n${body}'
}

// serve_responses answers `responses.len` sequential HTTP requests, one
// response per connection, then exits.
fn serve_responses(mut listener net.TcpListener, responses []string) {
	for response in responses {
		mut conn := listener.accept() or { return }
		mut buf := []u8{len: 4096}
		for {
			n := conn.read(mut buf) or { break }
			if n <= 0 || buf[..n].bytestr().contains('\r\n\r\n') {
				break
			}
		}
		conn.write_string(response) or {}
		conn.close() or {}
	}
}

struct SignedSample {
	image      []u8
	public_key ed25519.PublicKey
	manifest   Manifest
}

const signed_sample = make_signed_sample()

fn make_signed_sample() SignedSample {
	image := sample_image()
	public_key, private_key := seeded_key_pair(1)
	digest, signature := signed_parts(image, private_key)
	return SignedSample{
		image:      image
		public_key: public_key
		manifest:   Manifest{
			version:   '1.0.0'
			url:       'http://example.com/fw.bin'
			sha256:    digest
			signature: signature
			size:      u64(image.len)
		}
	}
}

fn update_from_test_server(served_image []u8, public_key ed25519.PublicKey, mut slot Slot) !UpdateResult {
	mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
	defer {
		listener.close() or {}
	}
	port := listener.addr()!.port()!
	image_url := 'http://127.0.0.1:${port}/image.bin'
	manifest := signed_sample.manifest
	text := manifest_text(image_url, manifest.sha256, manifest.signature, signed_sample.image.len)
	spawn serve_responses(mut listener, [http_ok(text), http_ok(served_image.bytestr())])
	return update('http://127.0.0.1:${port}/manifest.json', public_key, mut slot)!
}

fn test_parse_manifest_accepts_a_valid_manifest() ! {
	image := sample_image()
	_, private_key := seeded_key_pair(1)
	manifest := parse_manifest(signed_manifest(image, 'http://example.com/fw.bin', private_key))!
	assert manifest.version == '2.1.0'
	assert manifest.url == 'http://example.com/fw.bin'
	assert manifest.sha256 == sha256.sum(image).hex()
	assert manifest.size == u64(image.len)
}

fn test_parse_manifest_rejects_invalid_json() {
	expect_manifest_error('{', 'not valid JSON')
}

fn test_parse_manifest_rejects_missing_fields() {
	image := sample_image()
	_, private_key := seeded_key_pair(1)
	valid := signed_manifest(image, 'http://example.com/fw.bin', private_key)
	expect_manifest_error(valid.replace('"version":"2.1.0",', ''), 'version')
	expect_manifest_error(valid.replace('"url":"http://example.com/fw.bin",', ''), 'url')
	expect_manifest_error(valid.replace('"size":${image.len}', '"size":0'), 'size')
}

fn test_parse_manifest_rejects_invalid_hex() {
	image := sample_image()
	_, private_key := seeded_key_pair(1)
	valid := signed_manifest(image, 'http://example.com/fw.bin', private_key)
	digest, signature := signed_parts(image, private_key)
	expect_manifest_error(valid.replace(digest, 'abcd'), 'sha256 must be 64 hex')
	expect_manifest_error(valid.replace(digest, 'z'.repeat(64)), 'sha256 is not valid hex')
	expect_manifest_error(valid.replace(signature, 'abcd'), 'signature must be 128 hex')
	expect_manifest_error(valid.replace(signature, 'z'.repeat(128)), 'signature is not valid hex')
}

fn test_verify_image_accepts_a_valid_signature() ! {
	verify_image(signed_sample.image, signed_sample.manifest, signed_sample.public_key)!
}

fn test_verify_image_rejects_size_mismatch() {
	expect_verify_error(signed_sample.image[..signed_sample.image.len - 1], signed_sample.manifest, signed_sample.public_key, 'size mismatch')
}

fn test_verify_image_rejects_digest_mismatch() {
	mut tampered := signed_sample.image.clone()
	tampered[3] ^= 0xff
	expect_verify_error(tampered, signed_sample.manifest, signed_sample.public_key, 'digest mismatch')
}

fn test_verify_image_rejects_bad_signature() {
	other_public_key, _ := seeded_key_pair(99)
	expect_verify_error(signed_sample.image, signed_sample.manifest, other_public_key, 'signature is invalid')
}

fn test_update_happy_path() ! {
	dir := temp_slot_dir('happy')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut slot := new_file_slot(dir)!
	result := update_from_test_server(signed_sample.image, signed_sample.public_key, mut slot)!
	assert result.version == '2.1.0'
	assert result.image_size == signed_sample.image.len
	assert slot.state() == .bootable
	assert slot.read_image()! == signed_sample.image
	// The state is persisted, so a reopened slot sees the same image.
	reopened := new_file_slot(dir)!
	assert reopened.state() == .bootable
	assert reopened.read_image()! == signed_sample.image
}

fn test_update_rejects_tampered_image() ! {
	dir := temp_slot_dir('tampered')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut slot := prepare_active_slot(dir)!
	mut tampered := signed_sample.image.clone()
	tampered[7] ^= 0xff
	mut err_msg := ''
	update_from_test_server(tampered, signed_sample.public_key, mut slot) or {
		err_msg = err.msg()
	}
	assert err_msg.contains('digest mismatch'), err_msg
	assert slot.state() == .active
	assert slot.read_image()! == 'old firmware'.bytes()
}

fn test_update_rejects_wrong_key() ! {
	dir := temp_slot_dir('wrong_key')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut slot := prepare_active_slot(dir)!
	other_public_key, _ := seeded_key_pair(99)
	mut err_msg := ''
	update_from_test_server(signed_sample.image, other_public_key, mut slot) or {
		err_msg = err.msg()
	}
	assert err_msg.contains('signature is invalid'), err_msg
	assert slot.state() == .active
	assert slot.read_image()! == 'old firmware'.bytes()
}

fn test_update_rejects_oversized_download() ! {
	manifest := signed_sample.manifest
	oversized := []u8{len: 4096, init: u8(index)}
	for i, make_response in [http_ok, http_ok_without_content_length] {
		dir := temp_slot_dir('oversized_${i}')
		defer { os.rmdir_all(dir) or {} }
		mut slot := prepare_active_slot(dir)!
		mut listener := net.listen_tcp(.ip, '127.0.0.1:0')!
		defer { listener.close() or {} }
		port := listener.addr()!.port()!
		image_url := 'http://127.0.0.1:${port}/image.bin'
		text := manifest_text(image_url, manifest.sha256, manifest.signature,
			signed_sample.image.len)
		spawn serve_responses(mut listener, [http_ok(text), make_response(oversized.bytestr())])
		mut err_msg := ''
		update('http://127.0.0.1:${port}/manifest.json', signed_sample.public_key, mut slot) or {
			err_msg = err.msg()
		}
		assert err_msg.contains('exceeds'), err_msg
		assert slot.state() == .active
		assert slot.read_image()! == expected_old_firmware
	}
}

fn test_update_rejects_truncated_download() ! {
	dir := temp_slot_dir('truncated')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut slot := prepare_active_slot(dir)!
	truncated := signed_sample.image[..signed_sample.image.len - 5]
	mut err_msg := ''
	update_from_test_server(truncated, signed_sample.public_key, mut slot) or {
		err_msg = err.msg()
	}
	assert err_msg.contains('size mismatch'), err_msg
	assert slot.state() == .active
	assert slot.read_image()! == 'old firmware'.bytes()
}

struct FailingSlot {
mut:
	rolled_back bool
}

fn (mut slot FailingSlot) write_image(_ []u8) ! {
	return error('disk full')
}

fn (mut slot FailingSlot) mark_bootable() ! {}

fn (mut slot FailingSlot) rollback() ! {
	slot.rolled_back = true
}

fn test_update_rolls_back_on_write_failure() ! {
	mut failing := FailingSlot{}
	mut err_msg := ''
	update_from_test_server(signed_sample.image, signed_sample.public_key, mut failing) or {
		err_msg = err.msg()
	}
	assert err_msg.contains('disk full'), err_msg
	assert failing.rolled_back
}

fn test_file_slot_state_transitions() ! {
	dir := temp_slot_dir('transitions')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut slot := new_file_slot(dir)!
	assert slot.state() == .active
	slot.mark_bootable() or { assert err.msg().contains('no pending image') }
	first := []u8{len: 32, init: u8(index + 1)}
	slot.write_image(first)!
	assert slot.state() == .pending
	assert slot.read_image()! == first
	slot.mark_bootable()!
	assert slot.state() == .bootable
	reopened := new_file_slot(dir)!
	assert reopened.state() == .bootable
	assert reopened.read_image()! == first
	slot.activate()!
	assert slot.state() == .active
}

fn test_file_slot_rollback() ! {
	dir := temp_slot_dir('rollback')
	defer {
		os.rmdir_all(dir) or {}
	}
	mut slot := new_file_slot(dir)!
	// Rolling back an untouched slot is a no-op.
	slot.rollback()!
	assert slot.state() == .active
	first := []u8{len: 16, init: u8(index + 10)}
	slot.write_image(first)!
	slot.mark_bootable()!
	slot.activate()!
	second := []u8{len: 24, init: u8(index + 100)}
	slot.write_image(second)!
	assert slot.read_image()! == second
	slot.rollback()!
	assert slot.state() == .active
	assert slot.read_image()! == first
}

fn test_rollback_preserves_active_image_after_failed_backup() ! {
	dir := temp_slot_dir('failed-backup')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	os.write_file(os.join_path(dir, previous_file_name), 'partial')!
	slot.rollback()!
	assert slot.read_image()! == 'old firmware'.bytes()
}

const expected_old_firmware = 'old firmware'.bytes()
const first_firmware = 'first firmware'.bytes()
const new_firmware = 'new firmware'.bytes()
const next_firmware = 'next firmware'.bytes()

fn test_write_image_keeps_active_bytes_when_backup_copy_fails() ! {
	dir := temp_slot_dir('backup-copy-fail')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	os.setenv('V_OTA_FAIL_AT', 'backup_copy', true)
	defer { os.unsetenv('V_OTA_FAIL_AT') }
	mut err_msg := ''
	slot.write_image(new_firmware) or { err_msg = err.msg() }
	assert err_msg.contains('injected failure at backup_copy'), err_msg
	reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert reopened.read_image()! == expected_old_firmware
}

fn test_write_image_keeps_active_bytes_when_backup_rename_fails() ! {
	dir := temp_slot_dir('backup-rename-fail')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	os.setenv('V_OTA_FAIL_AT', 'backup_rename', true)
	defer { os.unsetenv('V_OTA_FAIL_AT') }
	mut err_msg := ''
	slot.write_image(new_firmware) or { err_msg = err.msg() }
	assert err_msg.contains('injected failure at backup_rename'), err_msg
	reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert reopened.read_image()! == expected_old_firmware
}

fn test_write_image_keeps_active_bytes_when_state_write_fails() ! {
	dir := temp_slot_dir('state-fail')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	os.setenv('V_OTA_FAIL_AT', 'state_write', true)
	defer { os.unsetenv('V_OTA_FAIL_AT') }
	mut err_msg := ''
	slot.write_image(new_firmware) or { err_msg = err.msg() }
	assert err_msg.contains('injected failure at state_write'), err_msg
	assert slot.state() == .active
	reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert reopened.read_image()! == expected_old_firmware
}

fn test_write_image_keeps_active_bytes_when_image_write_fails() ! {
	dir := temp_slot_dir('image-write-fail')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	os.setenv('V_OTA_FAIL_AT', 'image_write', true)
	defer { os.unsetenv('V_OTA_FAIL_AT') }
	mut err_msg := ''
	slot.write_image(new_firmware) or { err_msg = err.msg() }
	assert err_msg.contains('injected failure at image_write'), err_msg
	assert slot.state() == .active
	reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert reopened.read_image()! == expected_old_firmware
}

fn test_write_image_keeps_active_bytes_when_image_replace_fails() ! {
	dir := temp_slot_dir('image-replace-fail')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	os.setenv('V_OTA_FAIL_AT', 'image_replace', true)
	defer { os.unsetenv('V_OTA_FAIL_AT') }
	mut err_msg := ''
	slot.write_image(new_firmware) or { err_msg = err.msg() }
	assert err_msg.contains('injected failure at image_replace'), err_msg
	assert slot.state() == .active
	reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert reopened.read_image()! == expected_old_firmware
}

fn test_activate_commits_state_before_removing_the_backup() ! {
	dir := temp_slot_dir('activate-backup')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	slot.write_image(next_firmware)!
	slot.mark_bootable()!
	os.setenv('V_OTA_FAIL_AT', 'activate_remove_backup', true)
	defer { os.unsetenv('V_OTA_FAIL_AT') }
	slot.activate() or {}
	reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert reopened.read_image()! == 'next firmware'.bytes()
}

struct FailingRollbackSlot {
mut:
	rolled_back bool
}

fn (mut slot FailingRollbackSlot) write_image(_ []u8) ! {
	return error('disk full')
}

fn (mut slot FailingRollbackSlot) mark_bootable() ! {}

fn (mut slot FailingRollbackSlot) rollback() ! {
	slot.rolled_back = true
	return error('backup missing')
}

fn test_update_surfaces_rollback_failure() ! {
	mut failing := FailingRollbackSlot{}
	mut err_msg := ''
	update_from_test_server(signed_sample.image, signed_sample.public_key, mut failing) or {
		err_msg = err.msg()
	}
	assert failing.rolled_back
	assert err_msg.contains('disk full'), err_msg
	assert err_msg.contains('rollback failed: backup missing'), err_msg
}

fn test_failed_mark_bootable_preserves_pending_state() ! {
	for step in ['state_write', 'state_commit'] {
		dir := temp_slot_dir('mark_' + step)
		defer { os.rmdir_all(dir) or {} }
		mut slot := prepare_active_slot(dir)!
		slot.write_image(next_firmware)!
		os.setenv('V_OTA_FAIL_AT', step, true)
		mut msg := ''
		slot.mark_bootable() or { msg = err.msg() }
		os.unsetenv('V_OTA_FAIL_AT')
		assert msg.contains('injected failure at ' + step), msg
		assert slot.state() == .pending
		assert new_file_slot(dir)!.state() == .pending
		slot.mark_bootable()!
		assert slot.state() == .bootable
		assert new_file_slot(dir)!.state() == .bootable
	}
}

fn test_failed_rollback_preserves_retry_on_same_slot() ! {
	for step in ['state_write', 'state_commit', 'rollback_restore'] {
		dir := temp_slot_dir('rollback_' + step)
		defer { os.rmdir_all(dir) or {} }
		mut slot := prepare_active_slot(dir)!
		slot.write_image(next_firmware)!
		os.setenv('V_OTA_FAIL_AT', step, true)
		mut msg := ''
		slot.rollback() or { msg = err.msg() }
		os.unsetenv('V_OTA_FAIL_AT')
		assert msg.contains('injected failure at ' + step), msg
		assert slot.state() == .pending
		assert new_file_slot(dir)!.state() == .pending
		slot.rollback()!
		assert slot.state() == .active
		reopened := new_file_slot(dir)!
		assert reopened.state() == .active
		assert reopened.read_image()! == expected_old_firmware
	}
}

fn test_reopen_resumes_interrupted_rollback() ! {
	for step in ['rollback_started', 'rollback_restored'] {
		for with_backup in [true, false] {
			dir := temp_slot_dir('${step}_${with_backup}')
			defer { os.rmdir_all(dir) or {} }
			mut slot := if with_backup { prepare_active_slot(dir)! } else { new_file_slot(dir)! }
			slot.write_image(next_firmware)!
			slot.mark_bootable()!
			os.setenv('V_OTA_FAIL_AT', step, true)
			mut msg := ''
			slot.rollback() or { msg = err.msg() }
			os.unsetenv('V_OTA_FAIL_AT')
			assert msg.contains('injected failure at ' + step), msg
			assert slot.state() == .pending
			mut mark_error := ''
			slot.mark_bootable() or { mark_error = err.msg() }
			assert mark_error.contains('rollback'), mark_error
			mut reopened := new_file_slot(dir)!
			assert reopened.state() == .active
			reopened.rollback()!
			if with_backup {
				assert reopened.read_image()! == expected_old_firmware
			} else {
				assert !os.exists(os.join_path(dir, image_file_name))
			}
			assert new_file_slot(dir)!.state() == .active
		}
	}
}

fn test_retry_after_restoring_image_but_failing_final_commit() ! {
	dir := temp_slot_dir('rollback_final_commit')
	defer { os.rmdir_all(dir) or {} }
	mut slot := prepare_active_slot(dir)!
	slot.write_image(next_firmware)!
	for step in ['rollback_started', 'state_commit'] {
		os.setenv('V_OTA_FAIL_AT', step, true)
		mut msg := ''
		slot.rollback() or { msg = err.msg() }
		os.unsetenv('V_OTA_FAIL_AT')
		assert msg.contains('injected failure at ' + step), msg
		assert slot.state() == .pending
	}
	assert slot.read_image()! == expected_old_firmware
	assert os.exists(os.join_path(dir, previous_file_name))
	slot.rollback()!
	assert slot.state() == .active
	assert slot.read_image()! == expected_old_firmware
	assert !os.exists(os.join_path(dir, previous_file_name))
}

fn test_reopen_after_interrupted_first_write() ! {
	dir := temp_slot_dir('first_write')
	defer { os.rmdir_all(dir) or {} }
	mut slot := new_file_slot(dir)!
	// A first write records pending before atomically installing image.bin.
	slot.save_state(.pending)!
	os.write_file(os.join_path(dir, temp_file_name), 'incomplete')!
	mut reopened := new_file_slot(dir)!
	assert reopened.state() == .active
	assert !os.exists(os.join_path(dir, temp_file_name))
	assert !os.exists(os.join_path(dir, image_file_name))
	reopened.write_image(first_firmware)!
	reopened.mark_bootable()!
	assert reopened.read_image()! == 'first firmware'.bytes()
}

fn test_missing_bootable_image_is_still_an_error() ! {
	dir := temp_slot_dir('missing_bootable')
	defer { os.rmdir_all(dir) or {} }
	mut slot := new_file_slot(dir)!
	slot.write_image(first_firmware)!
	slot.mark_bootable()!
	os.rm(os.join_path(dir, image_file_name))!
	new_file_slot(dir) or {
		assert err.msg().contains('image.bin is missing'), err.msg()
		return
	}
	assert false, 'expected an error for a missing bootable image'
}
