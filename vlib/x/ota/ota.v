// OTA (over-the-air) firmware update support: manifest parsing, image download
// and verification, and A/B slot writing with rollback.
module ota

import crypto.ed25519
import crypto.sha256
import encoding.hex
import json2
import net.http
import os
import strconv

const image_file_name = 'image.bin'
// Extra bytes allowed in the response read loop for status line and headers.
const max_download_header_margin = 16 * 1024
const state_file_name = 'state.json'
const state_temp_file_name = 'state.json.tmp'
const previous_file_name = 'previous.bin'
const temp_file_name = 'image.bin.tmp'

// Manifest describes a firmware image published by an update server.
// The `sha256` and `signature` fields are hex encoded; the signature is an
// Ed25519 signature over the SHA-256 digest of the image.
pub struct Manifest {
pub:
	version   string
	url       string
	sha256    string
	signature string
	size      u64
}

// UpdateResult reports what `update` installed.
pub struct UpdateResult {
pub:
	version    string
	image_size int
}

// SlotState is the state of an A/B firmware slot.
pub enum SlotState {
	// active means the image in the slot is the one currently running.
	active
	// pending means a new image was written but has not been marked bootable.
	pending
	// bootable means the new image is verified and will be used on next boot.
	bootable
}

// Slot is a firmware slot that can receive an image, mark it bootable and roll
// back to the previously active image.
pub interface Slot {
mut:
	write_image(data []u8) !
	mark_bootable() !
	rollback() !
}

// FileSlot stores a firmware image and its state in a directory, using
// `image.bin` for the image and `state.json` for the state. It keeps the
// previous image in `previous.bin` so that a failed update can be rolled back.
// It is suitable for tests and simple devices.
pub struct FileSlot {
pub:
	dir string
mut:
	slot_state   SlotState
	rolling_back bool
}

struct SlotStateFile {
	state        string
	rolling_back bool
}

// parse_manifest parses and validates a JSON manifest. The version, url,
// sha256, signature and size fields are all required, and the digest and
// signature must be hex encoded with the right length.
pub fn parse_manifest(text string) !Manifest {
	manifest := json2.decode[Manifest](text, json2.DecoderOptions{}) or {
		return error('ota: manifest is not valid JSON: ${err.msg()}')
	}
	if manifest.version == '' {
		return error('ota: manifest is missing the version field')
	}
	if manifest.url == '' {
		return error('ota: manifest is missing the url field')
	}
	if manifest.size == 0 {
		return error('ota: manifest size must be greater than zero')
	}
	if manifest.sha256.len != 64 {
		return error('ota: manifest sha256 must be 64 hex characters')
	}
	_ := hex.decode(manifest.sha256) or {
		return error('ota: manifest sha256 is not valid hex')
	}
	if manifest.signature.len != 128 {
		return error('ota: manifest signature must be 128 hex characters')
	}
	_ := hex.decode(manifest.signature) or {
		return error('ota: manifest signature is not valid hex')
	}
	return manifest
}

// download_image downloads a firmware image from `url` and returns its bytes.
// `expected_size` is the size declared by the manifest: a response whose
// Content-Length exceeds it is rejected, and the body read is capped at
// `expected_size + 1` bytes so a malicious server cannot exhaust memory before
// the size is verified.
pub fn download_image(url string, expected_size u64) ![]u8 {
	if expected_size == 0 {
		return error('ota: expected image size must be greater than zero')
	}
	if expected_size > u64(max_int) {
		return error('ota: image size ${expected_size} exceeds supported limit')
	}
	// One extra byte makes an oversized body distinguishable from a truncated one
	// even when the server omits Content-Length.
	body_limit := i64(expected_size) + 1
	response := http.fetch(
		method:               .get
		url:                  url
		stop_copying_limit:   body_limit
		stop_receiving_limit: body_limit + max_download_header_margin
	)!
	if response.status_code != 200 {
		return error('ota: failed to download image from ${url}: HTTP ${response.status_code} ${response.status_msg}')
	}
	if declared := response.header.get(.content_length) {
		declared_size := strconv.atou64(declared) or {
			return error('ota: invalid Content-Length in image response: ${declared}')
		}
		if declared_size > expected_size {
			return error('ota: image download exceeds declared size ${expected_size} bytes (Content-Length: ${declared_size})')
		}
	}
	if u64(response.body.len) > expected_size {
		return error('ota: image download exceeds declared size ${expected_size} bytes')
	}
	if u64(response.body.len) != expected_size {
		return error('ota: image size mismatch: expected ${expected_size} bytes, got ${response.body.len}')
	}
	return response.body.bytes()
}

// verify_image checks the image size and SHA-256 digest against the manifest,
// then verifies the manifest's Ed25519 signature over the digest with
// `public_key`. A size mismatch, a digest mismatch and an invalid signature
// produce distinct errors.
pub fn verify_image(image []u8, manifest Manifest, public_key []u8) ! {
	if u64(image.len) != manifest.size {
		return error('ota: image size mismatch: expected ${manifest.size} bytes, got ${image.len}')
	}
	expected_digest := hex.decode(manifest.sha256) or {
		return error('ota: manifest sha256 is not valid hex')
	}
	digest := sha256.sum(image)
	if digest != expected_digest {
		return error('ota: image digest mismatch')
	}
	if public_key.len != ed25519.public_key_size {
		return error('ota: invalid public key length: ${public_key.len}, expected ${ed25519.public_key_size}')
	}
	signature := hex.decode(manifest.signature) or {
		return error('ota: manifest signature is not valid hex')
	}
	valid := ed25519.verify(ed25519.PublicKey(public_key), digest, signature) or {
		return error('ota: image signature is invalid')
	}
	if !valid {
		return error('ota: image signature is invalid')
	}
}

// update fetches the manifest at `manifest_url`, downloads and verifies its
// image, writes it to `slot` and marks it bootable. If writing or marking the
// image fails, the slot is rolled back and the original error is returned.
pub fn update(manifest_url string, public_key []u8, mut slot Slot) !UpdateResult {
	manifest := parse_manifest(fetch_text(manifest_url)!)!
	image := download_image(manifest.url, manifest.size)!
	verify_image(image, manifest, public_key)!
	slot.write_image(image) or { return rollback_after_failure(mut slot, err) }
	slot.mark_bootable() or { return rollback_after_failure(mut slot, err) }
	return UpdateResult{
		version:    manifest.version
		image_size: image.len
	}
}

// rollback_after_failure rolls the slot back and folds a rollback error into
// the message of the original failure, so a failed restore is never silent.
fn rollback_after_failure(mut slot Slot, failure IError) IError {
	mut rollback_error := ''
	slot.rollback() or { rollback_error = err.msg() }
	if rollback_error != '' {
		return error('${failure.msg()}; rollback failed: ${rollback_error}')
	}
	return failure
}

fn fetch_text(url string) !string {
	response := http.get(url)!
	if response.status_code != 200 {
		return error('ota: failed to fetch ${url}: HTTP ${response.status_code} ${response.status_msg}')
	}
	return response.body
}

// new_file_slot opens (or creates) a FileSlot in `dir`, restoring its state
// from `state.json` and resuming interrupted rollbacks or incomplete first writes.
pub fn new_file_slot(dir string) !FileSlot {
	os.mkdir_all(dir)!
	mut slot := FileSlot{
		dir:        dir
		slot_state: .active
	}
	state_path := os.join_path(dir, state_file_name)
	if os.exists(state_path) {
		slot.slot_state, slot.rolling_back = read_slot_state(state_path)!
		// A first write can stop after saving pending but before installing
		// image.bin. Discard any partial temporary file in that case.
		missing := !os.exists(os.join_path(dir, image_file_name))
		if slot.rolling_back || (slot.slot_state == .pending && missing) {
			slot.rollback()!
		} else if slot.slot_state == .bootable && missing {
			return error('ota: slot state is ${slot.slot_state} but ${image_file_name} is missing')
		}
	} else {
		slot.save_state(.active)!
	}
	return slot
}

// state returns the current state of the slot.
pub fn (slot &FileSlot) state() SlotState {
	return slot.slot_state
}

// read_image returns the image currently stored in the slot.
pub fn (slot &FileSlot) read_image() ![]u8 {
	return os.read_file(os.join_path(slot.dir, image_file_name))!.bytes()
}

// write_image stores `data` as the pending image, keeping the current image
// for a later rollback.
pub fn (mut slot FileSlot) write_image(data []u8) ! {
	if slot.rolling_back {
		return error('ota: complete the interrupted rollback first')
	}
	if data.len == 0 {
		return error('ota: refusing to write an empty image')
	}
	image_path := os.join_path(slot.dir, image_file_name)
	previous_path := os.join_path(slot.dir, previous_file_name)
	// Only the active image is worth keeping: a second write before the
	// pending image is confirmed must still roll back to the active one.
	if os.exists(image_path) && slot.slot_state == .active {
		backup := previous_path + '.tmp'
		defer { os.rm(backup) or {} }
		slot.check_step('backup_copy')!
		os.cp(image_path, backup)!
		slot.check_step('backup_rename')!
		os.rename(backup, previous_path)!
	}
	// Record the pending state before replacing the image. If the write below
	// fails, the active image and its backup are still on disk and a rollback can
	// restore them; the reverse order would leave a new, unverified image that
	// the persisted active state claims is already running.
	active_state := slot.slot_state
	slot.save_state(.pending)!
	slot.store_pending_image(data) or {
		write_error := err
		slot.save_state(active_state) or {
			return error('${write_error.msg()}; could not restore slot state: ${err.msg()}')
		}
		return write_error
	}
}

fn (mut slot FileSlot) store_pending_image(data []u8) ! {
	image_path := os.join_path(slot.dir, image_file_name)
	temp_path := os.join_path(slot.dir, temp_file_name)
	defer { os.rm(temp_path) or {} }
	slot.check_step('image_write')!
	os.write_file(temp_path, data.bytestr())!
	slot.check_step('image_replace')!
	os.rename(temp_path, image_path)!
}

// check_step fails when a test injected a failure for `step` through
// V_OTA_FAIL_AT. It compiles to nothing outside test builds.
fn (slot &FileSlot) check_step(step string) ! {
	$if test {
		if os.getenv('V_OTA_FAIL_AT') == step {
			return error('ota: injected failure at ${step}')
		}
	}
}

// mark_bootable marks the pending image as bootable.
pub fn (mut slot FileSlot) mark_bootable() ! {
	if slot.rolling_back {
		return error('ota: complete the interrupted rollback first')
	}
	if slot.slot_state == .active {
		return error('ota: no pending image to mark bootable')
	}
	slot.save_state(.bootable)!
}

// activate confirms the bootable image and discards the previous one.
pub fn (mut slot FileSlot) activate() ! {
	if slot.slot_state != .bootable {
		return error('ota: no bootable image to activate')
	}
	// Commit the active state before deleting the backup: an interruption between
	// the two steps leaves a harmless stale backup, never an active-sounding
	// state whose backup is already gone.
	slot.save_state(.active)!
	previous_path := os.join_path(slot.dir, previous_file_name)
	if os.exists(previous_path) {
		slot.check_step('activate_remove_backup')!
		os.rm(previous_path)!
	}
}

// rollback restores the previously active image. It can be retried after a
// failure, even when the process stopped after replacing the image.
pub fn (mut slot FileSlot) rollback() ! {
	if slot.slot_state != .active {
		slot.check_step('rollback_restore')!
		if !slot.rolling_back {
			// A restart must finish restoring the image before it can be activated.
			slot.commit_state(.pending, true)!
		}
		slot.check_step('rollback_started')!
		image_path := os.join_path(slot.dir, image_file_name)
		previous_path := os.join_path(slot.dir, previous_file_name)
		if os.exists(previous_path) {
			// Retain the backup until the final state commit. Moving it directly
			// would make a retry indistinguishable from an initially empty slot.
			temp_path := os.join_path(slot.dir, temp_file_name)
			defer { os.rm(temp_path) or {} }
			os.cp(previous_path, temp_path)!
			os.rename(temp_path, image_path)!
		} else if os.exists(image_path) {
			os.rm(image_path)!
		}
		slot.check_step('rollback_restored')!
		slot.save_state(.active)!
		if os.exists(previous_path) {
			os.rm(previous_path)!
		}
	}
	temp_path := os.join_path(slot.dir, temp_file_name)
	if os.exists(temp_path) {
		os.rm(temp_path)!
	}
}

// save_state persists the slot state. The state file is replaced atomically so
// an interrupted or failed write cannot leave a truncated state behind.
// Publish the new state in memory only after persistence succeeds, so a failed
// transition can be retried using the same FileSlot.
fn (mut slot FileSlot) save_state(next SlotState) ! {
	slot.commit_state(next, false)!
}

fn (mut slot FileSlot) commit_state(next SlotState, rolling_back bool) ! {
	state_path := os.join_path(slot.dir, state_file_name)
	temp_path := os.join_path(slot.dir, state_temp_file_name)
	slot.check_step('state_write')!
	os.write_file(temp_path, '{"state":"${next}","rolling_back":${rolling_back}}')!
	slot.check_step('state_commit')!
	os.rename(temp_path, state_path)!
	slot.slot_state = next
	slot.rolling_back = rolling_back
}

fn read_slot_state(path string) !(SlotState, bool) {
	text := os.read_file(path)!
	stored := json2.decode[SlotStateFile](text, json2.DecoderOptions{})!
	if stored.rolling_back && stored.state != 'pending' {
		return error('ota: invalid slot state during rollback')
	}
	match stored.state {
		'active' {
			return SlotState.active, stored.rolling_back
		}
		'pending' {
			return SlotState.pending, stored.rolling_back
		}
		'bootable' {
			return SlotState.bootable, stored.rolling_back
		}
		else {
			return error('ota: unknown slot state: ${stored.state}')
		}
	}
}
