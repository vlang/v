// OTA (over-the-air) firmware update support: manifest parsing, image download
// and verification, and A/B slot writing with rollback.
module ota

import crypto.ed25519
import crypto.sha256
import encoding.hex
import json2
import net.http
import os

const image_file_name = 'image.bin'
const state_file_name = 'state.json'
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
	slot_state SlotState
}

struct SlotStateFile {
	state string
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
pub fn download_image(url string) ![]u8 {
	response := http.get(url)!
	if response.status_code != 200 {
		return error('ota: failed to download image from ${url}: HTTP ${response.status_code} ${response.status_msg}')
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
	image := download_image(manifest.url)!
	verify_image(image, manifest, public_key)!
	slot.write_image(image) or {
		write_error := err
		slot.rollback() or {}
		return write_error
	}
	slot.mark_bootable() or {
		boot_error := err
		slot.rollback() or {}
		return boot_error
	}
	return UpdateResult{
		version:    manifest.version
		image_size: image.len
	}
}

fn fetch_text(url string) !string {
	response := http.get(url)!
	if response.status_code != 200 {
		return error('ota: failed to fetch ${url}: HTTP ${response.status_code} ${response.status_msg}')
	}
	return response.body
}

// new_file_slot opens (or creates) a FileSlot in `dir`, restoring its state
// from `state.json` when the directory already holds a slot.
pub fn new_file_slot(dir string) !FileSlot {
	os.mkdir_all(dir)!
	mut slot := FileSlot{
		dir:        dir
		slot_state: .active
	}
	state_path := os.join_path(dir, state_file_name)
	if os.exists(state_path) {
		slot.slot_state = read_slot_state(state_path)!
		if slot.slot_state != .active && !os.exists(os.join_path(dir, image_file_name)) {
			return error('ota: slot state is ${slot.slot_state} but ${image_file_name} is missing')
		}
	} else {
		slot.save_state()!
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
		os.cp(image_path, backup)!
		os.mv(backup, previous_path)!
	}
	temp_path := os.join_path(slot.dir, temp_file_name)
	os.write_file(temp_path, data.bytestr())!
	os.mv(temp_path, image_path)!
	slot.slot_state = .pending
	slot.save_state()!
}

// mark_bootable marks the pending image as bootable.
pub fn (mut slot FileSlot) mark_bootable() ! {
	if slot.slot_state == .active {
		return error('ota: no pending image to mark bootable')
	}
	slot.slot_state = .bootable
	slot.save_state()!
}

// activate confirms the bootable image and discards the previous one.
pub fn (mut slot FileSlot) activate() ! {
	if slot.slot_state != .bootable {
		return error('ota: no bootable image to activate')
	}
	previous_path := os.join_path(slot.dir, previous_file_name)
	if os.exists(previous_path) {
		os.rm(previous_path)!
	}
	slot.slot_state = .active
	slot.save_state()!
}

// rollback restores the image that was active before the last write and
// returns the slot to the active state.
pub fn (mut slot FileSlot) rollback() ! {
	image_path := os.join_path(slot.dir, image_file_name)
	previous_path := os.join_path(slot.dir, previous_file_name)
	if slot.slot_state != .active && os.exists(previous_path) {
		os.mv(previous_path, image_path)!
	} else if slot.slot_state != .active && os.exists(image_path) {
		os.rm(image_path)!
	}
	temp_path := os.join_path(slot.dir, temp_file_name)
	if os.exists(temp_path) {
		os.rm(temp_path)!
	}
	slot.slot_state = .active
	slot.save_state()!
}

fn (slot &FileSlot) save_state() ! {
	os.write_file(os.join_path(slot.dir, state_file_name), '{"state":"${slot.slot_state}"}')!
}

fn read_slot_state(path string) !SlotState {
	text := os.read_file(path)!
	stored := json2.decode[SlotStateFile](text, json2.DecoderOptions{})!
	match stored.state {
		'active' {
			return SlotState.active
		}
		'pending' {
			return SlotState.pending
		}
		'bootable' {
			return SlotState.bootable
		}
		else {
			return error('ota: unknown slot state: ${stored.state}')
		}
	}
}
