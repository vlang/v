module main

import crypto.ed25519
import json2
import os
import time

fn feed_demo_info(name string, version string) ModuleInfo {
	return ModuleInfo{
		name:         name
		version:      version
		description:  'demo'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'sha256:deadbeef'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	}
}

// A registry whose change log holds `module<i>` at each of `times`. The
// timestamps are fixed rather than taken from the clock, because `.unix()`
// truncates to seconds and every change made inside a test run lands in the
// same one, which makes `since` untestable against a wall-clock mark.
fn registry_with_changes_at(times []i64) Registry {
	mut r := new_registry()
	for i, ts in times {
		r.changes << Change{
			module:      'module${i}'
			version:     '1.0.0'
			kind:        'publish'
			occurred_at: time.unix(ts).format_rfc3339()
		}
	}
	return r
}

fn testsuite_begin() {
	os.unsetenv('VPM_REGISTRY_KEY')
}

fn testsuite_end() {
	os.unsetenv('VPM_REGISTRY_KEY')
}

fn test_publishing_records_a_change() {
	mut r := new_registry()
	r.add_module(feed_demo_info('alpha', '1.0.0'))
	assert r.changes.len == 1
	assert r.changes[0].module == 'alpha'
	assert r.changes[0].version == '1.0.0'
	assert r.changes[0].kind == 'publish'
	assert r.changes[0].occurred_at != ''
}

fn test_yanking_records_a_change_of_kind_not_of_content() {
	mut r := new_registry()
	r.add_module(feed_demo_info('alpha', '1.0.0'))
	assert r.yank('alpha', '1.0.0')
	assert r.changes.len == 2
	assert r.changes[1].kind == 'yank'
	assert r.unyank('alpha', '1.0.0')
	assert r.changes.len == 3
	assert r.changes[2].kind == 'unyank'
}

// Yanking something that is not there must not leave a phantom entry, or a
// mirror would be told about a change that never happened.
fn test_yanking_an_absent_version_records_nothing() {
	mut r := new_registry()
	r.add_module(feed_demo_info('alpha', '1.0.0'))
	assert r.yank('alpha', '9.9.9') == false
	assert r.changes.len == 1
	assert r.yank('missing', '1.0.0') == false
	assert r.changes.len == 1
}

fn test_changes_since_returns_what_came_after_the_mark() {
	r := registry_with_changes_at([1000, 2000, 3000])
	after := r.changes_since(2000)
	assert after.len == 2, 'expected 2 changes after the mark, got ${after.len}'
	assert after[0].module == 'module1'
	assert after[1].module == 'module2'
}

// The mark itself is included: a mirror that read up to second N must be sent a
// change stamped N, or it would silently miss it.
fn test_a_change_stamped_exactly_at_the_mark_is_served() {
	r := registry_with_changes_at([1000, 2000])
	assert r.changes_since(2000).len == 1
}

fn test_a_mark_in_the_future_serves_nothing() {
	r := registry_with_changes_at([1000, 2000])
	assert r.changes_since(5000).len == 0
}

// No mark means everything, which is what a mirror with no copy needs.
fn test_a_mark_of_zero_serves_everything() {
	r := registry_with_changes_at([1000, 2000, 3000])
	assert r.changes_since(0).len == 3
}

// The signature must not move when the change log grows, or appending to the
// log would invalidate every signature the registry has already published.
fn test_an_identical_registry_with_a_different_log_signs_the_same() {
	_public, private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	defer { os.unsetenv('VPM_REGISTRY_KEY') }
	mut a := new_registry()
	a.add_module(feed_demo_info('alpha', '1.0.0'))
	mut b := new_registry()
	b.add_module(feed_demo_info('alpha', '1.0.0'))
	// Give b a longer history without touching its module metadata.
	b.record_change('note', 'alpha', '1.0.0')
	assert a.changes.len == 1
	assert b.changes.len == 2
	assert a.signature() == b.signature(), 'the change log changed the signature'
	assert a.verify_signature(a.public_key_hex(), b.signature()), 'a signature over one registry did not verify against an identical one'
}

// An unparseable timestamp is skipped rather than reported, so a mirror asking
// about a bad entry is told nothing happened instead of failing.
fn test_an_unparseable_timestamp_is_skipped() {
	mut r := new_registry()
	r.changes << Change{
		module:      'alpha'
		version:     '1.0.0'
		kind:        'publish'
		occurred_at: 'not-a-timestamp'
	}
	assert r.changes_since(0).len == 0
}

fn test_the_changes_endpoint_answers_only_what_changed() {
	r := registry_with_changes_at([1000, 2000, 3000])
	body := handle_request(r, 'GET', '/api/changes', {
		'since': '2000'
	})
	changes := json2.decode[[]Change](body) or {
		assert false, 'could not decode the change feed: ${err}'
		return
	}
	assert changes.len == 2, changes.len.str()
	assert changes[0].module == 'module1'
	assert changes[1].module == 'module2'
}

// No `since` means "everything since the beginning", which is what a mirror
// with no copy at all needs.
fn test_the_changes_endpoint_without_a_mark_serves_everything() {
	r := registry_with_changes_at([1000, 2000])
	body := handle_request(r, 'GET', '/api/changes', map[string]string{})
	changes := json2.decode[[]Change](body) or {
		assert false, 'could not decode the change feed: ${err}'
		return
	}
	assert changes.len == 2
}

// A garbage `since` is treated as "beginning", never as an error, so a mirror
// sending a malformed value still gets a usable answer.
fn test_the_changes_endpoint_with_a_garbage_mark_serves_everything() {
	r := registry_with_changes_at([1000, 2000])
	body := handle_request(r, 'GET', '/api/changes', {
		'since': 'not-a-number'
	})
	changes := json2.decode[[]Change](body) or {
		assert false, 'could not decode the change feed: ${err}'
		return
	}
	assert changes.len == 2
}

fn signing_demo_info(name string, version string) ModuleInfo {
	return ModuleInfo{
		name:         name
		version:      version
		description:  'demo'
		license:      'MIT'
		dependencies: map[string]string{}
		checksum:     'sha256:deadbeef'
		published_at: '2024-01-01T00:00:00Z'
		features:     map[string][]string{}
	}
}

fn new_demo_registry() Registry {
	mut r := new_registry()
	r.add_module(signing_demo_info('alpha', '1.0.0'))
	return r
}

fn test_an_unsigned_registry_vouches_for_nothing() {
	r := new_demo_registry()
	assert r.signature() == '', 'an unsigned registry produced a signature'
	assert r.public_key_hex() == '', 'an unsigned registry produced a public key'
}

fn test_a_signed_registry_verifies_against_its_own_key() {
	os.unsetenv('VPM_REGISTRY_KEY')
	r := new_demo_registry()
	_public, private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	assert r.public_key_hex().len == ed25519.public_key_size * 2
	sig := r.signature()
	assert sig.len == ed25519.signature_size * 2
	assert r.verify_signature(r.public_key_hex(), sig), 'the holder of the key could not verify its own registry'
}

// A mirror that edits a checkout before serving it changes the canonical form,
// so the original signature no longer verifies. That is the whole point of
// signing: the mirror has no key of its own to re-sign with.
fn test_editing_the_registry_after_signing_breaks_verification() {
	os.unsetenv('VPM_REGISTRY_KEY')
	r := new_demo_registry()
	_public, private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	sig := r.signature()
	public_key := r.public_key_hex()

	mut tampered := new_demo_registry()
	tampered.add_module(signing_demo_info('injected', '9.9.9'))
	assert !tampered.verify_signature(public_key, sig), 'a signature over an edited registry verified'
}

fn test_a_signature_from_another_key_does_not_verify() {
	os.unsetenv('VPM_REGISTRY_KEY')
	r := new_demo_registry()
	_public, private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	sig := r.signature()
	other_public, _other_private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	assert !r.verify_signature(other_public.hex(), sig), 'a signature verified under an unrelated key'
}

fn test_malformed_hex_is_rejected_rather_than_trusted() {
	r := new_demo_registry()
	assert !r.verify_signature('zzzz', 'zzzz'), 'malformed hex was accepted'
	assert !r.verify_signature('', ''), 'empty hex was accepted'
	// A correct-length but all-zero key is not a valid point on the curve, so
	// verification must fail rather than panic.
	assert !r.verify_signature('0'.repeat(ed25519.public_key_size * 2), '0'.repeat(ed25519.signature_size * 2)), 'an all-zero key and signature were accepted'
}

fn test_signatures_do_not_depend_on_nested_map_insertion_order() {
	_, private := ed25519.generate_key()!
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	mut a := new_registry()
	mut b := new_registry()
	for name in ['alpha', 'beta'] {
		a.add_module(ModuleInfo{
			...signing_demo_info(name, '1.0.0')
			dependencies: {
				'first':  '^1'
				'second': '^2'
			}
			features:     {
				'first':  ['one']
				'second': ['two']
			}
		})
	}
	for name in ['beta', 'alpha'] {
		b.add_module(ModuleInfo{
			...signing_demo_info(name, '1.0.0')
			dependencies: {
				'second': '^2'
				'first':  '^1'
			}
			features:     {
				'second': ['two']
				'first':  ['one']
			}
		})
	}
	before := json2.encode(b.modules)
	assert a.canonical_json() == b.canonical_json()
	assert a.signature() == b.signature()
	assert b.verify_signature(a.public_key_hex(), a.signature())
	assert json2.encode(b.modules) == before
}

fn test_configuration_exposes_the_key_that_signs_the_registry() {
	_, private := ed25519.generate_key()!
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	r := new_demo_registry()
	config := json2.decode[RegistryConfig](handle_request(r, 'GET', '/config.json',
		map[string]string{}))!
	assert config.public_key == r.public_key_hex()
	assert config.public_key != ''
}

fn test_the_config_route_names_the_vouching_key() {
	os.unsetenv('VPM_REGISTRY_KEY')
	r := new_demo_registry()
	vouching_public, private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	os.setenv('VPM_REGISTRY_KEY', private.seed().hex(), true)
	result := handle_request(r, 'GET', '/config.json', map[string]string{})
	assert result.contains(vouching_public.hex()), result
}

// A key file readable by group or others lets any local user forge
// signatures, so it must not be loaded. Unix-only: Windows has no equivalent
// mode check and accepts the file there.
fn test_group_readable_signing_key_is_not_loaded() {
	$if windows {
		return
	}
	os.unsetenv('VPM_REGISTRY_KEY')
	original := os.getwd()
	root := os.join_path(os.vtmp_dir(), 'vpm_signing_key_perm')
	os.mkdir_all(os.join_path(root, '.vpm-registry')) or { panic(err) }
	os.chdir(root) or { panic(err) }
	defer {
		os.chdir(original) or {}
		os.rmdir_all(root) or {}
	}
	public, private := ed25519.generate_key() or {
		assert false, 'key generation failed: ${err}'
		return
	}
	key_file := os.join_path('.vpm-registry', 'signing.key')
	os.write_file(key_file, private.seed().hex()) or { panic(err) }
	r := new_registry()
	os.chmod(key_file, 0o644) or { panic(err) }
	assert r.public_key_hex() == '', 'a group-readable signing key was loaded'
	os.chmod(key_file, 0o600) or { panic(err) }
	assert r.public_key_hex() == public.hex(), 'a private signing key was refused'
}

// The permission gate above is Unix-only by design: Windows has no equivalent
// mode check, so the loader accepts the file there, while a missing file is
// refused everywhere. This pins that split on every platform, including the
// ones where the test above returns immediately.
fn test_key_file_gate_is_platform_split() {
	$if windows {
		assert registry_key_is_private('C:\\nonexistent-signing.key')
	} $else {
		assert !registry_key_is_private('/nonexistent-signing-key')
	}
}
