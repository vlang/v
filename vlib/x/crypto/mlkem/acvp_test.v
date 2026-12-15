module mlkem

import encoding.hex
import json2

// This file verifies the trimmed NIST ACVP corpus in `mlkem/testdata/`
// (see `docs/ACVP_EVIDENCE.md` for provenance and extraction). Unlike
// `mlkem_test.v`, whose 3 vectors are synthetic sequential seeds checked
// against a local OpenSSL, every expected byte here comes from the NIST
// ACVP-Server `internalProjection.json` files at the pinned commit, and
// comparisons are full-byte, not hash-only. Scope: ML-KEM-768, AFT only.

struct AcvpKeyGenCase {
	tcid int
	d    string
	z    string
	ek   string
	dk   string
}

struct AcvpKeyGenCorpus {
	parameter_set string
	tests         []AcvpKeyGenCase
}

struct AcvpEncapCase {
	tcid int
	ek   string
	dk   string
	m    string
	c    string
	k    string
}

struct AcvpEncapCorpus {
	parameter_set string
	tests         []AcvpEncapCase
}

const acvp_keygen_json = $embed_file('testdata/acvp_ml_kem_768_keygen.json')

const acvp_encapdecap_json = $embed_file('testdata/acvp_ml_kem_768_encapdecap.json')

fn test_acvp_ml_kem_768_keygen() {
	corpus := json2.decode[AcvpKeyGenCorpus](acvp_keygen_json.to_string(), json2.DecoderOptions{}) or { panic(err) }
	assert corpus.parameter_set == 'ML-KEM-768'
	assert corpus.tests.len == 25, 'expected 25 ACVP keyGen cases, got ${corpus.tests.len}'
	for tc in corpus.tests {
		d := hex.decode(tc.d) or { panic(err) }
		z := hex.decode(tc.z) or { panic(err) }
		expected_ek := hex.decode(tc.ek) or { panic(err) }
		expected_dk := hex.decode(tc.dk) or { panic(err) }

		ek, dk := keygen_derand(.ml_kem_768, d, z) or { panic(err) }
		assert ek.bytes() == expected_ek, 'ACVP keyGen tcId=${tc.tcid}: ek mismatch'
		assert dk.bytes() == expected_dk, 'ACVP keyGen tcId=${tc.tcid}: dk mismatch'
	}
}

fn test_acvp_ml_kem_768_encapsulation() {
	corpus := json2.decode[AcvpEncapCorpus](acvp_encapdecap_json.to_string(), json2.DecoderOptions{}) or { panic(err) }
	assert corpus.parameter_set == 'ML-KEM-768'
	assert corpus.tests.len == 25, 'expected 25 ACVP encapsulation cases, got ${corpus.tests.len}'
	for tc in corpus.tests {
		ek_bytes := hex.decode(tc.ek) or { panic(err) }
		dk_bytes := hex.decode(tc.dk) or { panic(err) }
		m := hex.decode(tc.m) or { panic(err) }
		expected_c := hex.decode(tc.c) or { panic(err) }
		expected_k := hex.decode(tc.k) or { panic(err) }

		ek := encapsulation_key_from_bytes(.ml_kem_768, ek_bytes) or { panic(err) }
		ct, ss := encaps_derand(&ek, m) or { panic(err) }
		assert ct == expected_c, 'ACVP encapsulation tcId=${tc.tcid}: ciphertext mismatch'
		assert ss == expected_k, 'ACVP encapsulation tcId=${tc.tcid}: shared secret mismatch'

		// The ACVP projection also carries `dk`, so decapsulation of the
		// NIST ciphertext is verified against the NIST shared secret too.
		dk := decapsulation_key_from_bytes(.ml_kem_768, dk_bytes) or { panic(err) }
		ss_decaps := decaps(&dk, expected_c) or { panic(err) }
		assert ss_decaps == expected_k, 'ACVP encapsulation tcId=${tc.tcid}: decaps secret mismatch'
	}
}
