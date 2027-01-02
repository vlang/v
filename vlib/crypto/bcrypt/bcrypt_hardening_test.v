module bcrypt

// Crafted hashes with a cost above the verification cap must be rejected when
// decoding, before the expensive key expansion starts.
fn test_verify_rejects_excessive_cost() {
	for cost in [17, 31] {
		encoded := '\$2a\$${cost:02}\$${'A'.repeat(22)}\$${'B'.repeat(31)}'
		new_from_hash(encoded.bytes()) or {
			assert err.msg().contains('cost'), err.msg()
			continue
		}
		assert false, 'expected new_from_hash to reject cost ${cost}'
	}
}
