// vtest build: present_node?
import rand

fn test_ulid_has_a_full_timestamp_and_valid_encoding() {
	assert bool(JS.eval('!Object.prototype.hasOwnProperty.call(globalThis, "default_rng")'))
	id := rand.ulid_at_millisecond(1_700_000_000_000)
	assert id.len == 26
	assert bool(JS.eval('id.startsWith("01HF7YAT00")'))
	assert bool(JS.eval('/^[0-9A-HJKMNP-TV-Z]{26}$/.test(id)'))
	assert rand.ulid().len == 26
}
