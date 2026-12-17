module shape

import math

// cache_test pins the reference glyph cache: the key is the whole identity of
// a rasterization, and a hit must skip the font entirely.
const cache_test_font_path = @VMODROOT + '/examples/assets/fonts/RobotoMono-Regular.ttf'

fn cache_test_font() &Font {
	f := load_font_file(cache_test_font_path) or { panic('cannot load test font: ${err}') }
	return f
}

fn test_cache_key_equality_is_every_field() {
	base := new_cache_key(1, 2, 16.0, 0, 0)
	assert base == new_cache_key(1, 2, 16.0, 0, 0)
	assert base != new_cache_key(9, 2, 16.0, 0, 0)
	assert base != new_cache_key(1, 3, 16.0, 0, 0)
	// Sizes are keyed by exact bits: one ulp is a different key.
	assert base != new_cache_key(1, 2, 16.000001, 0, 0)
	assert base != new_cache_key(1, 2, 16.0, 1, 0)
	assert base != new_cache_key(1, 2, 16.0, 0, 1)
}

fn test_cache_key_str_names_every_field() {
	k := new_cache_key(7, 9, 16.0, 1, 2)
	assert k.str() == '7:9:${math.f64_bits(16.0)}:1:2'
	// A key that differs in one field has a different encoding.
	assert k.str() != new_cache_key(7, 9, 16.0, 1, 3).str()
}

fn test_cache_key_em_px_roundtrip() {
	for size in [16.0, 16.5, 9.6015625] {
		k := new_cache_key(0, 0, size, 0, 0)
		assert k.em_px() == size
	}
}

fn test_cache_counts_hits_and_misses() {
	f := cache_test_font()
	gid := f.glyph_index(rune(0x41))
	mut c := new_cache()
	assert c.len() == 0
	assert c.hits == 0
	assert c.misses == 0
	first := c.get_or_rasterize(1, f, gid, 16.0, 0, 0)
	assert c.misses == 1
	assert c.hits == 0
	assert c.len() == 1
	second := c.get_or_rasterize(1, f, gid, 16.0, 0, 0)
	assert c.misses == 1
	assert c.hits == 1
	assert c.len() == 1
	// A hit is the stored bitmap, not a re-rasterization.
	assert second.coverage == first.coverage
}

fn test_cache_each_key_field_misses() {
	f := cache_test_font()
	gid := f.glyph_index(rune(0x41))
	mut c := new_cache()
	c.get_or_rasterize(1, f, gid, 16.0, 0, 0)
	c.get_or_rasterize(2, f, gid, 16.0, 0, 0)
	c.get_or_rasterize(1, f, gid, 17.0, 0, 0)
	c.get_or_rasterize(1, f, gid, 16.0, 1, 0)
	c.get_or_rasterize(1, f, gid, 16.0, 0, 1)
	assert c.misses == 5
	assert c.len() == 5
}

fn test_cache_clear_resets_everything() {
	f := cache_test_font()
	gid := f.glyph_index(rune(0x41))
	mut c := new_cache()
	c.get_or_rasterize(1, f, gid, 16.0, 0, 0)
	c.get_or_rasterize(1, f, gid, 16.0, 0, 0)
	c.clear()
	assert c.len() == 0
	assert c.hits == 0
	assert c.misses == 0
	// After a clear the next lookup is a miss again.
	c.get_or_rasterize(1, f, gid, 16.0, 0, 0)
	assert c.misses == 1
	assert c.hits == 0
}

fn test_cache_notdef_is_a_legitimate_entry() {
	f := cache_test_font()
	mut c := new_cache()
	bm := c.get_or_rasterize(1, f, 0, 16.0, 0, 0)
	assert c.len() == 1
	assert c.misses == 1
	_ = bm
}
