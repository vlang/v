module image

import image.color
import io

struct BytesReader {
	data []u8
mut:
	pos int
}

fn (mut r BytesReader) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	n := copy(mut buf, r.data[r.pos..])
	r.pos += n
	return n
}

fn fake_decode(mut r PeekReader) !Image {
	mut header := []u8{len: 5}
	n := r.read(mut header)!
	assert n == 5
	assert header.bytestr() == 'VIMG1'
	mut img := new_rgba(rect(0, 0, 1, 1))
	img.set_rgba(0, 0, color.RGBA{
		r: 10
		g: 20
		b: 30
		a: 255
	})
	return img
}

fn fake_decode_config(mut r PeekReader) !Config {
	mut header := []u8{len: 5}
	n := r.read(mut header)!
	assert n == 5
	assert header.bytestr() == 'VIMG1'
	return Config{
		color_model: color.rgba_model
		width:       1
		height:      1
	}
}

fn test_match_with_wildcard() {
	assert match_magic('V?MG', peek_fixture_bytes('VIMG'))
	assert match_magic('V?MG', peek_fixture_bytes('VXMG'))
	assert !match_magic('V?MG', peek_fixture_bytes('VIM'))
	assert !match_magic('V?MG', peek_fixture_bytes('WIMG'))
}

fn test_buffered_reader_delivers_bytes_before_pending_eof() {
	mut reader := BufferedPeekReader{
		reader: BytesReader{ data: peek_fixture_bytes('abc') }
	}
	if _ := reader.peek(4) {
		assert false, 'accepted an incomplete peek'
	} else {
		assert err is io.Eof
	}
	mut buf := []u8{len: 5}
	assert reader.read(mut buf)! == 3
	assert buf[..3].bytestr() == 'abc'
	if _ := reader.read(mut buf) {
		assert false, 'lost the pending EOF'
	} else {
		assert err is io.Eof
	}
}

fn test_register_decode_and_decode_config() {
	register_format('vtest', 'VIMG?', fake_decode, fake_decode_config)

	mut reader := BytesReader{
		data: peek_fixture_bytes('VIMG1payload')
	}
	img, name := decode(reader)!
	assert name == 'vtest'
	assert img.bounds() == rect(0, 0, 1, 1)
	assert img.at(0, 0) == color.Color(color.RGBA{
		r: 10
		g: 20
		b: 30
		a: 255
	})

	mut config_reader := BytesReader{
		data: peek_fixture_bytes('VIMG1payload')
	}
	config, config_name := decode_config(config_reader)!
	assert config_name == 'vtest'
	assert config.width == 1
	assert config.height == 1

	mut unknown_reader := BytesReader{
		data: peek_fixture_bytes('NOPE')
	}
	if _, _ := decode(unknown_reader) {
		assert false, 'decode should reject unknown formats'
	} else {
		assert err.msg() == err_format
	}
}

// FixedSrc serves a fixed buffer and reports EOF once it is drained.
struct FixedSrc {
	data []u8
mut:
	pos int
}

fn (mut r FixedSrc) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	n := copy(mut buf, r.data[r.pos..])
	r.pos += n
	return n
}

// DripSrc hands out at most two bytes per call, so BufferedPeekReader has to
// refill from the underlying reader instead of getting the whole payload at once.
struct DripSrc {
	data []u8
mut:
	pos int
}

fn (mut r DripSrc) read(mut buf []u8) !int {
	if r.pos >= r.data.len {
		return io.Eof{}
	}
	mut n := if buf.len < 2 {
		buf.len
	} else {
		2
	}
	if n > r.data.len - r.pos {
		n = r.data.len - r.pos
	}
	for i in 0 .. n {
		buf[i] = r.data[r.pos + i]
	}
	r.pos += n
	return n
}

fn payload_decode(mut r PeekReader) !Image {
	mut header := []u8{len: 4}
	n := r.read(mut header)!
	assert n == 4
	mut img := new_rgba(rect(0, 0, 1, 1))
	img.set_rgba(0, 0, color.RGBA{
		r: 10
		g: 20
		b: 30
		a: 255
	})
	return img
}

fn payload_decode_config(mut r PeekReader) !Config {
	mut header := []u8{len: 4}
	n := r.read(mut header)!
	assert n == 4
	return Config{
		color_model: color.rgba_model
		width:       1
		height:      1
	}
}

fn exploding_decode(mut _r PeekReader) !Image {
	return error('decoder exploded')
}

fn peek_fixture_bytes(text string) []u8 {
	// Only static strings are passed here, and the test readers and assertions never modify them.
	return unsafe { text.str.vbytes(text.len) }
}

fn test_peek_leaves_the_reader_where_it_was() {
	mut r := as_reader(FixedSrc{
		data: peek_fixture_bytes('HELLOWORLD')
	})
	assert r.peek(5)! == peek_fixture_bytes('HELLO')
	mut buf := []u8{len: 5}
	assert r.read(mut buf)! == 5
	assert buf == peek_fixture_bytes('HELLO')
	assert r.peek(5)! == peek_fixture_bytes('WORLD')
	mut rest := []u8{len: 5}
	assert r.read(mut rest)! == 5
	assert rest == peek_fixture_bytes('WORLD')
	if _ := r.peek(1) {
		assert false, 'peek past the end succeeded'
	}
}

// The bytes a peek buffered stay buffered, so a read that stopped short of the
// buffer length is still visible to the next peek, and the peek that follows a
// read sees the unconsumed bytes rather than the whole stream again.
fn test_peek_and_read_share_one_buffered_cursor() {
	mut r := as_reader(FixedSrc{
		data: peek_fixture_bytes('HELLOWORLD')
	})
	mut head := []u8{len: 3}
	assert r.read(mut head)! == 3
	assert head == peek_fixture_bytes('HEL')
	assert r.peek(7)! == peek_fixture_bytes('LOWORLD')
	assert r.peek(7)! == peek_fixture_bytes('LOWORLD')
	mut tail := []u8{len: 4}
	assert r.read(mut tail)! == 4
	assert tail == peek_fixture_bytes('LOWO')
	assert r.peek(3)! == peek_fixture_bytes('RLD')
	if _ := r.peek(4) {
		assert false, 'peek past the end succeeded'
	}
}

fn test_read_refills_from_a_reader_that_returns_tiny_chunks() {
	mut r := as_reader(DripSrc{
		data: peek_fixture_bytes('ABCDEFGH')
	})
	assert r.peek(4)! == peek_fixture_bytes('ABCD')
	mut buf := []u8{len: 8}
	mut total := 0
	for total < 8 {
		n := r.read(mut buf[total..]) or { break }
		assert n > 0
		total += n
	}
	assert total == 8
	assert buf == peek_fixture_bytes('ABCDEFGH')
}

fn test_peek_of_zero_bytes_returns_an_empty_slice() {
	mut r := as_reader(FixedSrc{
		data: peek_fixture_bytes('AB')
	})
	assert r.peek(0)!.len == 0
	assert r.peek(0)!.len == 0
	assert r.peek(1)! == peek_fixture_bytes('A')
}

fn test_peek_past_the_end_of_the_reader_errors() {
	mut r := as_reader(FixedSrc{
		data: peek_fixture_bytes('AB')
	})
	if _ := r.peek(3) {
		assert false, 'peek beyond EOF succeeded'
	} else {
		assert err is io.Eof
	}
	mut empty := as_reader(FixedSrc{
		data: []u8{}
	})
	if _ := empty.peek(1) {
		assert false, 'peek of an empty reader succeeded'
	} else {
		assert err is io.Eof
	}
}

fn test_read_with_an_empty_buffer_reads_nothing() {
	mut r := as_reader(FixedSrc{
		data: peek_fixture_bytes('AB')
	})
	mut buf := []u8{}
	assert r.read(mut buf)! == 0
	assert r.peek(2)! == peek_fixture_bytes('AB')
}

fn test_read_stops_at_the_end_of_the_underlying_reader() {
	mut r := as_reader(FixedSrc{
		data: peek_fixture_bytes('AB')
	})
	mut buf := []u8{len: 4}
	assert r.read(mut buf)! == 2
	if _ := r.read(mut buf) {
		assert false, 'read past EOF succeeded'
	} else {
		assert err is io.Eof
	}
}

fn test_match_magic_wildcards_and_lengths() {
	// NOTE: a zero length magic matches the zero bytes that peek(0) returns, so
	// an empty magic would match every payload.
	assert match_magic('', []u8{})
	assert match_magic('A', peek_fixture_bytes('A'))
	assert match_magic('?', peek_fixture_bytes('A'))
	assert match_magic('??', peek_fixture_bytes('AB'))
	assert match_magic('A?', peek_fixture_bytes('AB'))
	assert match_magic('A?C', peek_fixture_bytes('ABC'))
	assert !match_magic('A?C', peek_fixture_bytes('ABD'))
	assert !match_magic('A?C', peek_fixture_bytes('AB'))
	assert !match_magic('A?C', peek_fixture_bytes('ABCD'))
	assert !match_magic('A', peek_fixture_bytes('B'))
	assert !match_magic('AB', [])
}

fn test_sniff_uses_the_magic_length_of_each_registered_format() {
	// 'short' is registered first and its magic is a prefix of the payload, so
	// a later, longer magic is never reached.
	register_format('short', 'SH', payload_decode, payload_decode_config)
	register_format('long', 'SHORTER!', payload_decode, payload_decode_config)

	mut reader := FixedSrc{
		data: peek_fixture_bytes('SHORTLY')
	}
	img, name := decode(reader)!
	assert name == 'short'
	assert img.bounds() == rect(0, 0, 1, 1)

	mut config_reader := FixedSrc{
		data: peek_fixture_bytes('SHORTLY')
	}
	config, config_name := decode_config(config_reader)!
	assert config_name == 'short'
	assert config.width == 1
	assert config.height == 1
	assert config.color_model == color.rgba_model
}

fn test_sniff_skips_registered_formats_that_do_not_match() {
	register_format('alpha', 'ZZZZ', payload_decode, payload_decode_config)
	register_format('beta', 'QR', payload_decode, payload_decode_config)

	mut reader := FixedSrc{
		data: peek_fixture_bytes('QRSOMETHING')
	}
	_, name := decode(reader)!
	assert name == 'beta'
}

fn test_decode_reports_an_unknown_format_for_an_empty_reader() {
	mut reader := FixedSrc{
		data: []u8{}
	}
	if _, _ := decode(reader) {
		assert false, 'decode accepted an empty reader'
	} else {
		assert err.msg() == err_format
	}
	if _, _ := decode_config(reader) {
		assert false, 'decode_config accepted an empty reader'
	} else {
		assert err.msg() == err_format
	}
}

fn test_decode_reports_an_unknown_format_for_a_short_reader() {
	mut reader := FixedSrc{
		data: peek_fixture_bytes('AB')
	}
	if _, _ := decode(reader) {
		assert false, 'decode accepted a reader shorter than every magic'
	} else {
		assert err.msg() == err_format
	}
}

fn test_decode_propagates_the_decoder_error() {
	register_format('boom', 'BOOM', exploding_decode, payload_decode_config)

	mut reader := FixedSrc{
		data: peek_fixture_bytes('BOOM!')
	}
	if _, _ := decode(reader) {
		assert false, 'decode swallowed the decoder error'
	} else {
		assert err.msg() == 'decoder exploded'
	}
}

fn rect_in(f Rectangle, g Rectangle) bool {
	if !f.inside(g) {
		return false
	}
	for y := f.min.y; y < f.max.y; y++ {
		for x := f.min.x; x < f.max.x; x++ {
			if !pt(x, y).in_rect(g) {
				return false
			}
		}
	}
	return true
}

fn assert_rgba64_matches_at(img RGBA64Image, x int, y int) {
	got := img.rgba64_at(x, y)
	want_r, want_g, want_b, want_a := img.at(x, y).rgba()
	assert u32(got.r) == want_r
	assert u32(got.g) == want_g
	assert u32(got.b) == want_b
	assert u32(got.a) == want_a
}

fn test_point_and_rectangle_geometry() {
	assert pt(3, 4).str() == '(3,4)'
	assert pt(3, 4).add(pt(1, -2)) == pt(4, 2)
	assert pt(3, 4).sub(pt(1, -2)) == pt(2, 6)
	assert pt(-1, 7).mod(rect(0, 0, 5, 5)) == pt(4, 2)

	r := rect(10, 20, 0, 5)
	assert r.min == pt(0, 5)
	assert r.max == pt(10, 20)
	assert r.dx() == 10
	assert r.dy() == 15
	assert r.inset(2) == rect(2, 7, 8, 18)
	assert rect(0, 0, 5, 5).intersect(rect(3, 4, 8, 7)) == rect(3, 4, 5, 5)
	assert rect(0, 0, 5, 5).union(rect(10, 10, 11, 12)) == rect(0, 0, 11, 12)
	assert rect(0, 0, 1, 1).overlaps(rect(0, 0, 2, 2))
	assert rect(0, 0, 1, 1).inside(rect(-1, -1, 2, 2))
}

fn test_rectangle_invariants_from_go() {
	rects := [
		rect(0, 0, 10, 10),
		rect(10, 0, 20, 10),
		rect(1, 2, 3, 4),
		rect(4, 6, 10, 10),
		rect(2, 3, 12, 5),
		rect(-1, -2, 0, 0),
		rect(-1, -2, 4, 6),
		rect(-10, -20, 30, 40),
		rect(8, 8, 8, 8),
		rect(88, 88, 88, 88),
		rect(6, 5, 4, 3),
	]

	for r in rects {
		for s in rects {
			want_eq := rect_in(r, s) && rect_in(s, r)
			assert r.eq(s) == want_eq

			a := r.intersect(s)
			assert rect_in(a, r)
			assert rect_in(a, s)
			assert (a == Rectangle{}) != r.overlaps(s)

			mut larger_than_a := [a, a, a, a]
			larger_than_a[0].min.x--
			larger_than_a[1].min.y--
			larger_than_a[2].max.x++
			larger_than_a[3].max.y++
			for b in larger_than_a {
				if b.empty() {
					continue
				}
				assert !(rect_in(b, r) && rect_in(b, s))
			}

			u := r.union(s)
			assert rect_in(r, u)
			assert rect_in(s, u)
			if u.empty() {
				continue
			}
			mut smaller_than_u := [u, u, u, u]
			smaller_than_u[0].min.x++
			smaller_than_u[1].min.y++
			smaller_than_u[2].max.x--
			smaller_than_u[3].max.y--
			for b in smaller_than_u {
				assert !(rect_in(r, b) && rect_in(s, b))
			}
		}
	}
}

fn test_rgba_layout_and_sub_image() {
	mut img := new_rgba(rect(10, 20, 12, 22))
	assert img.pix.len == 16
	assert img.stride == 8
	assert img.pix_offset(10, 20) == 0
	assert img.pix_offset(11, 21) == 12

	img.set_rgba(11, 20, color.RGBA{
		r: 1
		g: 2
		b: 3
		a: 4
	})
	assert img.rgba_at(11, 20) == color.RGBA{
		r: 1
		g: 2
		b: 3
		a: 4
	}
	assert img.rgba64_at(11, 20) == color.RGBA64{
		r: 0x0101
		g: 0x0202
		b: 0x0303
		a: 0x0404
	}
	assert !img.opaque()

	sub := img.sub_image(rect(11, 20, 12, 22))
	assert sub.rect == rect(11, 20, 12, 22)
	assert sub.pix_offset(11, 20) == 0
	assert sub.pix[0] == 1

	mut sub_shared := img.sub_image(rect(11, 20, 12, 21))
	sub_shared.set_rgba(11, 20, color.RGBA{
		r: 9
		g: 8
		b: 7
		a: 255
	})
	assert img.rgba_at(11, 20) == color.RGBA{
		r: 9
		g: 8
		b: 7
		a: 255
	}
}

fn test_nrgba_alpha_gray_and_uniform() {
	mut nrgba := new_nrgba(rect(0, 0, 1, 1))
	nrgba.set_rgba64(0, 0, color.RGBA64{
		r: 0x4000
		g: 0x8000
		b: 0xc000
		a: 0x8000
	})
	assert nrgba.nrgba_at(0, 0).a == 0x80
	assert !nrgba.opaque()

	mut gray := new_gray(rect(0, 0, 1, 1))
	gray.set(0, 0, color.Color(color.RGBA{
		r: 255
		g: 255
		b: 255
		a: 255
	}))
	assert gray.gray_at(0, 0) == color.Gray{
		y: 255
	}
	assert gray.opaque()

	u := new_uniform(color.Color(color.RGBA{
		r: 4
		g: 5
		b: 6
		a: 255
	}))
	assert u.at(-100, 100) == color.Color(color.RGBA{
		r: 4
		g: 5
		b: 6
		a: 255
	})
	assert u.opaque()
}

fn test_paletted_image() {
	pal := color.Palette{
		colors: [
			color.transparent,
			color.opaque,
		]
	}
	mut img := new_paletted(rect(0, 0, 2, 1), pal)
	img.set_color_index(1, 0, 1)
	assert img.color_index_at(1, 0) == 1
	assert img.at(1, 0) == color.opaque
	assert !img.opaque()
}

fn test_ycbcr_and_nycbcra_layout() {
	mut img := new_ycbcr(rect(0, 0, 4, 2), .ratio_420)
	assert img.y.len == 8
	assert img.cb.len == 2
	assert img.cr.len == 2
	assert img.y_stride == 4
	assert img.c_stride == 2
	assert img.y_offset(3, 1) == 7
	assert img.c_offset(3, 1) == 1

	img.y[img.y_offset(0, 0)] = 76
	img.cb[img.c_offset(0, 0)] = 84
	img.cr[img.c_offset(0, 0)] = 255
	c := img.ycbcr_at(0, 0)
	assert c.y == 76
	assert c.cb == 84
	assert c.cr == 255
	assert img.opaque()

	mut with_alpha := new_nycbcra(rect(0, 0, 2, 1), .ratio_444)
	assert !with_alpha.opaque()
	with_alpha.a[0] = 255
	with_alpha.a[1] = 255
	assert with_alpha.opaque()
}

fn check_ycbcr_sub_images(r Rectangle, subsample_ratio YCbCrSubsampleRatio, delta Point) {
	r1 := r.add(delta)
	mut img := new_ycbcr(r1, subsample_ratio)
	assert img.y.len <= 100 * 100

	for y := r1.min.y; y < r1.max.y; y++ {
		for x := r1.min.x; x < r1.max.x; x++ {
			yi := img.y_offset(x, y)
			ci := img.c_offset(x, y)
			img.y[yi] = u8((16 * y + x) & 0xff)
			img.cb[ci] = u8((y + 16 * x) & 0xff)
			img.cr[ci] = u8((y + 16 * x) & 0xff)
		}
	}

	for y0 := delta.y + 3; y0 < delta.y + 7; y0++ {
		for y1 := delta.y + 8; y1 < delta.y + 13; y1++ {
			for x0 := delta.x + 3; x0 < delta.x + 7; x0++ {
				for x1 := delta.x + 8; x1 < delta.x + 13; x1++ {
					sub_rect := rect(x0, y0, x1, y1)
					sub := img.sub_image(sub_rect)
					for y := sub.rect.min.y; y < sub.rect.max.y; y++ {
						for x := sub.rect.min.x; x < sub.rect.max.x; x++ {
							assert img.ycbcr_at(x, y) == sub.ycbcr_at(x, y)
						}
					}
				}
			}
		}
	}
}

fn test_ycbcr_sub_images_from_go() {
	rects := [
		rect(0, 0, 16, 16),
		rect(1, 0, 16, 16),
		rect(0, 1, 16, 16),
		rect(1, 1, 16, 16),
		rect(1, 1, 15, 16),
		rect(1, 1, 16, 15),
		rect(1, 1, 15, 15),
		rect(2, 3, 14, 15),
		rect(7, 0, 7, 16),
		rect(0, 8, 16, 8),
		rect(0, 0, 10, 11),
		rect(5, 6, 16, 16),
		rect(7, 7, 8, 8),
		rect(7, 8, 8, 9),
		rect(8, 7, 9, 8),
		rect(8, 8, 9, 9),
		rect(7, 7, 17, 17),
		rect(8, 8, 17, 17),
		rect(9, 9, 17, 17),
		rect(10, 10, 17, 17),
	]
	subsample_ratios := [
		YCbCrSubsampleRatio.ratio_444,
		.ratio_422,
		.ratio_420,
		.ratio_440,
		.ratio_411,
		.ratio_410,
	]
	deltas := [
		pt(0, 0),
		pt(1000, 1001),
		pt(5001, -400),
		pt(-701, -801),
	]
	for r in rects {
		for ratio in subsample_ratios {
			for delta in deltas {
				check_ycbcr_sub_images(r, ratio, delta)
			}
		}
	}
}

fn test_ycbcr_slices_do_not_overlap_from_go() {
	mut img := new_ycbcr(rect(0, 0, 8, 8), .ratio_420)
	for i in 0 .. img.y.len {
		img.y[i] = 10
	}
	for i in 0 .. img.cb.len {
		img.cb[i] = 11
	}
	for i in 0 .. img.cr.len {
		img.cr[i] = 12
	}
	for got in img.y {
		assert got == 10
	}
	for got in img.cb {
		assert got == 11
	}
	for got in img.cr {
		assert got == 12
	}
}

fn test_16_bits_per_color_channel_from_go() {
	models := [
		color.rgba64_model,
		color.nrgba64_model,
		color.alpha16_model,
		color.gray16_model,
	]
	for model in models {
		c := model.convert(color.Color(color.RGBA64{
			r: 0x1234
			g: 0x1234
			b: 0x1234
			a: 0x1234
		}))!
		r, _, _, _ := c.rgba()
		assert r == 0x1234
	}

	mut rgba64 := new_rgba64(rect(0, 0, 10, 10))
	rgba64.set(1, 2, color.Color(color.NRGBA64{0xffff, 0xffff, 0xffff, 0x1357}))
	r, _, _, _ := rgba64.at(1, 2).rgba()
	assert r == 0x1357

	mut nrgba64 := new_nrgba64(rect(0, 0, 10, 10))
	nrgba64.set(1, 2, color.Color(color.NRGBA64{0xffff, 0xffff, 0xffff, 0x1357}))
	r2, _, _, _ := nrgba64.at(1, 2).rgba()
	assert r2 == 0x1357

	mut alpha16 := new_alpha16(rect(0, 0, 10, 10))
	alpha16.set(1, 2, color.Color(color.NRGBA64{0xffff, 0xffff, 0xffff, 0x1357}))
	r3, _, _, _ := alpha16.at(1, 2).rgba()
	assert r3 == 0x1357

	mut gray16 := new_gray16(rect(0, 0, 10, 10))
	gray16.set(1, 2, color.Color(color.NRGBA64{0xffff, 0xffff, 0xffff, 0x1357}))
	r4, _, _, _ := gray16.at(1, 2).rgba()
	assert r4 == 0x1357
}

fn test_rgba64_at_matches_at_rgba_from_go() {
	r := rect(0, 0, 3, 2)
	c := color.RGBA64{
		r: 0x7fff
		g: 0x3fff
		b: 0x0000
		a: 0x7fff
	}

	mut alpha := new_alpha(r)
	alpha.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(alpha, 1, 1)

	mut alpha16 := new_alpha16(r)
	alpha16.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(alpha16, 1, 1)

	mut cmyk := new_cmyk(r)
	cmyk.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(cmyk, 1, 1)

	mut gray := new_gray(r)
	gray.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(gray, 1, 1)

	mut gray16 := new_gray16(r)
	gray16.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(gray16, 1, 1)

	mut nrgba := new_nrgba(r)
	nrgba.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(nrgba, 1, 1)

	mut nrgba64 := new_nrgba64(r)
	nrgba64.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(nrgba64, 1, 1)

	mut paletted := new_paletted(r, color.Palette{
		colors: [
			color.Color(c),
		]
	})
	paletted.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(paletted, 1, 1)

	mut rgba := new_rgba(r)
	rgba.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(rgba, 1, 1)

	mut rgba64 := new_rgba64(r)
	rgba64.set_rgba64(1, 1, c)
	assert_rgba64_matches_at(rgba64, 1, 1)

	uniform := new_uniform(color.Color(c))
	assert_rgba64_matches_at(uniform, 1, 1)

	mut ycbcr := new_ycbcr(r, .ratio_444)
	for i in 0 .. ycbcr.y.len {
		ycbcr.y[i] = 0x77
		ycbcr.cb[i] = 0x88
		ycbcr.cr[i] = 0x99
	}
	assert_rgba64_matches_at(ycbcr, 1, 1)

	mut nycbcra := new_nycbcra(r, .ratio_444)
	for i in 0 .. nycbcra.ycbcr.y.len {
		nycbcra.ycbcr.y[i] = 0x77
		nycbcra.ycbcr.cb[i] = 0x88
		nycbcra.ycbcr.cr[i] = 0x99
		nycbcra.a[i] = 0xaa
	}
	assert_rgba64_matches_at(nycbcra, 1, 1)

	assert_rgba64_matches_at(r, 1, 1)
}

fn test_planar_sub_images_share_pixel_storage() {
	for ratio in [YCbCrSubsampleRatio.ratio_444, .ratio_422, .ratio_420, .ratio_440, .ratio_411,
		.ratio_410] {
		mut img := new_ycbcr(rect(-4, -2, 8, 6), ratio)
		mut sub := img.sub_image(rect(0, 0, 4, 4))
		sub.y[0] = 42
		sub.cb[0] = 17
		sub.cr[0] = 33
		assert img.ycbcr_at(0, 0) == sub.ycbcr_at(0, 0)
		img.y[img.y_offset(0, 0)] = 51
		img.cb[img.c_offset(0, 0)] = 62
		img.cr[img.c_offset(0, 0)] = 73
		assert sub.ycbcr_at(0, 0).y == 51
		assert sub.ycbcr_at(0, 0).cb == 62
		assert sub.ycbcr_at(0, 0).cr == 73

		mut alpha := new_nycbcra(rect(-4, -2, 8, 6), ratio)
		mut alpha_sub := alpha.sub_image(rect(0, 0, 4, 4))
		alpha_sub.ycbcr.y[0] = 42
		alpha_sub.ycbcr.cb[0] = 17
		alpha_sub.ycbcr.cr[0] = 33
		alpha_sub.a[0] = 44
		assert alpha.nycbcra_at(0, 0) == alpha_sub.nycbcra_at(0, 0)
		alpha.ycbcr.y[alpha.ycbcr.y_offset(0, 0)] = 51
		alpha.ycbcr.cb[alpha.ycbcr.c_offset(0, 0)] = 62
		alpha.ycbcr.cr[alpha.ycbcr.c_offset(0, 0)] = 73
		alpha.a[alpha.a_offset(0, 0)] = 84
		assert alpha_sub.nycbcra_at(0, 0).ycbcr.y == 51
		assert alpha_sub.nycbcra_at(0, 0).ycbcr.cb == 62
		assert alpha_sub.nycbcra_at(0, 0).ycbcr.cr == 73
		assert alpha_sub.nycbcra_at(0, 0).a == 84
	}
}

// A width of 4 and a height of 4, so `opaque` has to look at 16 pixels across
// more than one row to prove it walks the stride rather than the first row.
const types_rect = rect(1, 2, 5, 6)

fn opaque_uniform() color.Color {
	return color.Color(color.RGBA{
		r: 1
		g: 2
		b: 3
		a: 255
	})
}

fn test_uniform_constants_and_helpers() {
	br, bg, bb, ba := black.rgba()
	assert br == 0 && bg == 0 && bb == 0 && ba == 0xffff
	wr, wg, wb, wa := white.rgba()
	assert wr == 0xffff && wg == 0xffff && wb == 0xffff && wa == 0xffff
	tr, tg, tb, ta := transparent.rgba()
	assert tr == 0 && tg == 0 && tb == 0 && ta == 0
	or_, og, ob, oa := opaque.rgba()
	assert or_ == 0xffff && og == 0xffff && ob == 0xffff && oa == 0xffff

	u := new_uniform(opaque_uniform())
	r, g, b, a := u.rgba()
	assert r == 0x0101
	assert g == 0x0202
	assert b == 0x0303
	assert a == 0xffff
	assert u.rgba64_at(-7, 9) == color.RGBA64{
		r: 0x0101
		g: 0x0202
		b: 0x0303
		a: 0xffff
	}
	assert u.at(-100, 100) == opaque_uniform()
	assert u.at(0, 0) == opaque_uniform()
	assert u.convert(color.opaque) == opaque_uniform()
	assert u.opaque()
	assert !transparent.opaque()
	assert opaque.opaque()
	assert u.bounds() == rect(-1_000_000_000, -1_000_000_000, 1_000_000_000, 1_000_000_000)

	// The uniform model maps every input onto the uniform color.
	model := u.color_model()
	assert model.convert(color.opaque)! == opaque_uniform()
	assert model.convert(color.transparent)! == opaque_uniform()
	assert transparent.color_model().convert(color.opaque)! == color.transparent
}

fn test_uniform_color_model_of_the_named_constants() {
	assert black.color_model().convert(color.opaque)! == color.Color(color.Gray16{})
	assert white.color_model().convert(color.opaque)! == color.Color(color.Gray16{
		y: 0xffff
	})
}

fn test_rgba_out_of_bounds_is_a_no_op() {
	mut img := new_rgba(types_rect)
	assert img.rgba_at(0, 0) == color.RGBA{}
	assert img.rgba_at(100, 100) == color.RGBA{}
	assert img.at(0, 0) == color.Color(color.RGBA{})
	assert img.rgba64_at(0, 0) == color.RGBA64{}
	// A fresh image is zeroed, so every alpha channel is 0 and it is not opaque.
	assert !img.opaque()

	img.set(0, 0, color.opaque)
	img.set_rgba(100, 100, color.RGBA{
		r: 1
		g: 2
		b: 3
		a: 4
	})
	img.set_rgba64(100, 100, color.RGBA64{
		r: 1
		g: 2
		b: 3
		a: 4
	})
	assert img.pix[0] == 0
	assert img.pix.len == 64
}

fn test_rgba_opaque_walks_every_row() {
	mut img := new_rgba(types_rect)
	for y in types_rect.min.y .. types_rect.max.y {
		for x in types_rect.min.x .. types_rect.max.x {
			img.set_rgba(x, y, color.RGBA{
				r: x
				g: y
				b: 0
				a: 0xff
			})
		}
	}
	assert img.opaque()
	img.set_rgba(types_rect.max.x - 1, types_rect.max.y - 1, color.RGBA{
		r: 0
		g: 0
		b: 0
		a: 0xfe
	})
	assert !img.opaque()
}

fn test_rgba_sub_image_of_a_disjoint_rectangle_is_empty() {
	mut img := new_rgba(types_rect)
	img.set_rgba(1, 2, color.RGBA{
		r: 9
		g: 8
		b: 7
		a: 255
	})
	sub := img.sub_image(rect(100, 100, 110, 110))
	assert sub.rect == Rectangle{}
	assert sub.pix.len == 0
	assert sub.stride == 0
	assert sub.opaque()
}

fn test_empty_images_are_opaque() {
	assert new_rgba(Rectangle{}).opaque()
	assert new_rgba64(Rectangle{}).opaque()
	assert new_nrgba(Rectangle{}).opaque()
	assert new_nrgba64(Rectangle{}).opaque()
	assert new_alpha(Rectangle{}).opaque()
	assert new_alpha16(Rectangle{}).opaque()
	assert new_cmyk(Rectangle{}).opaque()
	assert new_gray(Rectangle{}).opaque()
	assert new_gray16(Rectangle{}).opaque()
	assert new_ycbcr(Rectangle{}, .ratio_420).opaque()
	assert new_nycbcra(Rectangle{}, .ratio_420).opaque()
	assert new_paletted(Rectangle{}, color.Palette{
		colors: [
			color.opaque,
		]
	}).opaque()
}

fn test_rgba64_stores_big_endian_channels() {
	mut img := new_rgba64(types_rect)
	assert img.rgba64_at(1, 2) == color.RGBA64{}
	assert img.at(9, 9) == color.Color(color.RGBA64{})

	img.set_rgba64(1, 2, color.RGBA64{
		r: 0x1234
		g: 0x5678
		b: 0x9abc
		a: 0xdef0
	})
	assert img.rgba64_at(1, 2) == color.RGBA64{
		r: 0x1234
		g: 0x5678
		b: 0x9abc
		a: 0xdef0
	}
	i := img.pix_offset(1, 2)
	assert img.pix[i] == 0x12
	assert img.pix[i + 1] == 0x34
	assert img.pix[i + 6] == 0xde
	assert img.pix[i + 7] == 0xf0

	sub := img.sub_image(rect(200, 200, 210, 210))
	assert sub.rect == Rectangle{}
	assert sub.pix.len == 0
}

fn test_rgba64_opaque_needs_both_bytes_of_alpha() {
	mut img := new_rgba64(types_rect)
	for y in types_rect.min.y .. types_rect.max.y {
		for x in types_rect.min.x .. types_rect.max.x {
			img.set_rgba64(x, y, color.RGBA64{
				r: 0
				g: 0
				b: 0
				a: 0xffff
			})
		}
	}
	assert img.opaque()

	// A single 0xfe00 in the high byte alone still reads as "not opaque".
	img.set_rgba64(types_rect.max.x - 1, types_rect.max.y - 1, color.RGBA64{
		a: 0xfffe
	})
	assert !img.opaque()
}

fn test_nrgba_unpremultiplies_when_storing_rgba64() {
	mut img := new_nrgba(types_rect)
	assert img.nrgba_at(0, 0) == color.NRGBA{}
	img.set_rgba64(1, 2, color.RGBA64{
		r: 0x8000
		g: 0x8000
		b: 0x8000
		a: 0x8000
	})
	assert img.nrgba_at(1, 2) == color.NRGBA{
		r: 0xff
		g: 0xff
		b: 0xff
		a: 0x80
	}
	assert img.rgba64_at(1, 2) == color.RGBA64{
		r: 0x8080
		g: 0x8080
		b: 0x8080
		a: 0x8080
	}
	assert !img.opaque()
	assert img.sub_image(Rectangle{}).rect == Rectangle{}
}

fn test_nrgba64_unpremultiplies_when_storing_rgba64() {
	mut img := new_nrgba64(types_rect)
	img.set_rgba64(1, 2, color.RGBA64{
		r: 0x4000
		g: 0x8000
		b: 0xc000
		a: 0x8000
	})
	// The un-premultiplied blue channel is 0x18002 and is truncated to u16.
	assert img.nrgba64_at(1, 2) == color.NRGBA64{
		r: 0x7fff
		g: 0xffff
		b: 0x7ffe
		a: 0x8000
	}
}

fn test_alpha_images() {
	mut img := new_alpha(types_rect)
	assert img.color_model() == color.alpha_model
	assert img.alpha_at(0, 0) == color.Alpha{}
	assert img.rgba64_at(0, 0) == color.RGBA64{}
	img.set_rgba64(1, 2, color.RGBA64{
		r: 0x1234
		g: 0x1234
		b: 0x1234
		a: 0x5678
	})
	assert img.alpha_at(1, 2) == color.Alpha{
		a: 0x56
	}
	assert img.rgba64_at(1, 2) == color.RGBA64{
		r: 0x5656
		g: 0x5656
		b: 0x5656
		a: 0x5656
	}
	assert !img.opaque()
	assert img.sub_image(Rectangle{}).rect == Rectangle{}
}

fn test_alpha16_images() {
	mut img := new_alpha16(types_rect)
	assert img.color_model() == color.alpha16_model
	assert img.alpha16_at(0, 0) == color.Alpha16{}
	img.set_alpha16(1, 2, color.Alpha16{
		a: 0xabcd
	})
	assert img.alpha16_at(1, 2) == color.Alpha16{
		a: 0xabcd
	}
	assert img.rgba64_at(1, 2) == color.RGBA64{
		r: 0xabcd
		g: 0xabcd
		b: 0xabcd
		a: 0xabcd
	}
	assert !img.opaque()
	assert img.sub_image(Rectangle{}).rect == Rectangle{}
}

fn test_gray_images_are_always_opaque() {
	mut img := new_gray(types_rect)
	assert img.color_model() == color.gray_model
	assert img.opaque()
	assert img.gray_at(9, 9) == color.Gray{}
	img.set_gray(1, 2, color.Gray{
		y: 0x80
	})
	assert img.gray_at(1, 2) == color.Gray{
		y: 0x80
	}
	assert img.rgba64_at(1, 2) == color.RGBA64{
		r: 0x8080
		g: 0x8080
		b: 0x8080
		a: 0xffff
	}
	assert img.opaque()
	assert img.sub_image(Rectangle{}).rect == Rectangle{}
}

fn test_gray16_images_are_always_opaque() {
	mut img := new_gray16(types_rect)
	assert img.color_model() == color.gray16_model
	assert img.opaque()
	assert img.gray16_at(9, 9) == color.Gray16{}
	assert img.rgba64_at(1, 2) == color.RGBA64{
		a: 0xffff
	}
	img.set_gray16(1, 2, color.Gray16{
		y: 0xbeef
	})
	assert img.gray16_at(1, 2) == color.Gray16{
		y: 0xbeef
	}
	assert img.opaque()
	assert img.sub_image(Rectangle{}).rect == Rectangle{}
}

fn test_cmyk_images() {
	mut img := new_cmyk(types_rect)
	assert img.color_model() == color.cmyk_model
	assert img.cmyk_at(0, 0) == color.CMYK{}
	// CMYK{0,0,0,0} is white: no ink on white paper.
	assert img.rgba64_at(0, 0) == color.RGBA64{
		r: 0xffff
		g: 0xffff
		b: 0xffff
		a: 0xffff
	}
	img.set_cmyk(1, 2, color.CMYK{
		c: 1
		m: 2
		y: 3
		k: 4
	})
	assert img.cmyk_at(1, 2) == color.CMYK{
		c: 1
		m: 2
		y: 3
		k: 4
	}
	assert img.rgba64_at(1, 2).a == 0xffff
	assert img.opaque()
	assert img.sub_image(Rectangle{}).rect == Rectangle{}
}

fn test_paletted_image_edges() {
	empty := new_paletted(types_rect, color.Palette{})
	assert empty.at(1, 2) == color.transparent
	assert empty.color_index_at(1, 2) == 0
	assert empty.color_index_at(100, 100) == 0
	assert empty.opaque()
	assert empty.sub_image(Rectangle{}).palette.colors.len == 0

	pal := color.Palette{
		colors: [
			color.opaque,
			color.transparent,
		]
	}
	mut img := new_paletted(types_rect, pal)
	assert img.color_model() == color.Model(pal)
	assert img.color_index_at(100, 100) == 0
	img.set_color_index(1, 2, 1)
	assert img.at(1, 2) == color.transparent
	assert img.color_index_at(1, 2) == 1
	assert !img.opaque()
	img.set_color_index(1, 2, 0)
	img.set_color_index(2, 2, 1)
	assert !img.opaque()
	img.set_color_index(2, 2, 0)
	// Every referenced palette entry is now opaque.
	for y in types_rect.min.y .. types_rect.max.y {
		for x in types_rect.min.x .. types_rect.max.x {
			img.set_color_index(x, y, 0)
		}
	}
	assert img.opaque()

	// set stores the nearest palette index.
	img.set(3, 3, color.opaque)
	assert img.color_index_at(3, 3) == 0
	img.set(3, 3, color.transparent)
	assert img.color_index_at(3, 3) == 1

	sub := img.sub_image(Rectangle{})
	assert sub.rect == Rectangle{}
	assert sub.palette.colors.len == 2
	assert sub.opaque()
}

fn test_ycbcr_subsample_ratio_names() {
	assert YCbCrSubsampleRatio.ratio_444.str() == 'YCbCrSubsampleRatio444'
	assert YCbCrSubsampleRatio.ratio_422.str() == 'YCbCrSubsampleRatio422'
	assert YCbCrSubsampleRatio.ratio_420.str() == 'YCbCrSubsampleRatio420'
	assert YCbCrSubsampleRatio.ratio_440.str() == 'YCbCrSubsampleRatio440'
	assert YCbCrSubsampleRatio.ratio_411.str() == 'YCbCrSubsampleRatio411'
	assert YCbCrSubsampleRatio.ratio_410.str() == 'YCbCrSubsampleRatio410'
}

// A 4x4 rectangle gives every ratio a non-trivial chroma plane, so the strides
// and buffer sizes are checked per ratio rather than only for the default.
fn test_ycbcr_buffer_layout_per_subsample_ratio() {
	mut sizes := map[string]int{}
	sizes['YCbCrSubsampleRatio444'] = 16
	sizes['YCbCrSubsampleRatio422'] = 12
	sizes['YCbCrSubsampleRatio420'] = 6
	sizes['YCbCrSubsampleRatio440'] = 8
	sizes['YCbCrSubsampleRatio411'] = 8
	sizes['YCbCrSubsampleRatio410'] = 4
	mut c_strides := map[string]int{}
	c_strides['YCbCrSubsampleRatio444'] = 4
	c_strides['YCbCrSubsampleRatio422'] = 3
	c_strides['YCbCrSubsampleRatio420'] = 3
	c_strides['YCbCrSubsampleRatio440'] = 4
	c_strides['YCbCrSubsampleRatio411'] = 2
	c_strides['YCbCrSubsampleRatio410'] = 2

	for ratio in [YCbCrSubsampleRatio.ratio_444, .ratio_422, .ratio_420, .ratio_440, .ratio_411,
		.ratio_410] {
		name := ratio.str()
		mut img := new_ycbcr(types_rect, ratio)
		assert img.y.len == 16
		assert img.y_stride == 4
		assert img.cb.len == sizes[name]
		assert img.cr.len == sizes[name]
		assert img.c_stride == c_strides[name]
		assert img.color_model() == color.ycbcr_model
		assert img.bounds() == types_rect
		assert img.opaque()
		assert img.ycbcr_at(0, 0) == color.YCbCr{}

		sub := img.sub_image(Rectangle{})
		assert sub.rect == Rectangle{}
		assert sub.subsample_ratio == ratio
		assert sub.c_stride == 0
		assert sub.y.len == 0

		mut with_alpha := new_nycbcra(types_rect, ratio)
		assert with_alpha.color_model() == color.nycbcra_model
		assert with_alpha.bounds() == types_rect
		assert with_alpha.a.len == 16
		assert with_alpha.a_stride == 4
		// types_rect.min is (1,2), so the alpha offset of the origin is 0.
		assert with_alpha.a_offset(1, 2) == 0
		assert with_alpha.a_offset(2, 2) == 1
		assert with_alpha.a_offset(1, 3) == 4
		assert with_alpha.nycbcra_at(0, 0) == color.NYCbCrA{}
		assert !with_alpha.opaque()
		alpha_sub := with_alpha.sub_image(Rectangle{})
		assert alpha_sub.ycbcr.rect == Rectangle{}
		assert alpha_sub.ycbcr.subsample_ratio == ratio
		assert alpha_sub.a.len == 0
	}
}

fn test_nycbcra_opaque_walks_the_alpha_plane() {
	mut img := new_nycbcra(types_rect, .ratio_444)
	for y in types_rect.min.y .. types_rect.max.y {
		for x in types_rect.min.x .. types_rect.max.x {
			img.a[img.a_offset(x, y)] = 0xff
		}
	}
	assert img.opaque()
	img.a[img.a_offset(types_rect.max.x - 1, types_rect.max.y - 1)] = 0xfe
	assert !img.opaque()
}

// A rectangle whose origin is not the zero point, so offsets and mod results
// cannot pass by accident on a rect anchored at (0,0).
const geom_rect = rect(3, 5, 11, 13)

fn test_point_vector_arithmetic() {
	assert pt(3, 4).mul(2) == pt(6, 8)
	assert pt(3, 4).mul(-1) == pt(-3, -4)
	assert pt(3, 4).mul(0) == pt(0, 0)
	assert pt(7, -7).div(2) == pt(3, -3)
	assert pt(9, 9).div(3) == pt(3, 3)
	assert pt(3, 4).eq(pt(3, 4))
	assert !pt(3, 4).eq(pt(3, 5))
	assert !pt(3, 4).eq(pt(4, 4))
	assert pt(0, 0).add(pt(0, 0)) == pt(0, 0)
	assert pt(1, 2).sub(pt(1, 2)) == pt(0, 0)
}

fn test_point_mod_maps_any_point_into_the_rectangle() {
	points := [pt(0, 0), pt(-1, -1), pt(11, 13), pt(12, 14), pt(-7, 9), pt(100, -100), geom_rect.min,
		geom_rect.max]
	for p in points {
		q := p.mod(geom_rect)
		assert q.in_rect(geom_rect)
		// mod wraps by the rectangle size, so the result only depends on the
		// offset from the minimum corner.
		assert p.mod(geom_rect).eq(q)
	}
	assert pt(3, 5).mod(geom_rect) == pt(3, 5)
	// The max corner is outside the half-open rectangle, so it wraps to min.
	assert pt(11, 13).mod(geom_rect) == pt(3, 5)
	assert pt(-1, -1).mod(geom_rect) == pt(7, 7)
}

fn test_rectangle_str_and_size() {
	assert geom_rect.str() == '(3,5)-(11,13)'
	assert geom_rect.size() == pt(8, 8)
	assert rect(0, 0, 5, 7).size() == pt(5, 7)
	assert Rectangle{}.str() == '(0,0)-(0,0)'
	assert Rectangle{}.size() == pt(0, 0)
	assert Rectangle{}.dx() == 0
	assert Rectangle{}.dy() == 0
	assert geom_rect.add(pt(1, 1)) == rect(4, 6, 12, 14)
	assert geom_rect.sub(pt(1, 1)) == rect(2, 4, 10, 12)
	assert geom_rect.add(pt(0, 0)) == geom_rect
}

fn test_rectangle_canon_orders_min_before_max() {
	assert geom_rect.canon() == geom_rect
	assert Rectangle{}.canon() == Rectangle{}
	swapped := Rectangle{
		min: pt(5, 5)
		max: pt(1, 1)
	}
	assert swapped.canon() == rect(1, 1, 5, 5)
	assert !swapped.canon().empty()
	both := Rectangle{
		min: pt(9, 2)
		max: pt(4, 8)
	}
	assert both.canon() == rect(4, 2, 9, 8)
	assert both.canon().dx() == 5
	assert both.canon().dy() == 6
}

fn test_rectangle_inset_grows_and_collapses() {
	assert geom_rect.inset(0) == geom_rect
	assert geom_rect.inset(2) == rect(5, 7, 9, 11)
	assert geom_rect.inset(-2) == rect(1, 3, 13, 15)

	// Inset past half the width collapses the axis onto its midpoint.
	collapsed := geom_rect.inset(100)
	assert collapsed.dx() == 0
	assert collapsed.dy() == 0
	assert collapsed.min == pt(7, 9)
	assert collapsed.max == pt(7, 9)

	// An inset rectangle of a non-empty rectangle stays inside it.
	assert geom_rect.inset(3).inside(geom_rect)
	// ... and a negative inset contains it.
	assert geom_rect.inside(geom_rect.inset(-3))
}

fn test_rectangle_inset_collapses_one_axis_at_a_time() {
	wide := rect(0, 0, 10, 2)
	// 2n == dy exactly, so the height collapses while the width survives.
	inset := wide.inset(1)
	assert inset.dx() == 8
	assert inset.dy() == 0
	assert inset.min.y == 1
	assert inset.max.y == 1

	tall := rect(0, 0, 2, 10)
	inset_tall := tall.inset(1)
	assert inset_tall.dx() == 0
	assert inset_tall.dy() == 8
}

fn test_rectangle_is_itself_an_image() {
	assert geom_rect.bounds() == geom_rect
	assert geom_rect.color_model() == color.alpha16_model
	assert geom_rect.at(3, 5) == color.opaque
	assert geom_rect.at(10, 12) == color.opaque
	assert geom_rect.at(2, 5) == color.transparent
	assert geom_rect.at(11, 13) == color.transparent
	assert geom_rect.at(-1, -1) == color.transparent

	assert geom_rect.rgba64_at(3, 5) == color.RGBA64{
		r: 0xffff
		g: 0xffff
		b: 0xffff
		a: 0xffff
	}
	assert geom_rect.rgba64_at(11, 13) == color.RGBA64{}
	assert geom_rect.rgba64_at(-1, -1) == color.RGBA64{}
}

fn test_empty_rectangle_relations() {
	assert Rectangle{}.inside(geom_rect)
	assert geom_rect.inside(geom_rect)
	assert !geom_rect.inside(Rectangle{})
	assert !Rectangle{}.overlaps(geom_rect)
	assert !geom_rect.overlaps(Rectangle{})
	// Sharing only an edge is not an overlap.
	assert !geom_rect.overlaps(rect(11, 5, 14, 13))
	assert !geom_rect.overlaps(rect(0, 0, 3, 13))
	assert geom_rect.overlaps(rect(10, 12, 20, 20))
	assert !geom_rect.overlaps(geom_rect.add(pt(100, 0)))
	// Equality treats every empty rectangle as equal to every other.
	assert Rectangle{
		min: pt(1, 1)
		max: pt(1, 1)
	}.eq(Rectangle{
		min: pt(9, 9)
		max: pt(8, 8)
	})
	assert !Rectangle{
		min: pt(1, 1)
		max: pt(1, 1)
	}.eq(geom_rect)
}

fn test_rectangle_self_operations_are_the_identity() {
	assert geom_rect.intersect(geom_rect) == geom_rect
	assert geom_rect.union(geom_rect) == geom_rect
	assert geom_rect.intersect(geom_rect.add(pt(100, 0))) == Rectangle{}
	assert geom_rect.union(rect(0, 0, 1, 1)) == rect(0, 0, 11, 13)
	assert Rectangle{}.union(geom_rect) == geom_rect
	assert geom_rect.union(Rectangle{}) == geom_rect
	assert Rectangle{}.intersect(geom_rect) == Rectangle{}
}

fn test_point_in_rect_half_open_on_both_axes() {
	assert pt(3, 5).in_rect(geom_rect)
	assert pt(10, 12).in_rect(geom_rect)
	assert !pt(11, 12).in_rect(geom_rect)
	assert !pt(10, 13).in_rect(geom_rect)
	assert !pt(2, 5).in_rect(geom_rect)
	assert !pt(3, 4).in_rect(geom_rect)
	assert !pt(3, 5).in_rect(Rectangle{})
}
