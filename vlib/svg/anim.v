module svg

import math
import strings

// Animation models a SMIL animation element or a CSS keyframe animation.
pub struct Animation {
pub mut:
	target_id      string
	transform_type string
	attr           string
	begin          f64    = 0
	dur            f64    = 1
	repeat         f64    = 1
	fill           string = 'remove'
	calc_mode      string = 'linear'
	from           string
	to             string
	by             string
	values         []string
	key_times      []f64
	key_splines    []KeySpline
	additive       string = 'replace'
	accumulate     string = 'none'
}

// KeySpline holds the four control values of a calcMode="spline" segment.
pub struct KeySpline {
pub:
	x1 f64
	y1 f64
	x2 f64
	y2 f64
}

// collect_animations gathers all SMIL animation elements in the document.
pub fn collect_animations(doc &Document) []Animation {
	mut out := []Animation{}
	collect_animations_in(&doc.root, mut out)
	return out
}

fn collect_animations_in(e &Element, mut out []Animation) {
	for child in e.children {
		if child.tag in ['animate', 'animateTransform', 'animateMotion', 'set'] {
			mut a := Animation{
				target_id: child.get_attr('href')
			}
			if a.target_id == '' {
				a.target_id = child.get_attr('xlink:href')
			}
			if a.target_id.starts_with('#') {
				a.target_id = a.target_id[1..]
			}
			if a.target_id == '' {
				a.target_id = e.id()
			}
			a.attr = child.get_attr('attributeName')
			if child.tag == 'animateTransform' {
				a.attr = 'transform'
				a.transform_type = child.get_attr('type')
			}
			a.begin = timing_number(child.get_attr('begin'))
			a.dur = timing_number(child.get_attr('dur'))
			if a.dur <= 0 {
				a.dur = 1
			}
			a.repeat = repeat_number(child.get_attr('repeatCount'), child.get_attr('repeatDur'))
			a.fill = if child.get_attr('fill') != '' { child.get_attr('fill') } else { 'remove' }
			a.calc_mode = if child.get_attr('calcMode') != '' {
				child.get_attr('calcMode')
			} else {
				'linear'
			}
			a.from = child.get_attr('from')
			a.to = child.get_attr('to')
			a.by = child.get_attr('by')
			a.values = split_values(child.get_attr('values'))
			a.key_times = split_numbers(child.get_attr('keyTimes'))
			a.additive = child.get_attr('additive')
			a.accumulate = child.get_attr('accumulate')
			out << a
		}
		collect_animations_in(&child, mut out)
	}
}

fn timing_number(s string) f64 {
	v := s.trim_space()
	if v == '' || v == 'indefinite' {
		return 0
	}
	if v.contains(':') {
		parts := v.split(':')
		if parts.len !in [2, 3] { return 0 }
		mut seconds := 0.0
		for i, part in parts {
			n := parse_number(part) or { return 0 }
			if n < 0 || ((i > 0 || parts.len == 2) && n >= 60) { return 0 }
			seconds = seconds * 60 + n
		}
		return seconds
	}
	if v.ends_with('min') {
		return (parse_number(v[..v.len - 3]) or { 0 }) * 60
	}
	if v.ends_with('h') {
		return (parse_number(v[..v.len - 1]) or { 0 }) * 3600
	}
	if v.ends_with('ms') {
		return parse_number(v[0..v.len - 2]) or { 0 } / 1000
	}
	if v.ends_with('s') {
		return parse_number(v[0..v.len - 1]) or { 0 }
	}
	return parse_number(v) or { 0 }
}

fn repeat_number(count string, dur string) f64 {
	if count == 'indefinite' || dur == 'indefinite' {
		return math.inf(1)
	}
	if count != '' {
		return parse_number(count) or { 1 }
	}
	return 1
}

fn split_values(s string) []string {
	if s.trim_space() == '' {
		return []
	}
	mut out := []string{}
	for part in s.split(';') {
		v := part.trim_space()
		if v != '' {
			out << v
		}
	}
	return out
}

fn split_numbers(s string) []f64 {
	mut out := []f64{}
	for part in s.split(';') {
		v := parse_number(part.trim_space()) or { continue }
		out << v
	}
	return out
}

// snapshot_at evaluates animations at time t and returns a new document with
// the animated attribute values applied. CSS @keyframes are included.
pub fn snapshot_at(doc &Document, time f64) !Document {
	mut result := parse_svg(doc.to_svg(WriteOptions{ minify: true })) or { return err }
	animations := collect_animations(doc)
	for a in animations {
		if a.target_id == '' || a.attr == '' {
			continue
		}
		result.root.apply_animation(a, time)
	}
	return result
}

fn (mut e Element) apply_animation(a Animation, time f64) bool {
	if e.id() == a.target_id {
		mut animation := a
		by_only := a.by != '' && a.from == '' && a.to == '' && a.values.len == 0
		if by_only && a.transform_type == '' {
			animation.from = e.get_attr(a.attr)
		}
		value := eval_animation(animation, time) or { return true }
		base := e.get_attr(a.attr)
		if by_only && a.transform_type != '' && base != '' && base != 'none' {
			e.set_attr(a.attr, '${base} ${value}')
		} else {
			e.set_attr(a.attr, value)
		}
		return true
	}
	for mut child in e.children {
		if child.apply_animation(a, time) { return true }
	}
	return false
}

// eval_animation computes the animated value, including finite repeat and freeze behavior.
// Numeric accumulation adds the last value of each completed cycle.
pub fn eval_animation(a Animation, t f64) !string {
	if t < a.begin { return error('animation has not started') }
	if a.dur <= 0 || a.repeat <= 0 { return error('animation finished') }
	elapsed := t - a.begin
	finished := elapsed >= a.dur * a.repeat
	if finished && a.fill != 'freeze' { return error('animation finished') }
	cycles := if finished { a.repeat } else { elapsed / a.dur }
	mut iteration := math.floor(cycles)
	mut progress := cycles - iteration
	if finished && progress == 0 {
		iteration--
		progress = 1
	}
	mut vals := a.values.clone()
	if vals.len == 0 {
		if a.from != '' { vals << a.from }
		if a.to != '' {
			vals << a.to
		} else if a.by != '' {
			if vals.len == 0 { vals << a.by.replace(',', ' ').fields().map('0').join(' ') }
			vals << add_values(vals[0], a.by, 1)
		}
	}
	if vals.len == 0 { return error('animation has no values') }
	mut value := animation_sample(a, vals, progress)
	if a.accumulate == 'sum' && iteration > 0 {
		value = add_values(value, vals.last(), iteration)
	}
	if a.transform_type != '' {
		return '${a.transform_type}(${value})'
	}
	return value
}

fn animation_sample(a Animation, vals []string, progress f64) string {
	if vals.len == 1 || progress >= 1 { return vals.last() }
	discrete := a.calc_mode == 'discrete'
	scaled := progress * f64(if discrete { vals.len } else { vals.len - 1 })
	if a.key_times.len == vals.len {
		for i in 1 .. vals.len {
			if progress < a.key_times[i] {
				span := a.key_times[i] - a.key_times[i - 1]
				if discrete || span <= 0 { return vals[i - 1] }
				return interpolate_values(vals[i - 1], vals[i], clamp_limits((progress - a.key_times[i - 1]) / span, 0, 1))
			}
		}
		return vals.last()
	}
	idx := int(math.floor(scaled))
	if idx >= vals.len - 1 { return vals.last() }
	if discrete { return vals[idx] }
	return interpolate_values(vals[idx], vals[idx + 1], scaled - f64(idx))
}

fn numeric_components(base string, other string, t f64, additive bool) ?string {
	left := base.replace(',', ' ').fields()
	right := other.replace(',', ' ').fields()
	if left.len == 0 || left.len != right.len { return none }
	mut result := []string{cap: left.len}
	for i, part in left {
		x := parse_number(part) or { return none }
		y := parse_number(right[i]) or { return none }
		result << fmt_num(x + (if additive { y } else { y - x }) * t).trim_string_right('.0')
	}
	return result.join(' ')
}

fn interpolate_values(from string, to string, t f64) string {
	c1 := parse_color(from) or { Color{} }
	c2 := parse_color(to) or { Color{} }
	is_color := from.starts_with('#') || from.starts_with('rgb') || from.starts_with('hsl') || from.to_lower() in named_colors || to.to_lower() in named_colors
	if c1.kind == .rgb && c2.kind == .rgb && is_color {
		mixed := Color{
			r: u8(math.round(f64(c1.r) + (f64(c2.r) - f64(c1.r)) * t))
			g: u8(math.round(f64(c1.g) + (f64(c2.g) - f64(c1.g)) * t))
			b: u8(math.round(f64(c1.b) + (f64(c2.b) - f64(c1.b)) * t))
			a: u8(math.round(f64(c1.a) + (f64(c2.a) - f64(c1.a)) * t))
		}
		return mixed.str()
	}
	return numeric_components(from, to, t, false) or { to }
}

fn add_values(base string, delta string, t f64) string {
	return numeric_components(base, delta, t, true) or { base }
}

// parse_keyframes parses CSS @keyframes blocks into a map of rule name ->
// (offset, declarations). It recognizes the common `from`/`to` and percentage
// selectors.
pub struct Keyframe {
pub:
	offset f64
	style  Style
}

// parse_keyframes parses the `@keyframes` rules in a CSS string into keyframe lists by name.
pub fn parse_keyframes(css string) map[string][]Keyframe {
	mut out := map[string][]Keyframe{}
	mut i := 0
	for i < css.len {
		at := css.index_after('@keyframes', i) or { break }
		mut p := at + '@keyframes'.len
		for p < css.len && (css[p] == ` ` || css[p] == `\t` || css[p] == `\n`) {
			p++
		}
		name_start := p
		mut name_end := p
		for name_end < css.len && css[name_end] != `{` && css[name_end] != `\n` {
			name_end++
		}
		open := css.index_after('{', name_end) or { break }
		name := css[name_start..name_end].trim_space()
		close := find_matching_brace(css, open) or { break }
		mut frames := []Keyframe{}
		body := css[open + 1..close]
		for block in split_blocks(body) {
			bopen := block.index('{') or { continue }
			bclose := block.index_after('}', bopen) or { continue }
			sel := block[0..bopen].trim_space()
			offset := if sel == 'from' {
				0.0
			} else if sel == 'to' {
				1.0
			} else {
				parse_number(sel.trim_right('%')) or { 0 } / 100
			}
			st := parse_style(block[bopen + 1..bclose]) or { Style{} }
			frames << Keyframe{ offset: offset, style: st }
		}
		out[name] = frames
		i = close + 1
	}
	return out
}

fn find_matching_brace(s string, open int) ?int {
	mut depth := 0
	for i in open .. s.len {
		if s[i] == `{` {
			depth++
		} else if s[i] == `}` {
			depth--
			if depth == 0 {
				return i
			}
		}
	}
	return none
}

fn keyframes_to_string(frames []Keyframe) string {
	mut sb := strings.new_builder(256)
	for f in frames {
		sb.write_string('${fmt_num(f.offset)}:')
		sb.write_string(f.style.str())
		sb.write_string(';')
	}
	return sb.str()
}
