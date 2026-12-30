module svg

import math
import strings

// Animation models a SMIL animation element or a CSS keyframe animation.
pub struct Animation {
pub mut:
	target_id      string
	target_path    []int
	kind           string
	path_attr      string
	rotate         string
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
	collect_animations_in(&doc.root, mut out, [])
	return out
}

fn collect_animations_in(e &Element, mut out []Animation, path []int) {
	for i, child in e.children {
		mut child_path := path.clone()
		child_path << i
		if child.tag in ['animate', 'animateTransform', 'animateMotion', 'set'] {
			mut a := Animation{
				target_id:   child.get_attr('href')
				target_path: path.clone()
				kind:        child.tag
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
			if child.tag == 'animateMotion' {
				a.path_attr = child.get_attr('path')
				a.rotate = child.get_attr('rotate')
			}
			a.begin = timing_number(child.get_attr('begin'))
			dur_s := child.get_attr('dur')
			if dur_s == 'indefinite' {
				a.dur = math.inf(1)
			} else if dur_s == '' {
				// <set> without dur is indefinite; other animations default to 1s.
				a.dur = if child.tag == 'set' { math.inf(1) } else { 1 }
			} else {
				a.dur = timing_number(dur_s)
			}
			a.repeat = repeat_number(child.get_attr('repeatCount'),
				child.get_attr('repeatDur'), a.dur)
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
			a.key_splines = parse_key_splines(child.get_attr('keySplines'))
			a.additive = child.get_attr('additive')
			a.accumulate = child.get_attr('accumulate')
			out << a
		}
		collect_animations_in(&child, mut out, child_path)
	}
}

fn parse_key_splines(s string) []KeySpline {
	mut out := []KeySpline{}
	for part in s.split(',') {
		nums := parse_number_list(part)
		if nums.len >= 4 {
			out << KeySpline{ x1: nums[0], y1: nums[1], x2: nums[2], y2: nums[3] }
		}
	}
	return out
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

fn repeat_number(count string, dur string, dur_seconds f64) f64 {
	if count == 'indefinite' || dur == 'indefinite' {
		return math.inf(1)
	}
	mut by_count := 0.0
	mut has_count := false
	if count != '' {
		by_count = parse_number(count) or { 1 }
		has_count = true
	}
	if dur != '' && dur_seconds > 0 && dur_seconds < 1e100 {
		by_dur := timing_number(dur) / dur_seconds
		if has_count {
			return math.min(by_count, by_dur)
		}
		return by_dur
	}
	if has_count {
		return by_count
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
	animations := collect_animations(&result)
	for i in 0 .. animations.len {
		mut a := animations[i]
		if a.target_id != '' {
			if p := find_path_by_id(&result.root, a.target_id, []) {
				a.target_path = p
			}
		}
		if a.kind == 'animateMotion' {
			apply_at_path(mut result.root, a.target_path, a, time, result.css, true)
			continue
		}
		if a.attr == '' {
			continue
		}
		apply_at_path(mut result.root, a.target_path, a, time, result.css, false)
	}
	apply_css_animations(mut result, time)
	return result
}

fn find_path_by_id(e &Element, id string, path []int) ?[]int {
	if e.id() == id {
		return path
	}
	for i, child in e.children {
		mut next_path := path.clone()
		next_path << i
		if p := find_path_by_id(&child, id, next_path) {
			return p
		}
	}
	return none
}

fn apply_at_path(mut e Element, path []int, a Animation, time f64, rules []CssRule,
	is_motion bool) {
	if path.len == 0 {
		if is_motion {
			apply_motion(mut e, a, time)
		} else {
			apply_animation_at(mut e, a, time, rules)
		}
		return
	}
	idx := path[0]
	if idx >= 0 && idx < e.children.len {
		apply_at_path(mut e.children[idx], path[1..], a, time, rules, is_motion)
	}
}

fn css_property_names() []string {
	return ['fill', 'stroke', 'stroke-width', 'opacity', 'fill-opacity', 'stroke-opacity', 'fill-rule',
		'stroke-linecap', 'stroke-linejoin', 'stroke-miterlimit', 'stroke-dasharray',
		'stroke-dashoffset', 'font-family', 'font-size', 'font-weight', 'text-anchor', 'filter',
		'clip-path', 'mask', 'display', 'visibility', 'stop-color', 'stop-opacity', 'color']
}

fn base_value(e &Element, attr string, rules []CssRule) string {
	if attr == '' {
		return ''
	}
	if attr in css_property_names() {
		v := computed_style(e, rules).get(attr)
		if v != '' {
			return v
		}
	}
	return e.get_attr(attr)
}

fn set_animated_value(mut e Element, attr string, value string) {
	e.set_attr(attr, value)
	if attr in css_property_names() {
		// Inline style wins over stylesheet rules in computed_style, so
		// animated values must land there to override a style attribute.
		e.style.set(attr, value)
	}
}

struct TransformPart {
	name string
	args []f64
}

// parse_transform_list splits a transform attribute into named functions.
fn parse_transform_list(input string) []TransformPart {
	mut out := []TransformPart{}
	mut s := input.trim_space()
	for s.len > 0 {
		p := skip_ws(s, 0)
		s = s[p..]
		if s.len == 0 {
			break
		}
		mut name_end := 0
		for name_end < s.len && ((s[name_end] >= `a` && s[name_end] <= `z`)
			|| (s[name_end] >= `A` && s[name_end] <= `Z`)) {
			name_end++
		}
		if name_end == 0 {
			break
		}
		name := s[0..name_end]
		mut p2 := skip_ws(s, name_end)
		if p2 >= s.len || s[p2] != `(` {
			break
		}
		p2++
		mut args := []f64{}
		for {
			p2 = skip_ws(s, p2)
			if p2 >= s.len {
				break
			}
			if s[p2] == `)` {
				p2++
				break
			}
			n := scan_number(s, p2) or { break }
			args << n.value
			p2 += n.consumed
			p2 = skip_ws(s, p2)
			if p2 < s.len && s[p2] == `,` {
				p2++
			}
		}
		out << TransformPart{ name: name, args: args }
		s = s[p2..]
	}
	return out
}

// transform_from_for_type extracts the numeric arguments of the base
// transform function of the given type, falling back to zeros of the
// arity of `to`.
fn transform_from_for_type(base string, typ string, to string) string {
	if base != '' {
		for part in parse_transform_list(base) {
			if part.name == typ {
				return part.args.map(fmt_num(it)).join(' ')
			}
		}
	}
	arity := parse_number_list(to).len
	return []string{len: math.max(1, arity), init: '0'}.join(' ')
}

fn apply_animation_at(mut e Element, a Animation, time f64, rules []CssRule) {
	mut animation := a
	base := base_value(&e, a.attr, rules)
	by_only := a.by != '' && a.from == '' && a.to == '' && a.values.len == 0
	if by_only && a.transform_type == '' {
		animation.from = base
	} else if a.to != '' && a.from == '' && a.by == '' && a.values.len == 0
		&& a.calc_mode != 'discrete' && a.kind != 'set' {
		// A `to`-only animation starts from the current value.
		if a.transform_type != '' {
			animation.from = transform_from_for_type(base, a.transform_type, a.to)
		} else {
			animation.from = base
		}
	}
	mut value := eval_animation(animation, time) or { return }
	if a.additive == 'sum' && !(by_only && a.transform_type == '') {
		if a.transform_type != '' {
			if base != '' && base != 'none' {
				value = '${base} ${value}'
			}
		} else if a.attr != '' && base != '' {
			if combined := numeric_components(base, value, 1, true) {
				value = combined
			}
		}
	} else if by_only && a.transform_type != '' && base != '' && base != 'none' {
		value = '${base} ${value}'
	}
	set_animated_value(mut e, a.attr, value)
}

// motion_progress returns the 0..1 progress of an animateMotion at time t.
fn motion_progress(a Animation, t f64) ?f64 {
	if t < a.begin || a.dur <= 0 || a.repeat <= 0 {
		return none
	}
	elapsed := t - a.begin
	finished := elapsed >= a.dur * a.repeat
	if finished && a.fill != 'freeze' {
		return none
	}
	cycles := if finished { a.repeat } else { elapsed / a.dur }
	mut iteration := math.floor(cycles)
	mut progress := cycles - iteration
	if finished && progress == 0 {
		iteration--
		progress = 1
	}
	if iteration < 0 {
		return none
	}
	return clamp_limits(progress, 0, 1)
}

fn apply_motion(mut e Element, a Animation, time f64) {
	progress := motion_progress(a, time) or { return }
	if a.path_attr == '' {
		return
	}
	p := parse_path(a.path_attr) or { return }
	polys := p.flatten(0.25)
	mut total := 0.0
	for poly in polys {
		for i in 1 .. poly.len {
			total += math.sqrt(f64(poly[i].x - poly[i - 1].x) * f64(poly[i].x - poly[i - 1].x) +
				f64(poly[i].y - poly[i - 1].y) * f64(poly[i].y - poly[i - 1].y))
		}
	}
	if total <= 0 {
		return
	}
	mut target := progress * total
	mut point := Vec2{}
	mut found := false
	for poly in polys {
		if found {
			break
		}
		for i in 1 .. poly.len {
			seg := math.sqrt(f64(poly[i].x - poly[i - 1].x) * f64(poly[i].x - poly[i - 1].x) +
				f64(poly[i].y - poly[i - 1].y) * f64(poly[i].y - poly[i - 1].y))
			if target <= seg {
				t := if seg > 0 { target / seg } else { 0 }
				point = Vec2{
					x: f32(f64(poly[i - 1].x) + (f64(poly[i].x) - f64(poly[i - 1].x)) * t)
					y: f32(f64(poly[i - 1].y) + (f64(poly[i].y) - f64(poly[i - 1].y)) * t)
				}
				found = true
				break
			}
			target -= seg
		}
	}
	if !found {
		point = polys.last().last()
	}
	mut t := 'translate(${fmt_num(f64(point.x))} ${fmt_num(f64(point.y))})'
	if a.rotate != '' && a.rotate != 'auto' {
		deg := parse_number(a.rotate) or { 0 }
		t += ' rotate(${fmt_num(deg)})'
	}
	base := e.get_attr('transform')
	e.set_attr('transform', if base != '' && base != 'none' { '${base} ${t}' } else { t })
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
	if finished && progress == 0 && iteration > 0 {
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

fn spline_progress(a Animation, interval int, local f64) f64 {
	if a.calc_mode != 'spline' || interval < 0 || interval >= a.key_splines.len {
		return local
	}
	ks := a.key_splines[interval]
	return cubic_bezier_y(local, ks.x1, ks.y1, ks.x2, ks.y2)
}

fn cubic_bezier_y(x f64, x1 f64, y1 f64, x2 f64, y2 f64) f64 {
	bx := fn [x1, x2] (t f64) f64 {
		return 3 * (1 - t) * (1 - t) * t * x1 + 3 * (1 - t) * t * t * x2 + t * t * t
	}
	by := fn [y1, y2] (t f64) f64 {
		return 3 * (1 - t) * (1 - t) * t * y1 + 3 * (1 - t) * t * t * y2 + t * t * t
	}
	mut lo := 0.0
	mut hi := 1.0
	for _ in 0 .. 24 {
		mid := (lo + hi) / 2
		if bx(mid) < x {
			lo = mid
		} else {
			hi = mid
		}
	}
	return by((lo + hi) / 2)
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
				mut local := clamp_limits((progress - a.key_times[i - 1]) / span, 0, 1)
				local = spline_progress(a, i - 1, local)
				return interpolate_values(vals[i - 1], vals[i], local)
			}
		}
		return vals.last()
	}
	idx := int(math.floor(scaled))
	if idx >= vals.len - 1 { return vals.last() }
	if discrete { return vals[idx] }
	local := spline_progress(a, idx, scaled - f64(idx))
	return interpolate_values(vals[idx], vals[idx + 1], local)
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
			st := parse_style(block[bopen + 1..bclose]) or { Style{} }
			for token in sel.split(',') {
				tok := token.trim_space()
				if tok == '' {
					continue
				}
				offset := if tok == 'from' {
					0.0
				} else if tok == 'to' {
					1.0
				} else {
					parse_number(tok.trim_right('%')) or { 0 } / 100
				}
				frames << Keyframe{ offset: offset, style: st }
			}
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

// --- CSS keyframe evaluation in snapshot_at ---

fn collect_style_texts(e &Element, mut out []string) {
	if e.tag == 'style' && e.text.trim_space() != '' {
		out << e.text
	}
	for i in 0 .. e.children.len {
		collect_style_texts(&e.children[i], mut out)
	}
}

fn apply_css_animations(mut doc Document, time f64) {
	mut texts := []string{}
	collect_style_texts(&doc.root, mut texts)
	if texts.len == 0 {
		return
	}
	frames := parse_keyframes(texts.join('\n'))
	if frames.len == 0 {
		return
	}
	apply_css_to_element(mut doc.root, frames, time, doc.css)
}

fn apply_css_to_element(mut e Element, frames map[string][]Keyframe, time f64,
	rules []CssRule) {
	if e.tag != 'style' && e.tag != 'title' && e.tag != 'desc' {
		st := computed_style(&e, rules)
		shorthand := st.get('animation')
		if shorthand != '' {
			apply_css_animation(mut e, shorthand, frames, time)
		}
	}
	for mut child in e.children {
		apply_css_to_element(mut child, frames, time, rules)
	}
}

fn apply_css_animation(mut e Element, shorthand string, frames map[string][]Keyframe,
	time f64) {
	mut name := ''
	mut duration := 0.0
	mut delay := 0.0
	mut iteration := 1.0
	mut fill_mode := 'none'
	mut duration_set := false
	for tok in shorthand.fields() {
		if tok in frames {
			name = tok
			continue
		}
		if tok.ends_with('ms') || tok.ends_with('s') {
			v := timing_number(tok)
			if !duration_set {
				duration = v
				duration_set = true
			} else if delay == 0 {
				delay = v
			}
			continue
		}
		if tok == 'infinite' {
			iteration = math.inf(1)
			continue
		}
		if tok in ['none', 'forwards', 'backwards', 'both'] {
			fill_mode = tok
			continue
		}
		if tok in ['linear', 'ease', 'ease-in', 'ease-out', 'ease-in-out', 'step-start', 'step-end'] {
			continue
		}
		v := parse_number(tok) or { continue }
		iteration = v
	}
	if name == '' || duration <= 0 || !(name in frames) {
		return
	}
	list := frames[name]
	if list.len == 0 {
		return
	}
	elapsed := time - delay
	if elapsed < 0 {
		if fill_mode in ['backwards', 'both'] {
			apply_keyframe_at(mut e, list, 0)
		}
		return
	}
	if iteration < 1e100 && elapsed >= duration * iteration {
		if fill_mode in ['forwards', 'both'] {
			apply_keyframe_at(mut e, list, 1)
		}
		return
	}
	progress := math.fmod(elapsed / duration, 1.0)
	apply_keyframe_at(mut e, list, progress)
}

fn apply_keyframe_at(mut e Element, list []Keyframe, progress f64) {
	if progress <= list[0].offset {
		for p in list[0].style.props {
			e.style.set(p.name, p.value)
		}
		return
	}
	if progress >= list.last().offset {
		for p in list.last().style.props {
			e.style.set(p.name, p.value)
		}
		return
	}
	for i in 1 .. list.len {
		if progress <= list[i].offset {
			prev := list[i - 1]
			next := list[i]
			span := next.offset - prev.offset
			local := if span > 0 { (progress - prev.offset) / span } else { 0 }
			mut seen := map[string]bool{}
			for p in prev.style.props {
				seen[p.name] = true
				nv := next.style.get(p.name)
				e.style.set(p.name, interpolate_values(p.value,
					if nv != '' { nv } else { p.value }, local))
			}
			for p in next.style.props {
				if !(p.name in seen) {
					pv := prev.style.get(p.name)
					e.style.set(p.name, interpolate_values(if pv != '' { pv } else { p.value }, p.value, local))
				}
			}
			return
		}
	}
}
