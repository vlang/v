module main

import os
import time
import v.cmdexec

const vox_constructs_compiler_env = {
	'VFLAGS':  ''
	'VOSARGS': ''
}

const vox_constructs_primary_source = r'module main

import json2
import m

const enabled = "a" == "b"
	|| "c" == "c"

__global wake_count = 0
__global wake_ = fn () {
	wake_count++
}

enum Key {
	accept
	cache_control
}

struct Length {
	px f64
}

fn (l Length) is_absolute() bool {
	return l.px > 0
}

struct LengthValue {
	length_ Length
}

struct OtherValue {
	name string
}

type StyleValue = LengthValue | OtherValue

struct Box {
	value StyleValue
}

struct Rgb {
	r    []int
	name ?string
}

struct Kw {
	k int
}

type Value = Kw | Rgb

struct Holder {
	value Value
}

struct State {
mut:
	rerr ?IError
}

fn absolute(box &Box) ?f64 {
	if box.value !is LengthValue || !box.value.length_.is_absolute() {
		return none
	}
	return box.value.length_.px * 2
}

fn same(a &Holder, b &Holder) bool {
	return match a.value {
		Kw {
			if b.value is Kw { a.value.k == b.value.k } else { false }
		}
		Rgb {
			if b.value is Rgb { a.value == b.value } else { false }
		}
	}
}

fn headers(values map[Key]string) map[Key]string {
	return values
}

fn walk(mut out []int, values []int) {
	defer {
		for value in values {
			if value < 0 {
				break
			}
			out << value
		}
	}
}

fn check_primary() {
	assert enabled
	wake_()
	wake_()
	assert wake_count == 2
	assert m.bridge_value() == 7
	assert json2.encode(m.Color.red) == "\"Red\""
	assert json2.encode(m.Color.green) == "\"green\""
	assert json2.encode(m.Level.high) == "1"
	color := m.Color.from_string("green") or { return }
	assert color == .green
	missing := m.Color.from_string("blue") or { m.Color.none }
	assert missing == .none
	checked := m.Color.from(2) or { panic(err) }
	assert checked == .green
	rejected := m.Color.from(1 << 32) or {
		assert err.msg() == "invalid value"
		m.Color.red
	}
	assert rejected == .red
	from_text := m.Color.from("green") or { panic(err) }
	assert from_text == .green
	bad_text := m.Color.from("blue") or {
		assert err.msg() == "invalid value"
		m.Color.red
	}
	assert bad_text == .red
	filter := m.Filter.from(3) or { panic(err) }
	assert filter == m.Filter.first | m.Filter.second
	outside_mask := m.Filter.from(4) or { m.Filter.second }
	assert outside_mask == .second
	empty_filter := m.Filter.from("") or { panic(err) }
	assert u64(empty_filter) == 0
	counts := map[string]int{
		"a": 1
		"b": 2
	}
	assert counts["b"] == 2
	assert json2.encode(map[string]int{
		"x": 3
	}) == "{\"x\":3}"
	selected := headers({
		.accept:        "text/plain"
		.cache_control: "no-cache"
	})
	assert selected[.accept] == "text/plain"
	assert selected[.cache_control] == "no-cache"
	assert absolute(&Box{LengthValue{Length{3}}}) or { -1 } == 6
	assert absolute(&Box{OtherValue{"x"}}) or { -1 } == -1
	rgb := &Holder{Rgb{[1, 2], "n"}}
	assert same(rgb, &Holder{Rgb{[1, 2], "n"}})
	assert !same(rgb, &Holder{Rgb{[1, 3], "n"}})
	assert !same(rgb, &Holder{Kw{1}})
	mut out := []int{}
	walk(mut out, [1, 2, -1, 3])
	assert out == [1, 2]
	mut state := State{}
	assert state.rerr == none
	state.rerr = error("closed")
	if err := state.rerr {
		assert err.msg() == "closed"
	} else {
		assert false
	}
	println("ok")
}
'

const vox_constructs_m_source = r'module m

@[json_as_number]
pub enum Level {
	low
	high
}

pub enum Color {
	none
	red   @[json: "Red"]
	green
}

@[flag]
pub enum Filter {
	first
	second
}
'

const vox_constructs_m_c_source = r'module m

#preinclude "@DIR/bridge.h"

pub fn bridge_value() int {
	return C.FASTC_BRIDGE_VALUE
}
'

// The fallthrough probe owns its counter. The other three use local values.
const vox_constructs_local_cases = ['fallthrough', 'attributes', 'collections', 'match_values']

const vox_constructs_dispatch_source = 'module main

fn C.getenv(&char) &char

fn main() {
	selected := unsafe { C.getenv(c"FASTC_VOX_CONSTRUCT_CASE") }
	if selected == unsafe { nil } { panic("missing test case") }
	match unsafe { cstring_to_vstring(selected) } {
		"primary" { check_primary() }
		"fallthrough" { check_fallthrough() }
		"attributes" { check_attributes() }
		"collections" { check_collections() }
		"match_values" { check_match_values() }
		"local_cases" {
			${vox_constructs_local_cases.map('println("${it}")\ncheck_${it}()').join('\n')}
			println("end")
		}
		else { panic("unknown test case") }
	}
}
'

const fastc_vox_construct_batch_root = os.join_path(os.vtmp_dir(),
	'fastc_vox_construct_batch_${os.getpid()}_${time.now().unix_nano()}')

fn testsuite_end() {
	os.rmdir_all(fastc_vox_construct_batch_root) or {}
}

fn fastc_vox_construct_program(name string) {
	$if !macos && !linux {
		return
	}
	root := fastc_vox_construct_batch_root
	program := os.join_path(root, 'program')
	if !os.is_executable(program) {
		os.mkdir_all(os.join_path(root, 'm')) or { panic(err) }
		for path, source in {
			'primary.v':      vox_constructs_primary_source
			'fallthrough.v':  vox_constructs_fallthrough_source
			'attributes.v':   vox_constructs_attributes_source
			'collections.v':  vox_constructs_collections_source
			'match_values.v': vox_constructs_match_values_source
			'main.v':         vox_constructs_dispatch_source
			'm/bridge.h':     '#define FASTC_BRIDGE_VALUE 7\n'
			'm/m.v':          vox_constructs_m_source
			'm/m.c.v':        vox_constructs_m_c_source
		} {
			os.write_file(os.join_path(root, path), source) or { panic(err) }
		}
		build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-nocache', '-enable-globals',
			'-o', program, root], '', vox_constructs_compiler_env)
		assert build.exit_code == 0, build.output
	}
	if name == 'primary' || os.getenv('VTEST_ONLY_FN') != '' {
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_VOX_CONSTRUCT_CASE': name
		})
		assert run.exit_code == 0, run.output
		assert run.output.trim_space() == 'ok', run.output
		return
	}
	completed := program + '.passed'
	if !os.is_file(completed) {
		run := cmdexec.run_in_merged_with_env(program, [], '', {
			'FASTC_VOX_CONSTRUCT_CASE': 'local_cases'
		})
		assert run.exit_code == 0, run.output
		mut expected := []string{cap: 2 * vox_constructs_local_cases.len + 1}
		for probe in vox_constructs_local_cases {
			expected << [probe, 'ok']
		}
		expected << 'end'
		assert run.output.split_into_lines() == expected, run.output
		os.write_file(completed, '') or { panic(err) }
	}
}

// These constructs come from Vox and the vlib modules it imports. The C backend
// prints the same \`ok\`.
fn test_fastc_vox_constructs_match_the_c_backend() {
	fastc_vox_construct_program('primary')
}

fn test_fastc_vox_struct_comparisons_and_static_call_arguments() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_vox_call_context_${os.getpid()}')
	os.mkdir_all(os.join_path(root, 'mathfixture'))!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'mathfixture', 'matrix.v'), r'@[has_globals]
module mathfixture

const matrix = [4, 2]!

fn sum(values [2]int) int {
	return values[0] + values[1]
}

pub fn matrix() int {
	return sum(matrix)
}

__global callback = fn () int { return 7 }

pub fn callback_value() int {
	if callback == unsafe { nil } {
		return 0
	}
	return callback()
}

pub type Label = int | string
pub struct Box {}

pub fn Box.compute(value f64, label Label) f64 {
	return value
}
')!
	os.write_file(os.join_path(root, 'main.c.v'), r'module main

import mathfixture

#preinclude <complex.h>

struct Marker {
	value int
}

struct OtherMarker {
	text string
}

type Choice = Marker | OtherMarker

fn produce(value int) Choice {
	return Marker{value}
}

fn (a Marker) == (b Marker) bool {
	return a.value % 10 == b.value % 10
}

const workspace_capacity = 3

struct Workspace {
	values [workspace_capacity]Marker = [workspace_capacity]Marker{init: marker()}
}

fn marker() Marker {
	return Marker{42}
}

fn main() {
	assert mathfixture.matrix() == 6
	assert mathfixture.callback_value() == 7
	complex := true
	assert mathfixture.Box.compute(if complex { 1 } else { 0 }, mathfixture.Label("name")) == 1
	choice := produce(12)
	assert choice is Marker
	assert choice.value == 12
	assert [Marker{2}].contains(Marker{12})
	assert ![Marker{2}].contains(Marker{13})
	workspace := Workspace{}
	for index in 0 .. workspace_capacity {
		assert workspace.values[index].value == 42
	}
	println("ok")
}
')!
	program := os.join_path(root, 'program')
	build := cmdexec.run_in_merged_with_env(@VEXE, ['-b', 'fastc', '-cc', 'clang', '-cflags', '-w',
		'-o', program, root], '', vox_constructs_compiler_env)
	assert build.exit_code == 0, build.output
	run := cmdexec.run(program, [])
	assert run.exit_code == 0, run.output
	assert run.output.trim_space() == 'ok'
}

const vox_constructs_fallthrough_source = r'module main

__global count = 0

struct First {
	x int
}

struct Second {
	x int
}

type FallthroughValue = First | Second

struct FallthroughHolder {
	value FallthroughValue
}

fn next_holder() FallthroughHolder {
	count++
	return FallthroughHolder{First{1}}
}

fn next_index() int {
	count++
	return 0
}

fn check_fallthrough() {
	if next_holder().value !is First {
		return
	}
	holders := [FallthroughHolder{First{2}}]
	if holders[next_index()].value !is First {
		return
	}
	assert count == 2
	if holders[if true {
		count++
		0
	} else {
		0
	}].value !is First {
		return
	}
	assert count == 3
	plain := FallthroughHolder{First{3}}
	if plain.value !is First {
		return
	}
	assert plain.value.x == 3
	println("ok")
}
'

// A member narrowed past `if x.f !is T { return }` is read again after the condition,
// so a path with a side effect, such as a call or an `if` in an index, is not narrowed:
// it runs once, as with the C backend.
fn test_fastc_vox_constructs_fallthrough_subject_is_evaluated_once() {
	fastc_vox_construct_program('fallthrough')
}

const vox_constructs_attributes_source = r'module main

@["baz"]
@["a: b"]
@[key: "v\x41"]
@[flag]
@["\u0062\U00000061z\$"]
@["c\
   d"]
enum Level {
	low
	high
}

fn check_attributes() {
	mut attributes := []string{}
	$for attr in Level.attributes {
		attributes << "${attr.name}|${attr.arg}|${attr.has_arg}"
	}
	assert attributes == ["baz||false", "a: b||false", "key|vA|true", "flag||false", "baz$||false",
		"cd||false"]
	println("ok")
}
'

// A whole-string enum attribute is its decoded text without an argument, also when it
// contains a colon. Quoted text is decoded with V's escapes, including `\u`, `\U` and
// line continuations, as with the C backend.
fn test_fastc_vox_constructs_enum_attributes_are_decoded() {
	fastc_vox_construct_program('attributes')
}

const vox_constructs_collections_source = r'module main

interface Shape {
	area() int
}

struct Square {
	side int
}

fn (s Square) area() int {
	return s.side * s.side
}

struct Info {
	spot ?[4]f32
	rows [3][]i32
}

struct Predictor {
mut:
	errors [][4]u32
}

struct Size {
	width  int
	height int
}

struct Frame {
	side int
}

fn (f Frame) size() Size {
	return Size{f.side, f.side * 2}
}

struct Cache {
	cells int
}

struct CollectionHolder {
	cache ?Cache
}

struct Channel {
	buffer int
}

fn shapes(squares []Square) []Shape {
	mut values := []Shape{cap: squares.len}
	for index in 0 .. squares.len {
		values << Shape(squares[index])
	}
	return values
}

fn info(kind int) Info {
	mut rows := [3][]i32{}
	for c in 0 .. 3 {
		mut row := []i32{len: c + 1}
		row[0] = i32(c * 5)
		rows[c] = row
	}
	mut spot := ?[4]f32(none)
	if kind == 2 {
		mut values := [4]f32{}
		for i in 0 .. 4 {
			values[i] = f32(i) * 0.5
		}
		spot = values
	}
	return Info{
		spot: spot
		rows: rows
	}
}

fn make_cache(width int, height int) !Cache {
	if width < 0 {
		return error("negative")
	}
	return Cache{width * height}
}

fn holder(frame Frame, curves ?int) !CollectionHolder {
	cache := if extra := curves {
		size := frame.size()
		// The comment keeps the option cast on a line of its own.
		?Cache(make_cache(size.width + extra, size.height)!)
	} else {
		?Cache(none)
	}
	return CollectionHolder{
		cache: cache
	}
}

fn buffers(mut channels []Channel, begin int, count int) []int {
	outputs := channels[begin..begin + count].map(it.buffer)
	channels << Channel{99}
	return outputs
}

fn check_collections() {
	values := shapes([Square{2}, Square{3}])
	assert values.len == 2
	assert values[1].area() == 9
	with_spot := info(2)
	if spot := with_spot.spot {
		assert spot[3] == 1.5
	} else {
		assert false
	}
	assert with_spot.rows[2].len == 3
	assert with_spot.rows[1][0] == 5
	assert info(0).spot == none
	mut predictor := Predictor{
		errors: [][4]u32{len: 4}
	}
	predictor.errors[2][1] = 7
	mut local := [][4]u32{len: 2}
	local[1][3] = 9
	assert predictor.errors.len == 4
	assert predictor.errors[2][1] + predictor.errors[0][0] + local[1][3] == 16
	filled := holder(Frame{3}, ?int(1)) or { panic(err) }
	if cache := filled.cache {
		assert cache.cells == 24
	} else {
		assert false
	}
	empty := holder(Frame{3}, ?int(none)) or { panic(err) }
	assert empty.cache == none
	mut channels := [Channel{1}, Channel{3}, Channel{5}, Channel{7}]
	assert buffers(mut channels, 1, 2) == [3, 5]
	assert channels.len == 5
	println("ok")
}
'

// Collections as Vox's JPEG XL decoder spells them: an interface cast of an indexed
// operand, fixed arrays of dynamic arrays and the reverse, an option cast of a fixed array,
// an option cast that starts the line after a call, and a slice of a `mut` array parameter.
fn test_fastc_vox_constructs_collection_casts_and_initializers() {
	fastc_vox_construct_program('collections')
}

const vox_constructs_match_values_source = r'module main

enum Mode {
	loose
	normal
}

enum Language {
	japanese
	other
}

enum Break {
	loose_japanese
	loose
	normal
}

struct Tagged {
	tag string
}

fn language(node &Tagged) Language {
	return if node.tag == "ja" { Language.japanese } else { Language.other }
}

fn line_break(mode Mode, node Tagged) Break {
	return match mode {
		.loose {
			match language(unsafe { &Tagged(&node) }) {
				.japanese { Break.loose_japanese }
				.other { Break.loose }
			}
		}
		.normal {
			Break.normal
		}
	}
}

interface MatchValue {
	text() string
}

struct Keyword {
	name string
}

fn (k Keyword) text() string {
	return "keyword ${k.name}"
}

struct MatchLength {
	px int
}

fn (l MatchLength) text() string {
	return "${l.px}px"
}

struct Leaf {
	px int
}

struct Sum {
	terms int
}

type Node = Leaf | Sum

enum Kind {
	keyword
	length
	prepared
}

fn node(value MatchValue) ?Node {
	if value is MatchLength {
		return Leaf{value.px}
	}
	return none
}

fn prepared(value MatchValue) ?(MatchValue, Node) {
	leaf := node(value) or { return none }
	return value, leaf
}

fn operand(value MatchValue, kind Kind) ?(MatchValue, Node) {
	return match kind {
		.keyword { value, Node(Sum{1}) }
		.length { MatchValue(Keyword{"any"}), node(value)? }
		.prepared { prepared(value)? }
	}
}

fn describe(value MatchValue, kind Kind) string {
	first, second := operand(value, kind) or { return "none" }
	return match second {
		Leaf { "${first.text()} leaf ${second.px}" }
		Sum { "${first.text()} sum ${second.terms}" }
	}
}

fn check_match_values() {
	assert line_break(.loose, Tagged{"ja"}) == .loose_japanese
	assert line_break(.loose, Tagged{"en"}) == .loose
	assert line_break(.normal, Tagged{"ja"}) == .normal
	assert describe(MatchLength{3}, .keyword) == "3px sum 1"
	assert describe(MatchLength{4}, .length) == "keyword any leaf 4"
	assert describe(MatchLength{5}, .prepared) == "5px leaf 5"
	assert describe(Keyword{"x"}, .length) == "none"
	println("ok")
}
'

// Match values as Vox's layout and CSS code spell them: a nested match whose subject holds
// an `unsafe` block, and arms that yield the values of an optional multi-return whose
// first component is an interface.
fn test_fastc_vox_constructs_match_values() {
	fastc_vox_construct_program('match_values')
}

fn test_fastc_map_field_and_string_concat_on_value_receivers() ! {
	$if !macos && !linux {
		return
	}
	root := os.join_path(os.vtmp_dir(), 'fastc_value_receivers_${os.getpid()}')
	os.mkdir_all(root)!
	defer { os.rmdir_all(root) or {} }
	os.write_file(os.join_path(root, 'v.mod'), "Module { name: 'fastc_value_receivers' }")!
	os.write_file(os.join_path(root, 'main.v'), r"module main

struct Sheet {
	keyframes map[string]int
}

fn global_sheet() Sheet {
	return Sheet{keyframes: {'effect': 42}}
}

fn find_keyframe(name string) ?int {
	if value := global_sheet().keyframes[name] {
		return value
	}
	return none
}

fn shader_snippet(snippets map[string]string, suffix int) string {
	text := (snippets['tile'] + snippets['color_${suffix}']).replace('_temp', '_result')
	return 'begin ' + text
}

fn main() {
	assert find_keyframe('effect')? == 42
	assert find_keyframe('missing') == none
	assert shader_snippet({'tile': '_temp=', 'color_2': '_temp;'}, 2) == 'begin _result=_result;'
}
")!
	program := os.join_path(root, 'program')
	build := cmdexec.run(@VEXE, ['-b', 'fastc', '-cc', 'clang', '-memory-limit', '10G', '-nocache',
		'-o', program, root])
	assert build.exit_code == 0, build.output
	result := cmdexec.run(program, [])
	assert result.exit_code == 0, result.output
}
