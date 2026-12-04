module main

import arrays
import fnaliascontext

pub struct Tree {
pub:
	//	Type of structural node, `value` should be empty
	type string
	// Content of data node, `type` should be empty
	value string
pub mut:
	//	Child nodes
	kids []&Tree
}

@[params]
struct TreeCloneParams {
	kids []&Tree
}

// Makes new derived node with different kids id defined.
pub fn (tree Tree) clone(p TreeCloneParams) &Tree {
	return &Tree{
		type:  tree.type
		value: tree.value
		kids:  p.kids
	}
}

// Collection of hask tools for processing tree.
pub type TreeBelt = map[string]fn (input &Tree, belt TreeBelt) []&Tree

// Hask tool for processing node.
pub type TreeHack = fn (input &Tree, belt TreeBelt) []&Tree

pub type TreeContext = map[string]string

@[params]
struct TreeHackParams {
	belt    TreeBelt
	context ?TreeContext
}

// Transform tree through context with transformers
pub fn (tree Tree) hack(p TreeHackParams) []&Tree {
	return arrays.concat(arrays.flatten(tree.kids.map(it.hack_self(p))))
}

pub fn (tree Tree) hack_self(p TreeHackParams) []&Tree {
	mut handle := fn [tree] (input &Tree, belt TreeBelt) []&Tree {
		return [
			input.clone(kids: input.hack(belt: belt)),
		]
	}

	if action := p.belt[tree.type] {
		handle = action
	}

	return handle(tree, p.belt)
}

fn test_main() {
	t := Tree{}
	r := t.hack_self(belt: TreeBelt(map[string]fn (&Tree, TreeBelt) []&Tree{}))
	assert r[0].type == ''
	assert r[0].value == ''
	assert r[0].kids.len == 0
}

struct Foo[T] {
	val T
}

type Bar[T] = fn (T) bool

fn t[T](val T) {
	_ := Bar[T](fn [T](a T) bool {
		return true
	})
}

fn test_generic_callback_alias_accepts_generic_closure() {
	t[int](1)
}

struct CallbackBox[T] {
mut:
	items []T
}

fn (mut box CallbackBox[T]) add(callback T) {
	box.items << callback
}

fn (box CallbackBox[T]) get(index int) T {
	return box.items[index]
}

type AlphaCallback = fn () int
type BetaCallback = fn () int
type GammaCallback = fn () int

type AlphaVoidCallback = fn ()
type BetaVoidCallback = fn ()

fn named_beta_callback() int {
	return 2
}

fn test_generic_methods_for_function_aliases_with_identical_signatures() {
	mut alpha := CallbackBox[AlphaCallback]{}
	mut beta := CallbackBox[BetaCallback]{}
	mut gamma := CallbackBox[GammaCallback]{}
	alpha.add(fn () int { return 1 })
	beta.add(named_beta_callback)
	gamma.add(GammaCallback(fn () int { return 3 }))
	first := alpha.get(0)
	second := beta.get(0)
	third := gamma.get(0)
	assert first() == 1
	assert second() == 2
	assert third() == 3
}

fn test_generic_methods_for_void_function_aliases() {
	mut alpha := CallbackBox[AlphaVoidCallback]{}
	mut beta := CallbackBox[BetaVoidCallback]{}
	alpha.add(fn () { println('alpha') })
	beta.add(fn () { println('beta') })
	assert alpha.items.len == 1
	assert beta.items.len == 1
	first := alpha.get(0)
	second := beta.get(0)
	first()
	second()
}

type Handler[T] = fn (mut T) string

type Mapper[T] = fn (T) string

struct Context {
mut:
	message string
}

fn update_context(mut ctx Context) bool {
	ctx.message += '!'
	return true
}

fn update_imported_context(mut ctx fnaliascontext.Context) bool {
	ctx.value++
	return true
}

fn map_context(ctx Context) Context {
	return Context{ message: ctx.message + '?' }
}

fn map_imported_context(ctx fnaliascontext.Context) fnaliascontext.Context {
	return fnaliascontext.Context{ value: ctx.value + 10 }
}

fn test_generic_fn_alias_cast_preserves_mut_parameter_module() {
	mut ctx := Context{ message: 'ok' }
	assert fnaliascontext.apply[Context](mut ctx, voidptr(update_context))
	assert ctx.message == 'ok!'
	mut imported_ctx := fnaliascontext.Context{ value: 7 }
	assert fnaliascontext.apply[fnaliascontext.Context](mut imported_ctx, voidptr(update_imported_context))
	assert imported_ctx.value == 8
}

fn test_generic_fn_alias_cast_preserves_value_parameter_and_return_module() {
	ctx := fnaliascontext.map[Context](Context{ message: 'ok' }, voidptr(map_context))
	assert ctx.message == 'ok?'
	imported_ctx := fnaliascontext.map[fnaliascontext.Context](fnaliascontext.Context{ value: 7 },
		voidptr(map_imported_context))
	assert imported_ctx.value == 17
}

fn test_main_fn_alias_cast_keeps_its_own_signature() {
	mut ctx := Context{ message: 'main' }
	handler := Handler[Context](fn (mut value Context) string {
		return value.message
	})
	mapper := Mapper[Context](fn (value Context) string {
		return value.message + '?'
	})
	assert handler(mut ctx) == 'main'
	assert mapper(ctx) == 'main?'
}
