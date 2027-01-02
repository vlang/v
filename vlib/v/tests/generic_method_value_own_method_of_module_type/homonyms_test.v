module main

import lib

// These types have the names of types of the module that have their own method, but are not
// those types: their method is the one of `lib.Base`. The module declares the `First` types
// before `Base`, and the `Last` types after it.
fn local_value[R, T](r R, x T) string {
	f := r.names[T]
	return f(x)
}

type AliasAliasFirst = lib.Base

struct AliasAliasFirstHolder {
	AliasAliasFirst
}

fn typed_alias_alias_first[T](r AliasAliasFirst, x T) string {
	f := r.names[T]
	return f(x)
}

struct AliasEmbedFirst {
	lib.Base
}

struct AliasEmbedFirstHolder {
	AliasEmbedFirst
}

type EmbedAliasFirst = lib.Base

struct EmbedAliasFirstHolder {
	EmbedAliasFirst
}

fn typed_embed_alias_first[T](r EmbedAliasFirst, x T) string {
	f := r.names[T]
	return f(x)
}

struct EmbedEmbedFirst {
	lib.Base
}

struct EmbedEmbedFirstHolder {
	EmbedEmbedFirst
}

fn typed_embed_embed_first[T](r EmbedEmbedFirst, x T) string {
	f := r.names[T]
	return f(x)
}

type OtherAliasFirst = lib.Base

struct OtherAliasFirstHolder {
	OtherAliasFirst
}

fn typed_other_alias_first[T](r OtherAliasFirst, x T) string {
	f := r.names[T]
	return f(x)
}

struct OtherEmbedFirst {
	lib.Base
}

struct OtherEmbedFirstHolder {
	OtherEmbedFirst
}

fn typed_other_embed_first[T](r OtherEmbedFirst, x T) string {
	f := r.names[T]
	return f(x)
}

type AliasAliasLast = lib.Base

struct AliasAliasLastHolder {
	AliasAliasLast
}

fn typed_alias_alias_last[T](r AliasAliasLast, x T) string {
	f := r.names[T]
	return f(x)
}

struct AliasEmbedLast {
	lib.Base
}

struct AliasEmbedLastHolder {
	AliasEmbedLast
}

type EmbedAliasLast = lib.Base

struct EmbedAliasLastHolder {
	EmbedAliasLast
}

fn typed_embed_alias_last[T](r EmbedAliasLast, x T) string {
	f := r.names[T]
	return f(x)
}

struct EmbedEmbedLast {
	lib.Base
}

struct EmbedEmbedLastHolder {
	EmbedEmbedLast
}

fn typed_embed_embed_last[T](r EmbedEmbedLast, x T) string {
	f := r.names[T]
	return f(x)
}

type OtherAliasLast = lib.Base

struct OtherAliasLastHolder {
	OtherAliasLast
}

fn typed_other_alias_last[T](r OtherAliasLast, x T) string {
	f := r.names[T]
	return f(x)
}

struct OtherEmbedLast {
	lib.Base
}

struct OtherEmbedLastHolder {
	OtherEmbedLast
}

fn typed_other_embed_last[T](r OtherEmbedLast, x T) string {
	f := r.names[T]
	return f(x)
}

fn test_a_type_named_like_one_of_the_module_does_not_select_its_method() {
	b := lib.Base{1}
	assert typed_alias_alias_first(AliasAliasFirst(b), 5) == 'base 1 5'
	assert local_value(AliasAliasFirst(b), 5) == 'base 1 5'
	assert lib.value_of(AliasAliasFirst(b), 5) == 'base 1 5'
	assert local_value(AliasAliasFirstHolder{AliasAliasFirst(b)}, 5) == 'base 1 5'
	assert lib.value_of(AliasAliasFirstHolder{AliasAliasFirst(b)}, 5) == 'base 1 5'
	assert local_value(AliasEmbedFirst{b}, 5) == 'base 1 5'
	assert local_value(AliasEmbedFirstHolder{AliasEmbedFirst{b}}, 5) == 'base 1 5'
	assert lib.value_of(AliasEmbedFirstHolder{AliasEmbedFirst{b}}, 5) == 'base 1 5'
	assert typed_embed_alias_first(EmbedAliasFirst(b), 5) == 'base 1 5'
	assert local_value(EmbedAliasFirst(b), 5) == 'base 1 5'
	assert lib.value_of(EmbedAliasFirst(b), 5) == 'base 1 5'
	assert local_value(EmbedAliasFirstHolder{EmbedAliasFirst(b)}, 5) == 'base 1 5'
	assert lib.value_of(EmbedAliasFirstHolder{EmbedAliasFirst(b)}, 5) == 'base 1 5'
	assert typed_embed_embed_first(EmbedEmbedFirst{b}, 5) == 'base 1 5'
	assert local_value(EmbedEmbedFirst{b}, 5) == 'base 1 5'
	assert lib.value_of(EmbedEmbedFirst{b}, 5) == 'base 1 5'
	assert local_value(EmbedEmbedFirstHolder{EmbedEmbedFirst{b}}, 5) == 'base 1 5'
	assert typed_other_alias_first(OtherAliasFirst(b), 5) == 'base 1 5'
	assert local_value(OtherAliasFirst(b), 5) == 'base 1 5'
	assert lib.value_of(OtherAliasFirst(b), 5) == 'base 1 5'
	assert local_value(OtherAliasFirstHolder{OtherAliasFirst(b)}, 5) == 'base 1 5'
	assert lib.value_of(OtherAliasFirstHolder{OtherAliasFirst(b)}, 5) == 'base 1 5'
	assert typed_other_embed_first(OtherEmbedFirst{b}, 5) == 'base 1 5'
	assert local_value(OtherEmbedFirst{b}, 5) == 'base 1 5'
	assert lib.value_of(OtherEmbedFirst{b}, 5) == 'base 1 5'
	assert local_value(OtherEmbedFirstHolder{OtherEmbedFirst{b}}, 5) == 'base 1 5'
	assert lib.value_of(OtherEmbedFirstHolder{OtherEmbedFirst{b}}, 5) == 'base 1 5'
	assert typed_alias_alias_last(AliasAliasLast(b), 5) == 'base 1 5'
	assert local_value(AliasAliasLast(b), 5) == 'base 1 5'
	assert lib.value_of(AliasAliasLast(b), 5) == 'base 1 5'
	assert local_value(AliasAliasLastHolder{AliasAliasLast(b)}, 5) == 'base 1 5'
	assert lib.value_of(AliasAliasLastHolder{AliasAliasLast(b)}, 5) == 'base 1 5'
	assert local_value(AliasEmbedLast{b}, 5) == 'base 1 5'
	assert local_value(AliasEmbedLastHolder{AliasEmbedLast{b}}, 5) == 'base 1 5'
	assert lib.value_of(AliasEmbedLastHolder{AliasEmbedLast{b}}, 5) == 'base 1 5'
	assert typed_embed_alias_last(EmbedAliasLast(b), 5) == 'base 1 5'
	assert local_value(EmbedAliasLast(b), 5) == 'base 1 5'
	assert lib.value_of(EmbedAliasLast(b), 5) == 'base 1 5'
	assert local_value(EmbedAliasLastHolder{EmbedAliasLast(b)}, 5) == 'base 1 5'
	assert lib.value_of(EmbedAliasLastHolder{EmbedAliasLast(b)}, 5) == 'base 1 5'
	assert typed_embed_embed_last(EmbedEmbedLast{b}, 5) == 'base 1 5'
	assert local_value(EmbedEmbedLast{b}, 5) == 'base 1 5'
	assert lib.value_of(EmbedEmbedLast{b}, 5) == 'base 1 5'
	assert local_value(EmbedEmbedLastHolder{EmbedEmbedLast{b}}, 5) == 'base 1 5'
	assert typed_other_alias_last(OtherAliasLast(b), 5) == 'base 1 5'
	assert local_value(OtherAliasLast(b), 5) == 'base 1 5'
	assert lib.value_of(OtherAliasLast(b), 5) == 'base 1 5'
	assert local_value(OtherAliasLastHolder{OtherAliasLast(b)}, 5) == 'base 1 5'
	assert lib.value_of(OtherAliasLastHolder{OtherAliasLast(b)}, 5) == 'base 1 5'
	assert typed_other_embed_last(OtherEmbedLast{b}, 5) == 'base 1 5'
	assert local_value(OtherEmbedLast{b}, 5) == 'base 1 5'
	assert lib.value_of(OtherEmbedLast{b}, 5) == 'base 1 5'
	assert local_value(OtherEmbedLastHolder{OtherEmbedLast{b}}, 5) == 'base 1 5'
	assert lib.value_of(OtherEmbedLastHolder{OtherEmbedLast{b}}, 5) == 'base 1 5'
}
