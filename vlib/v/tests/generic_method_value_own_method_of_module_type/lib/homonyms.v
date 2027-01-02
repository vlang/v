module lib

pub type AliasAliasFirst = Base

pub fn (n AliasAliasFirst) names[U](u U) string {
	return 'lib AliasAliasFirst ${u}'
}

pub type AliasEmbedFirst = Base

pub fn (n AliasEmbedFirst) names[U](u U) string {
	return 'lib AliasEmbedFirst ${u}'
}

pub struct EmbedAliasFirst {
	Base
}

pub fn (n EmbedAliasFirst) names[U](u U) string {
	return 'lib EmbedAliasFirst ${u}'
}

pub struct EmbedEmbedFirst {
	Base
}

pub fn (n EmbedEmbedFirst) names[U](u U) string {
	return 'lib EmbedEmbedFirst ${u}'
}

pub struct OtherAliasFirst {
pub:
	q int
}

pub fn (n OtherAliasFirst) names[U](u U) string {
	return 'lib OtherAliasFirst ${u}'
}

pub struct OtherEmbedFirst {
pub:
	q int
}

pub fn (n OtherEmbedFirst) names[U](u U) string {
	return 'lib OtherEmbedFirst ${u}'
}

pub struct Base {
pub:
	z int
}

pub fn (b Base) names[U](u U) string {
	return 'base ${b.z} ${u}'
}

pub type AliasAliasLast = Base

pub fn (n AliasAliasLast) names[U](u U) string {
	return 'lib AliasAliasLast ${u}'
}

pub type AliasEmbedLast = Base

pub fn (n AliasEmbedLast) names[U](u U) string {
	return 'lib AliasEmbedLast ${u}'
}

pub struct EmbedAliasLast {
	Base
}

pub fn (n EmbedAliasLast) names[U](u U) string {
	return 'lib EmbedAliasLast ${u}'
}

pub struct EmbedEmbedLast {
	Base
}

pub fn (n EmbedEmbedLast) names[U](u U) string {
	return 'lib EmbedEmbedLast ${u}'
}

pub struct OtherAliasLast {
pub:
	q int
}

pub fn (n OtherAliasLast) names[U](u U) string {
	return 'lib OtherAliasLast ${u}'
}

pub struct OtherEmbedLast {
pub:
	q int
}

pub fn (n OtherEmbedLast) names[U](u U) string {
	return 'lib OtherEmbedLast ${u}'
}
