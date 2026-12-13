module ma

// `log` is the first anonymous struct of this file, as `detail` is of ma.c.v: the file
// part of their generated names keeps them apart.
@[typedef]
pub struct C.ma_context {
pub mut:
	log struct {
	pub mut:
		level int
	}
}

// context_log_level copies the anonymous member out of a C context.
pub fn context_log_level(level int) int {
	mut ctx := C.ma_context{}
	ctx.log.level = level
	log := ctx.log
	return log.level
}
