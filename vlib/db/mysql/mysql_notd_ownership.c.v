module mysql

pub struct DB {
mut:
	conn  &C.MYSQL         = nil
	state &ConnectionState = nil
}
