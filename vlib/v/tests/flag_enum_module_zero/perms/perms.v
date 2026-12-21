module perms

@[flag]
pub enum Perm {
	read
	write
}

pub fn Perm.parse(s string) Perm {
	return if s == 'rw' { Perm.read | Perm.write } else { Perm.zero() }
}

@[flag]
pub enum Access {
	read
	write
}
