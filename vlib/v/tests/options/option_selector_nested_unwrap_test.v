module main

type Foo = string | int | f32

struct Svc {
mut:
	log ?Foo
}

fn t(v string) !string {
	return v
}

fn Svc.init(log ?Foo) Svc {
	mut svc := Svc{
		log: log
	}
	if svc.log != none {
		if svc.log is string {
			assert svc.log.str() == 'foo'
			_ := t(svc.log) or { panic(err) }
		} else {
			assert false
		}
		assert true
	}
	return svc
}

struct CSvc {
	Svc
pub mut:
	log ?Foo
}

pub fn CSvc.init(log ?Foo) CSvc {
	mut c := CSvc{
		log: log
	}
	c.Svc = Svc.init(log)
	return c
}

fn test_optional_sumtype_in_embedded_struct() {
	CSvc.init('foo')
}

struct Bar {
	log ?Foo
}

fn Bar.init(log ?Foo) {
	mut bar := Bar{
		log: log
	}
	if bar.log != none {
		if bar.log is string {
			assert bar.log == 'foobar'
			return
		}
	}
	assert false
}

fn test_optional_sumtype_field() {
	Bar.init('foobar')
}

fn bar(log ?Foo) {
	if log != none {
		dump(log)
		assert typeof(log).name == 'Foo'
		if log is string {
			dump(log)
			assert true
			return
		} else {
			assert false
		}
	}
	assert false
}

fn test_optional_sumtype_argument() {
	bar('foo')
}
