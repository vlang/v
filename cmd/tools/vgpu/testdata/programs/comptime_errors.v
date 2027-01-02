struct Failure {
	Error
	n int
}

fn (f Failure) msg() string {
	return 'failure ${f.n}'
}

fn (f Failure) code() int {
	return f.n * 2
}

struct Holder {
mut:
	err IError
}

fn show(err IError) {
	println('${err.msg()} ${err.code()}')
}

fn fail(n int) !int {
	if n == 1 {
		return Failure{
			n: n
		}
	}
	if n == 2 {
		return IError(Failure{
			n: n
		})
	}
	return n
}

fn main() {
	show(IError(Failure{ n: 3 }))
	show(Failure{ n: 4 })
	mut h := Holder{
		err: Failure{
			n: 5
		}
	}
	show(h.err)
	h.err = Failure{
		n: 6
	}
	show(h.err)
	h.err = IError(Failure{
		n: 7
	})
	show(h.err)
	all := [IError(Failure{ n: 8 }), error('plain')]
	for err in all {
		show(err)
	}
	for n in 0 .. 3 {
		v := fail(n) or {
			show(err)
			continue
		}
		println(v)
	}
}
