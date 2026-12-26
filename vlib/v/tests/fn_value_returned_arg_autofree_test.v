// vtest ownership
struct Row {
	names []string
}

fn same(r Row) Row {
	return r
}

fn make(f fn (Row) Row, n int) Row {
	local := Row{['a ${n}']}
	out := f(local)
	return out
}

interface Producer {
	produce(r []string) []string
}

struct SameProducer {}

fn (s SameProducer) produce(r []string) []string {
	return r
}

fn via_interface(p Producer, n int) []string {
	local := ['i ${n}']
	return p.produce(local)
}

fn test_indirect_call_returning_its_argument() {
	r := make(same, 3)
	assert r.names == ['a 3']
	assert via_interface(SameProducer{}, 5) == ['i 5']
}
