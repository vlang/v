struct DormantState {
	value int
}

struct DormantBox[T] {
	state T
}

type DormantChoice = DormantBox[DormantState] | string

fn test_unused_sumtype_materializes_its_generic_variant() {
	assert true
}
