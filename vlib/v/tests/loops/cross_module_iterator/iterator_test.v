import iteratormod

fn test_immutable_iterator_parameter_keeps_module_qualified_next() {
	result := iteratormod.Result{
		rows: [10, 20, 30]
	}
	assert iteratormod.collect(result) == [10, 20, 30]
	assert iteratormod.collect(result) == [10, 20, 30]
	assert iteratormod.collect_indexed(result) == [10, 21, 32]
	assert iteratormod.collect(iteratormod.Result{}) == []int{}
}

fn test_generic_immutable_iterator_parameter_keeps_concrete_next() {
	result := iteratormod.GenericResult[string]{
		rows: ['one', 'two']
	}
	assert iteratormod.collect_generic(result) == ['one', 'two']
}
