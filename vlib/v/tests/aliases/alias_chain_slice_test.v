type Numbers = []int
type Scores = Numbers

fn test_slice_of_an_implicitly_cloned_array_alias() {
	mut scores := Scores([2, 4, 6, 8])
	tail := scores[1..]
	middle := tail[..2]
	last := tail#[-1..]
	scores[1] = 9
	assert typeof(middle).name == 'Scores'
	assert middle.len == 2 && middle[0] == 4 && middle[1] == 6
	assert last.len == 1 && last[0] == 8
	assert tail[..2][0] == 4
	assert tail#[-1..][0] == 8
}

fn score_suffix(scores &Scores) Scores {
	return scores[1..]
}

type Text = string
type Title = Text

fn title_suffix(title &Title) Title {
	return title#[-2..]
}

fn test_slicing_references_to_alias_chains() {
	scores := Scores([2, 4, 6])
	tail := score_suffix(&scores)
	assert tail.len == 2 && tail[0] == 4 && tail[1] == 6
	title := Title('abcd')
	assert string(title_suffix(&title)) == 'cd'
}
