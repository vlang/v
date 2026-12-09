type Field = int | string

fn (f Field) number() int {
	return f as int
}

struct SomeStruct {
	title string
}

fn test_result_with_index() {
	data := {
		'id':    Field(1)
		'title': Field('entry title')
	}
	mut ss := map[int]SomeStruct{}
	s := SomeStruct{
		title: data['title']! as string
	}
	ss[data['id']!.number()] = s
	t := ss[data['id']!.number()]
	assert t.title == 'entry title'
	assert ss[1] == s
}
