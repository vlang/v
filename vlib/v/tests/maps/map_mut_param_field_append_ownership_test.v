// vtest ownership
struct Post {
mut:
	tags []string
}

fn add_tag(mut posts map[string]Post, id string, tag string) {
	posts[id].tags << tag
}

fn add_tags(mut posts map[int]Post, id int, tags []string) {
	posts[id].tags << tags
}

fn test_mut_map_param_array_field_append() {
	mut posts := map[string]Post{}
	posts['a'] = Post{}
	add_tag(mut posts, 'a', 'new')
	assert posts['a'].tags == ['new']
	mut numbered := map[int]Post{}
	numbered[1] = Post{}
	add_tags(mut numbered, 1, ['x', 'y'])
	assert numbered[1].tags == ['x', 'y']
}
