// A method value names the own generic method of its value before one of the type it is an alias of or of a
// struct it embeds, in a generic function too. The order of the declarations does not matter:
// the `First` types declare the base before the types that override its methods, and the
// `Last` types after them.
struct FirstGenericInner[T] {
	v T
}

fn (g FirstGenericInner[T]) names[U](u U) string {
	return 'generic ${g.v} ${u}'
}

type FirstInstance = FirstGenericInner[int]

struct FirstInstanceHolder {
	FirstInstance
}

struct LastInstanceHolder {
	LastInstance
}

type LastInstance = LastGenericInner[int]

fn (g LastGenericInner[T]) names[U](u U) string {
	return 'generic ${g.v} ${u}'
}

struct LastGenericInner[T] {
	v T
}

struct FirstInner {
	z int
}

fn (e FirstInner) names[U](u U) string {
	return 'inner ${e.z} ${u}'
}

fn (e FirstInner) deep[U](u U) string {
	return 'inner ${e.z} ${u}'
}

struct FirstOuter {
	FirstInner
}

fn (o FirstOuter) names[U](u U) string {
	return 'outer ${u}'
}

fn (o FirstOuter) deep[U](u U) string {
	return 'outer ${u}'
}

struct FirstTop {
	FirstOuter
}

fn (t FirstTop) names[U](u U) string {
	return 'top ${u}'
}

type FirstAlias = FirstInner

fn (a FirstAlias) names[U](u U) string {
	return 'alias ${u}'
}

struct FirstHolder {
	FirstAlias
}

struct FirstPlain {
	FirstInner
}

struct LastHolder {
	LastAlias
}

type LastAlias = LastInner

fn (a LastAlias) names[U](u U) string {
	return 'alias ${u}'
}

struct LastPlain {
	LastInner
}

struct LastTop {
	LastOuter
}

fn (t LastTop) names[U](u U) string {
	return 'top ${u}'
}

struct LastOuter {
	LastInner
}

fn (o LastOuter) names[U](u U) string {
	return 'outer ${u}'
}

fn (o LastOuter) deep[U](u U) string {
	return 'outer ${u}'
}

struct LastInner {
	z int
}

fn (e LastInner) names[U](u U) string {
	return 'inner ${e.z} ${u}'
}

fn (e LastInner) deep[U](u U) string {
	return 'inner ${e.z} ${u}'
}

fn first_inner_names[T](r FirstInner, x T) string {
	f := r.names[T]
	return f(x) + '|' + r.names[T](x) + '|' + r.names(x)
}

fn first_outer_names[T](r FirstOuter, x T) string {
	f := r.names[T]
	return f(x)
}

fn first_top_names[T](r FirstTop, x T) string {
	f := r.names[T]
	return f(x)
}

fn first_top_deep[T](r FirstTop, x T) string {
	f := r.deep[T]
	return f(x)
}

fn first_alias_names[T](r FirstAlias, x T) string {
	f := r.names[T]
	return f(x)
}

fn first_alias_deep[T](r FirstAlias, x T) string {
	f := r.deep[T]
	return f(x) + '|' + r.deep[T](x) + '|' + r.deep(x)
}

fn first_plain_names[T](r FirstPlain, x T) string {
	f := r.names[T]
	return f(x) + '|' + r.names[T](x) + '|' + r.names(x)
}

fn last_inner_names[T](r LastInner, x T) string {
	f := r.names[T]
	return f(x)
}

fn last_outer_names[T](r LastOuter, x T) string {
	f := r.names[T]
	return f(x)
}

fn last_top_names[T](r LastTop, x T) string {
	f := r.names[T]
	return f(x)
}

fn last_top_deep[T](r LastTop, x T) string {
	f := r.deep[T]
	return f(x) + '|' + r.deep[T](x) + '|' + r.deep(x)
}

fn last_alias_names[T](r LastAlias, x T) string {
	f := r.names[T]
	return f(x) + '|' + r.names[T](x) + '|' + r.names(x)
}

fn last_alias_deep[T](r LastAlias, x T) string {
	f := r.deep[T]
	return f(x) + '|' + r.deep[T](x) + '|' + r.deep(x)
}

fn last_plain_names[T](r LastPlain, x T) string {
	f := r.names[T]
	return f(x)
}

fn first_holder_names[T](r FirstHolder, x T) string {
	f := r.names[T]
	return f(x)
}

fn first_holder_deep[T](r FirstHolder, x T) string {
	f := r.deep[T]
	return f(x) + '|' + r.deep[T](x) + '|' + r.deep(x)
}

fn test_first() {
	inner := FirstInner{1}
	assert first_holder_names(FirstHolder{FirstAlias(inner)}, 2) == 'alias 2'
	assert first_holder_names(FirstHolder{FirstAlias(inner)}, 's') == 'alias s'
	assert first_holder_deep(FirstHolder{FirstAlias(inner)}, 2) == 'inner 1 2|inner 1 2|inner 1 2'
	assert first_holder_deep(FirstHolder{FirstAlias(inner)}, 's') == 'inner 1 s|inner 1 s|inner 1 s'
	assert first_inner_names(inner, 2) == 'inner 1 2|inner 1 2|inner 1 2'
	assert first_inner_names(inner, 's') == 'inner 1 s|inner 1 s|inner 1 s'
	assert first_outer_names(FirstOuter{inner}, 2) == 'outer 2'
	assert first_outer_names(FirstOuter{inner}, 's') == 'outer s'
	assert first_top_names(FirstTop{FirstOuter{inner}}, 2) == 'top 2'
	assert first_top_names(FirstTop{FirstOuter{inner}}, 's') == 'top s'
	assert first_top_deep(FirstTop{FirstOuter{inner}}, 2) == 'outer 2'
	assert first_top_deep(FirstTop{FirstOuter{inner}}, 's') == 'outer s'
	assert first_alias_names(FirstAlias(inner), 2) == 'alias 2'
	assert first_alias_names(FirstAlias(inner), 's') == 'alias s'
	assert first_alias_deep(FirstAlias(inner), 2) == 'inner 1 2|inner 1 2|inner 1 2'
	assert first_alias_deep(FirstAlias(inner), 's') == 'inner 1 s|inner 1 s|inner 1 s'
	assert first_plain_names(FirstPlain{inner}, 2) == 'inner 1 2|inner 1 2|inner 1 2'
	assert first_plain_names(FirstPlain{inner}, 's') == 'inner 1 s|inner 1 s|inner 1 s'
}

fn last_holder_names[T](r LastHolder, x T) string {
	f := r.names[T]
	return f(x) + '|' + r.names[T](x) + '|' + r.names(x)
}

fn last_holder_deep[T](r LastHolder, x T) string {
	f := r.deep[T]
	return f(x) + '|' + r.deep[T](x) + '|' + r.deep(x)
}

fn test_last() {
	inner := LastInner{1}
	assert last_holder_names(LastHolder{LastAlias(inner)}, 2) == 'alias 2|alias 2|alias 2'
	assert last_holder_names(LastHolder{LastAlias(inner)}, 's') == 'alias s|alias s|alias s'
	assert last_holder_deep(LastHolder{LastAlias(inner)}, 2) == 'inner 1 2|inner 1 2|inner 1 2'
	assert last_holder_deep(LastHolder{LastAlias(inner)}, 's') == 'inner 1 s|inner 1 s|inner 1 s'
	assert last_inner_names(inner, 2) == 'inner 1 2'
	assert last_inner_names(inner, 's') == 'inner 1 s'
	assert last_outer_names(LastOuter{inner}, 2) == 'outer 2'
	assert last_outer_names(LastOuter{inner}, 's') == 'outer s'
	assert last_top_names(LastTop{LastOuter{inner}}, 2) == 'top 2'
	assert last_top_names(LastTop{LastOuter{inner}}, 's') == 'top s'
	assert last_top_deep(LastTop{LastOuter{inner}}, 2) == 'outer 2|outer 2|outer 2'
	assert last_top_deep(LastTop{LastOuter{inner}}, 's') == 'outer s|outer s|outer s'
	assert last_alias_names(LastAlias(inner), 2) == 'alias 2|alias 2|alias 2'
	assert last_alias_names(LastAlias(inner), 's') == 'alias s|alias s|alias s'
	assert last_alias_deep(LastAlias(inner), 2) == 'inner 1 2|inner 1 2|inner 1 2'
	assert last_alias_deep(LastAlias(inner), 's') == 'inner 1 s|inner 1 s|inner 1 s'
	assert last_plain_names(LastPlain{inner}, 2) == 'inner 1 2'
	assert last_plain_names(LastPlain{inner}, 's') == 'inner 1 s'
}

fn first_instance_holder[T](r FirstInstanceHolder, x T) string {
	f := r.names[T]
	return f(x)
}

fn last_instance_holder[T](r LastInstanceHolder, x T) string {
	f := r.names[T]
	return f(x)
}

fn test_embedded_alias_of_a_generic_instance() {
	first := FirstInstanceHolder{FirstInstance(FirstGenericInner[int]{5})}
	f := first.names[int]
	assert f(2) == 'generic 5 2'
	assert first_instance_holder(first, 's') == 'generic 5 s'
	last := LastInstanceHolder{LastInstance(LastGenericInner[int]{5})}
	l := last.names[int]
	assert l(2) == 'generic 5 2'
	assert last_instance_holder(last, 's') == 'generic 5 s'
}
