module via

import deps

// Via has defaults that read an import of this file. A caller local with the name of that
// import must not change them; see issue #39219.
pub struct Via {
pub:
	const_sel   int       = deps.size
	call_arg    int       = deps.twice(deps.size)
	fn_call     int       = deps.twice(3)
	fn_ret      int       = deps.make().size
	enum_val    deps.Kind = deps.Kind.large
	conf_level  int       = deps.conf.level
	items_len   int       = deps.items.len
	items_first int       = deps.items[0]
}
