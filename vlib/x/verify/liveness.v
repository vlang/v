module verify

// Fairness selects which cycles count as fair when a liveness property is
// checked.
//
// Fairness is judged on the cycle of a lasso, not on the whole run: an action
// is enabled in a state when `step` returns a successor for it.
//
// - `.none`: every cycle is fair.
// - `.weak`: every action enabled in every state of the cycle is taken in the
//   cycle.
// - `.strong`: every action enabled in some state of the cycle is taken in
//   the cycle.
//
// This is an approximation of the usual run-based fairness: it is a property
// of the repeated cycle, so a run is treated as fair when its cycle is.
pub enum Fairness {
	none
	weak
	strong
}

// PropertyKind names the liveness property expressed by a `Property`.
pub enum PropertyKind {
	eventually
	always_eventually
	eventually_always
	leads_to
}

// Property is a liveness property over the states of a model.
//
// `holds` is the state predicate P. `then` is the second predicate Q of a
// `leads_to` property and is unused by the other kinds. Build properties with
// `eventually`, `always_eventually`, `eventually_always` and `leads_to`
// instead of filling the fields by hand.
pub struct Property[S] {
pub:
	kind  PropertyKind
	holds fn (s S) bool @[required]
	then  fn (s S) bool @[required]
}

// any_state is the default second predicate: it holds in every state.
fn any_state[S](_ S) bool {
	return true
}

// eventually returns the property <>p: p holds at least once on every run.
pub fn eventually[S](p fn (s S) bool) Property[S] {
	return Property[S]{
		kind:  .eventually
		holds: p
		then:  any_state[S]
	}
}

// always_eventually returns the property []<>p: p holds infinitely often.
pub fn always_eventually[S](p fn (s S) bool) Property[S] {
	return Property[S]{
		kind:  .always_eventually
		holds: p
		then:  any_state[S]
	}
}

// eventually_always returns the property <>[]p: p holds from some point on.
pub fn eventually_always[S](p fn (s S) bool) Property[S] {
	return Property[S]{
		kind:  .eventually_always
		holds: p
		then:  any_state[S]
	}
}

// leads_to returns the property p ~> q: every p state is followed by a q
// state.
pub fn leads_to[S](p fn (s S) bool, q fn (s S) bool) Property[S] {
	return Property[S]{
		kind:  .leads_to
		holds: p
		then:  q
	}
}

// LivenessOptions configures a single `liveness` run.
@[params]
pub struct LivenessOptions {
pub:
	// max_states is the maximum number of states to discover. Reaching it
	// makes the result `.bounded`, never `.proved`.
	max_states int = 10_000
	// max_depth is the maximum distance from the initial state at which new
	// states are discovered.
	max_depth int = 100
	// fairness selects which cycles count as fair.
	fairness Fairness = .weak
}

// Lasso is a liveness counterexample: a finite stem followed by a cycle that
// repeats forever.
pub struct Lasso[A] {
pub:
	// stem is the action sequence from the initial state to the cycle.
	stem []A
	// cycle is the action sequence of the repeated cycle. It is empty when
	// the counterexample is a terminal state.
	cycle []A
}

// str formats the lasso as a short human readable report.
pub fn (l Lasso[A]) str() string {
	mut lines := []string{}
	if l.stem.len > 0 {
		lines << 'stem: ${render_actions(l.stem)}'
	}
	if l.cycle.len > 0 {
		lines << 'cycle: ${render_actions(l.cycle)}'
	}
	return lines.join('\n')
}

// LivenessProof is the result of checking a liveness property.
pub struct LivenessProof[A] {
pub:
	// verdict is the outcome of the run.
	verdict Verdict
	// stats records the explored state space. When the verdict is
	// `.violated`, `stats.depth` is the length of the lasso prefix.
	stats Stats
	// lasso is the counterexample. It is empty unless `verdict` is
	// `.violated`.
	lasso Lasso[A]
	// detail describes the violation or the limit that stopped the run.
	detail string
}

// str formats the proof as a short human readable report.
pub fn (p LivenessProof[A]) str() string {
	mut lines := []string{}
	match p.verdict {
		.proved {
			lines << 'proved: all ${p.stats.states} reachable states checked'
		}
		.bounded {
			lines << 'bounded: ${p.detail}'
		}
		.violated {
			lines << 'violated: ${p.detail}'
			if p.lasso.stem.len > 0 || p.lasso.cycle.len > 0 {
				lines << p.lasso.str()
			}
		}
	}
	lines << 'states: ${p.stats.states}, edges: ${p.stats.edges}, depth: ${p.stats.depth}'
	return lines.join('\n')
}

// assert_proved panics unless the proof verdict is `.proved`.
//
// Use it in tests and assertions where a bounded or violated run must fail the
// caller instead of passing silently.
pub fn (p LivenessProof[A]) assert_proved() {
	if p.verdict != .proved {
		panic('verify: expected a proved liveness property, got ${p.verdict}: ${p.detail}')
	}
}

// liveness checks a liveness property over every run reachable from
// `model.init()` and returns the result as a `LivenessProof`.
//
// The reachable state graph is explored breadth-first, within `options`, and
// then decomposed into strongly connected components. A counterexample is a
// reachable lasso whose cycle is fair and violates the property:
//
// - `always_eventually` P ([]<>P): a fair cycle where P never holds.
// - `eventually` P (<>P): a fair cycle or terminal state where P never holds.
// - `eventually_always` P (<>[]P): a fair cycle that contains a !P state.
// - `leads_to` P ~> Q: a fair cycle or terminal state avoiding Q reachable
//   from a P state that does not already satisfy Q.
//
// A terminal state is a stuttering cycle: it repeats forever with no enabled
// action, so it is always fair. The verdict is `.proved` only when the
// reachable graph was exhausted and no counterexample was found. A
// `max_states` or `max_depth` limit produces `.bounded`, never `.proved`; a
// counterexample found while a limit would apply is still `.violated`.
//
// Liveness ignores `Model.check`: safety invariants are `explore`'s job.
pub fn liveness[S, A](model Model[S, A], property Property[S], options LivenessOptions) LivenessProof[A] {
	g := build_graph(model, options)
	n := g.states.len
	mut holds := []bool{len: n}
	mut then := []bool{len: n}
	for i in 0 .. n {
		holds[i] = property.holds(g.states[i])
		if property.kind == .leads_to {
			then[i] = property.then(g.states[i])
		}
	}
	mut allowed := []bool{len: n, init: true}
	match property.kind {
		.eventually, .always_eventually {
			for i in 0 .. n {
				allowed[i] = !holds[i]
			}
		}
		.eventually_always {}
		.leads_to {
			for i in 0 .. n {
				allowed[i] = !then[i]
			}
		}
	}
	result := fair_search(g, allowed, options.fairness)
	mut max_depth := 0
	for d in g.depths {
		if d > max_depth {
			max_depth = d
		}
	}
	stats := Stats{
		states: n
		edges:  g.edges
		depth:  max_depth
	}
	lasso, found := find_violation(g, property, holds, allowed, result)
	if found {
		return LivenessProof[A]{
			verdict: .violated
			stats:   Stats{
				states: stats.states
				edges:  stats.edges
				depth:  lasso.stem.len + lasso.cycle.len
			}
			lasso:   lasso
			detail:  '${property.kind} violated'
		}
	}
	if g.limit != '' {
		return LivenessProof[A]{
			verdict: .bounded
			stats:   stats
			detail:  g.limit
		}
	}
	return LivenessProof[A]{
		verdict: .proved
		stats:   stats
	}
}

// StateGraph is the reachable transition graph of a model.
struct StateGraph[S, A] {
mut:
	states   []S
	adj      [][]int
	labels   [][]A
	enabled  [][]A
	parents  []int
	incoming []A
	depths   []int
	edges    int
	limit    string
}

// build_graph explores every state reachable from the initial state, within
// the given limits. Limits only stop new states from being discovered: an edge
// to an already known state is always recorded, because it can close a real
// cycle.
fn build_graph[S, A](model Model[S, A], options LivenessOptions) StateGraph[S, A] {
	mut g := StateGraph[S, A]{}
	initial := model.init()
	g.states << initial
	mut keys := map[string]int{}
	keys[model.key(initial)] = 0
	g.parents << -1
	g.depths << 0
	mut queue := [0]
	mut head := 0
	for head < queue.len {
		i := queue[head]
		head++
		state := g.states[i]
		mut out := []int{}
		mut labels := []A{}
		mut enabled := []A{}
		for a in model.actions(state) {
			next := model.step(state, a) or { continue }
			enabled << a
			g.edges++
			next_key := model.key(next)
			if next_key in keys {
				out << keys[next_key]
				labels << a
				continue
			}
			depth := g.depths[i] + 1
			if depth > options.max_depth {
				g.limit = 'max_depth limit reached'
				continue
			}
			if g.states.len >= options.max_states {
				g.limit = 'max_states limit reached'
				continue
			}
			keys[next_key] = g.states.len
			g.states << next
			g.parents << i
			g.incoming << a
			g.depths << depth
			out << g.states.len - 1
			labels << a
			queue << g.states.len - 1
		}
		g.adj << out
		g.labels << labels
		g.enabled << enabled
	}
	return g
}

// Components is a strongly connected component decomposition of a subgraph.
struct Components {
	id    []int // component id of every node, or -1 outside the subgraph
	count int
	nodes []int // node ids grouped by component
	start []int // component c owns nodes[start[c]..start[c + 1]]
}

// scc_ids labels the strongly connected components of the subgraph induced by
// `allowed` with Kosaraju's algorithm. Nodes outside the subgraph get -1 and
// component ids are dense and assigned in reverse finishing order.
fn scc_ids(adj [][]int, allowed []bool) []int {
	n := adj.len
	mut comp := []int{len: n, init: -1}
	mut visited := []bool{len: n}
	mut order := []int{}
	mut next_edge := []int{len: n}
	for start in 0 .. n {
		if !allowed[start] || visited[start] {
			continue
		}
		visited[start] = true
		mut stack := [start]
		for stack.len > 0 {
			u := stack[stack.len - 1]
			if next_edge[u] < adj[u].len {
				v := adj[u][next_edge[u]]
				next_edge[u]++
				if allowed[v] && !visited[v] {
					visited[v] = true
					stack << v
				}
			} else {
				order << u
				stack.pop()
			}
		}
	}
	mut radj := [][]int{len: n}
	for u in 0 .. n {
		if !allowed[u] {
			continue
		}
		for v in adj[u] {
			if allowed[v] {
				radj[v] << u
			}
		}
	}
	mut id := 0
	for k in 0 .. order.len {
		root := order[order.len - 1 - k]
		if comp[root] >= 0 {
			continue
		}
		comp[root] = id
		mut stack := [root]
		for stack.len > 0 {
			u := stack.pop()
			for v in radj[u] {
				if comp[v] < 0 {
					comp[v] = id
					stack << v
				}
			}
		}
		id++
	}
	return comp
}

// components_of decomposes the subgraph induced by `allowed` and groups its
// nodes by component.
fn components_of(adj [][]int, allowed []bool) Components {
	ids := scc_ids(adj, allowed)
	n := adj.len
	mut count := 0
	for c in ids {
		if c >= count {
			count = c + 1
		}
	}
	mut sizes := []int{len: count}
	for c in ids {
		if c >= 0 {
			sizes[c]++
		}
	}
	mut start := []int{len: count + 1}
	for c in 0 .. count {
		start[c + 1] = start[c] + sizes[c]
	}
	mut fill := start.clone()
	mut nodes := []int{len: start[count]}
	for u in 0 .. n {
		c := ids[u]
		if c >= 0 {
			nodes[fill[c]] = u
			fill[c]++
		}
	}
	return Components{
		id:    ids
		count: count
		nodes: nodes
		start: start
	}
}

// FairResult is the outcome of searching a subgraph for fair cycles.
struct FairResult {
	allowed []bool
	comps   Components
	fair    []bool
}

// fair_search finds the components of `allowed` that contain a fair cycle.
//
// Weak fairness is exact at the component level: a cycle inside a component
// sees exactly the actions enabled in every state of the component, so the
// component contains a fair cycle exactly when those actions are all taken
// somewhere inside it. Strong fairness is a greatest fixpoint: a state that
// enables an action no cycle of its component can take is removed, and the
// decomposition is repeated.
fn fair_search[S, A](g StateGraph[S, A], allowed []bool, fairness Fairness) FairResult {
	mut allowed_set := allowed.clone()
	if fairness == .strong {
		for {
			comps := components_of(g.adj, allowed_set)
			mut removed := false
			for c in 0 .. comps.count {
				if !has_cycle(g, comps, c) {
					continue
				}
				enabled_some, taken := action_sets(g, comps, c)
				mut missing := false
				for a in enabled_some {
					if a in taken {
						continue
					}
					for k in comps.start[c] .. comps.start[c + 1] {
						v := comps.nodes[k]
						if a in g.enabled[v] {
							allowed_set[v] = false
						}
					}
					removed = true
					missing = true
					break
				}
				if missing {
					break
				}
			}
			if !removed {
				break
			}
		}
	}
	comps := components_of(g.adj, allowed_set)
	mut fair := []bool{len: comps.count}
	for c in 0 .. comps.count {
		if !has_cycle(g, comps, c) {
			continue
		}
		enabled_some, taken := action_sets(g, comps, c)
		match fairness {
			.none {
				fair[c] = true
			}
			.weak {
				enabled_all := enabled_in_all(g, comps, c)
				fair[c] = subset(enabled_all, taken)
			}
			.strong {
				fair[c] = subset(enabled_some, taken)
			}
		}
	}
	return FairResult{
		allowed: allowed_set
		comps:   comps
		fair:    fair
	}
}

// has_cycle reports whether component `c` contains an edge, that is, whether
// it is a real cycle rather than a lone terminal state.
fn has_cycle[S, A](g StateGraph[S, A], comps Components, c int) bool {
	if comps.start[c + 1] - comps.start[c] > 1 {
		return true
	}
	u := comps.nodes[comps.start[c]]
	for v in g.adj[u] {
		if v == u {
			return true
		}
	}
	return false
}

// action_sets returns the actions enabled in some state of component `c` and
// the actions taken by an edge inside it.
fn action_sets[S, A](g StateGraph[S, A], comps Components, c int) ([]A, []A) {
	mut enabled_some := []A{}
	mut taken := []A{}
	for k in comps.start[c] .. comps.start[c + 1] {
		u := comps.nodes[k]
		for a in g.enabled[u] {
			if a !in enabled_some {
				enabled_some << a
			}
		}
		for e in 0 .. g.adj[u].len {
			v := g.adj[u][e]
			if comps.id[v] != c {
				continue
			}
			a := g.labels[u][e]
			if a !in taken {
				taken << a
			}
		}
	}
	return enabled_some, taken
}

// enabled_in_all returns the actions enabled in every state of component `c`.
fn enabled_in_all[S, A](g StateGraph[S, A], comps Components, c int) []A {
	mut all := []A{}
	first := comps.nodes[comps.start[c]]
	all << g.enabled[first]
	for k in comps.start[c] + 1 .. comps.start[c + 1] {
		u := comps.nodes[k]
		mut kept := []A{}
		for a in all {
			if a in g.enabled[u] {
				kept << a
			}
		}
		all = kept
	}
	return all
}

// subset reports whether every element of `small` is in `big`.
fn subset[T](small []T, big []T) bool {
	for x in small {
		if x !in big {
			return false
		}
	}
	return true
}

// find_violation looks for a fair cycle, or a terminal state, that violates the
// property, and returns it as a lasso.
fn find_violation[S, A](g StateGraph[S, A], property Property[S], holds []bool, path_allowed []bool, result FairResult) (Lasso[A], bool) {
	n := g.states.len
	mut targets := []bool{len: n}
	for c in 0 .. result.comps.count {
		if !result.fair[c] {
			continue
		}
		mut qualifies := true
		if property.kind == .eventually_always {
			qualifies = false
			for k in result.comps.start[c] .. result.comps.start[c + 1] {
				if !holds[result.comps.nodes[k]] {
					qualifies = true
				}
			}
		}
		if !qualifies {
			continue
		}
		for k in result.comps.start[c] .. result.comps.start[c + 1] {
			targets[result.comps.nodes[k]] = true
		}
	}
	for i in 0 .. n {
		if !result.allowed[i] || g.enabled[i].len > 0 {
			continue
		}
		if property.kind == .eventually_always && holds[i] {
			continue
		}
		targets[i] = true
	}
	if property.kind == .eventually {
		// <>P is already satisfied when the initial state holds P, and it is
		// satisfied the moment P appears on the path, so the whole run to the
		// violating loop must stay in !P.
		if holds[0] {
			return Lasso[A]{}, false
		}
		path, entry := path_to_target(g, 0, targets, path_allowed)
		if entry < 0 {
			return Lasso[A]{}, false
		}
		return build_lasso(g, path, entry, component_of(result, entry)), true
	}
	if property.kind != .leads_to {
		for i in 0 .. n {
			if !targets[i] {
				continue
			}
			return build_lasso(g, witness(g.parents, g.incoming, i), i, component_of(result, i)), true
		}
		return Lasso[A]{}, false
	}
	// Strong fairness restricts the repeated cycle only. A finite path
	// from P to the cycle may pass through any state where Q is false.
	reach := can_reach(g, path_allowed, targets)
	mut source := -1
	for i in 0 .. n {
		if holds[i] && path_allowed[i] && reach[i] {
			source = i
			break
		}
	}
	if source < 0 {
		return Lasso[A]{}, false
	}
	path, entry := path_to_target(g, source, targets, path_allowed)
	mut stem := witness(g.parents, g.incoming, source)
	stem << path
	return build_lasso(g, stem, entry, component_of(result, entry)), true
}

// component_of returns the nodes of the component containing `node`, or an
// empty list for a node outside the decomposed subgraph.
fn component_of(result FairResult, node int) []int {
	c := result.comps.id[node]
	if c < 0 {
		return []int{}
	}
	return result.comps.nodes[result.comps.start[c]..result.comps.start[c + 1]]
}

// build_lasso joins a stem ending at `entry` with a closed walk of the
// component starting and ending at `entry`.
fn build_lasso[S, A](g StateGraph[S, A], stem []A, entry int, comp []int) Lasso[A] {
	if comp.len == 0 {
		return Lasso[A]{
			stem: stem
		}
	}
	mut in_comp := []bool{len: g.states.len}
	for u in comp {
		in_comp[u] = true
	}
	return Lasso[A]{
		stem:  stem
		cycle: cycle_walk(g, entry, comp, in_comp)
	}
}

// cycle_walk builds a closed walk of `comp` starting and ending at `start`
// that visits every state of the component and takes every action that an edge
// of the component can take. With such a walk, the fairness conditions of the
// component and of the walk coincide.
fn cycle_walk[S, A](g StateGraph[S, A], start int, comp []int, in_comp []bool) []A {
	mut walk := []A{}
	mut current := start
	mut covered := []A{}
	for u in comp {
		for e in 0 .. g.adj[u].len {
			v := g.adj[u][e]
			if !in_comp[v] {
				continue
			}
			a := g.labels[u][e]
			if a in covered {
				continue
			}
			walk << path_within(g, current, u, in_comp)
			walk << a
			covered << a
			current = v
		}
	}
	for u in comp {
		walk << path_within(g, current, u, in_comp)
		current = u
	}
	walk << path_within(g, current, start, in_comp)
	return walk
}

// path_within returns a shortest action sequence from `from` to `to` using
// only states of `in_comp`, or an empty list when `from` is `to` or `to` is
// unreachable.
fn path_within[S, A](g StateGraph[S, A], from int, to int, in_comp []bool) []A {
	if from == to {
		return []A{}
	}
	n := g.states.len
	mut parent := []int{len: n, init: -1}
	mut parent_action := []A{len: n}
	mut visited := []bool{len: n}
	visited[from] = true
	mut queue := [from]
	mut head := 0
	mut found := false
	for head < queue.len {
		u := queue[head]
		head++
		if u == to {
			found = true
			break
		}
		for e in 0 .. g.adj[u].len {
			v := g.adj[u][e]
			if !in_comp[v] || visited[v] {
				continue
			}
			visited[v] = true
			parent[v] = u
			parent_action[v] = g.labels[u][e]
			queue << v
		}
	}
	if !found {
		return []A{}
	}
	mut reversed := []A{}
	mut cur := to
	for cur != from {
		reversed << parent_action[cur]
		cur = parent[cur]
	}
	reversed.reverse_in_place()
	return reversed
}

// can_reach marks every state of `allowed` from which a target is reachable
// without leaving `allowed`.
fn can_reach[S, A](g StateGraph[S, A], allowed []bool, targets []bool) []bool {
	n := g.states.len
	mut radj := [][]int{len: n}
	for u in 0 .. n {
		if !allowed[u] {
			continue
		}
		for v in g.adj[u] {
			if allowed[v] {
				radj[v] << u
			}
		}
	}
	mut reach := []bool{len: n}
	mut queue := []int{}
	for i in 0 .. n {
		if targets[i] && allowed[i] {
			reach[i] = true
			queue << i
		}
	}
	mut head := 0
	for head < queue.len {
		u := queue[head]
		head++
		for v in radj[u] {
			if !reach[v] {
				reach[v] = true
				queue << v
			}
		}
	}
	return reach
}

// path_to_target returns a shortest action sequence from `source` to the
// nearest target and the index of that target.
fn path_to_target[S, A](g StateGraph[S, A], source int, targets []bool, allowed []bool) ([]A, int) {
	if targets[source] {
		return []A{}, source
	}
	n := g.states.len
	mut parent := []int{len: n, init: -1}
	mut parent_action := []A{len: n}
	mut visited := []bool{len: n}
	visited[source] = true
	mut queue := [source]
	mut head := 0
	mut entry := -1
	for head < queue.len {
		u := queue[head]
		head++
		for e in 0 .. g.adj[u].len {
			v := g.adj[u][e]
			if !allowed[v] || visited[v] {
				continue
			}
			visited[v] = true
			parent[v] = u
			parent_action[v] = g.labels[u][e]
			if targets[v] {
				entry = v
				break
			}
			queue << v
		}
		if entry >= 0 {
			break
		}
	}
	if entry < 0 {
		return []A{}, -1
	}
	mut reversed := []A{}
	mut cur := entry
	for cur != source {
		reversed << parent_action[cur]
		cur = parent[cur]
	}
	reversed.reverse_in_place()
	return reversed, entry
}

// render_actions formats an action sequence for humans.
fn render_actions[A](actions []A) string {
	mut parts := []string{cap: actions.len}
	for a in actions {
		parts << a.str()
	}
	return parts.join(', ')
}
