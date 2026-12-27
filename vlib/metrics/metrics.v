module metrics

import sync
import math

// Labels are a metric's dimension set, e.g. {'route': '/api/users'}.
// label_key renders a canonical encoding so equal label sets share a series.
fn label_key(labels map[string]string) string {
	mut keys := labels.keys()
	keys.sort()
	mut out := []string{}
	for k in keys {
		assert valid_name(k, false), 'metrics: invalid label name ${k}'
		out << '${k}="${escape_label(labels[k])}"'
	}
	return out.join(',')
}

// SeriesId names one labeled series of an instrument.
struct SeriesId {
	name   string
	labels string
}

fn series_map_key(id SeriesId) string {
	return id.name + '\x00' + id.labels
}

// Counter is a monotonically increasing cumulative counter.
// Its methods block until its internal `sync.Mutex` is acquired; the `try_`
// siblings return an error immediately when that mutex is held.
@[heap]
pub struct Counter {
mut:
	mutex &sync.Mutex = sync.new_mutex()
	vals  map[string]f64
}

// Gauge is a point-in-time value that goes up and down.
// Its methods block until its internal `sync.Mutex` is acquired; the `try_`
// siblings return an error immediately when that mutex is held.
@[heap]
pub struct Gauge {
mut:
	mutex &sync.Mutex = sync.new_mutex()
	vals  map[string]f64
}

// Histogram accumulates observations into fixed buckets plus sum and count,
// in the Prometheus exposition model.
// Its methods block until its internal `sync.Mutex` is acquired; the `try_`
// siblings return an error immediately when that mutex is held.
@[heap]
pub struct Histogram {
mut:
	mutex   &sync.Mutex = sync.new_mutex()
	bounds  []f64
	buckets map[string][]u64
	sums    map[string]f64
	counts  map[string]u64
}

// Registry owns the instruments; create instruments through it so names stay
// namespaced in one place. Its methods block until the registry mutex (and,
// when rendering, each instrument mutex) is acquired; `try_` siblings return
// an error immediately on contention. On Windows, `sync.Mutex.try_lock`
// requires `-d windows_7`; without it the `try_` siblings always report busy.
@[heap]
pub struct Registry {
mut:
	mutex      &sync.Mutex = sync.new_mutex()
	counters   map[string]&Counter
	gauges     map[string]&Gauge
	histograms map[string]&Histogram
}

// new_registry creates an empty Registry. It waits on no locks or channels
// and performs no IO, but initializes an internal mutex via C.
pub fn new_registry() &Registry {
	return &Registry{}
}

// register_counter creates or returns the named counter. The caller must hold
// r.mutex.
fn (mut r Registry) register_counter(name string) &Counter {
	assert valid_name(name, true), 'metrics: invalid instrument name ${name}'
	for existing in r.histograms.keys() {
		assert name !in [existing + '_bucket', existing + '_sum', existing + '_count'], 'metrics: instrument name conflicts with histogram samples'
	}
	assert name !in r.gauges, 'metrics: instrument name already used'
	assert name !in r.histograms, 'metrics: instrument name already used'
	if name !in r.counters {
		r.counters[name] = &Counter{
			mutex: sync.new_mutex()
		}
	}
	return r.counters[name] or { panic('metrics: missing counter') }
}

// counter returns the named counter, creating it on first use. It blocks until
// r.mutex is acquired; use try_counter for a non-blocking attempt.
pub fn (mut r Registry) counter(name string) &Counter {
	r.mutex.lock()
	defer { r.mutex.unlock() }
	return r.register_counter(name)
}

// try_counter is the non-blocking sibling of counter: it uses try_lock on
// r.mutex and returns an error immediately when another thread holds it.
pub fn (mut r Registry) try_counter(name string) !&Counter {
	if !r.mutex.try_lock() {
		return error('metrics: registry lock busy')
	}
	defer { r.mutex.unlock() }
	return r.register_counter(name)
}

// register_gauge creates or returns the named gauge. The caller must hold
// r.mutex.
fn (mut r Registry) register_gauge(name string) &Gauge {
	assert valid_name(name, true), 'metrics: invalid instrument name ${name}'
	for existing in r.histograms.keys() {
		assert name !in [existing + '_bucket', existing + '_sum', existing + '_count'], 'metrics: instrument name conflicts with histogram samples'
	}
	assert name !in r.counters, 'metrics: instrument name already used'
	assert name !in r.histograms, 'metrics: instrument name already used'
	if name !in r.gauges {
		r.gauges[name] = &Gauge{
			mutex: sync.new_mutex()
		}
	}
	return r.gauges[name] or { panic('metrics: missing gauge') }
}

// gauge returns the named gauge, creating it on first use. It blocks until
// r.mutex is acquired; use try_gauge for a non-blocking attempt.
pub fn (mut r Registry) gauge(name string) &Gauge {
	r.mutex.lock()
	defer { r.mutex.unlock() }
	return r.register_gauge(name)
}

// try_gauge is the non-blocking sibling of gauge: it uses try_lock on
// r.mutex and returns an error immediately when another thread holds it.
pub fn (mut r Registry) try_gauge(name string) !&Gauge {
	if !r.mutex.try_lock() {
		return error('metrics: registry lock busy')
	}
	defer { r.mutex.unlock() }
	return r.register_gauge(name)
}

// register_histogram creates or returns the named histogram with the given
// bucket upper bounds (must be finite and strictly ascending). Reusing a name
// requires the same bounds. Invalid configuration panics. The caller must
// hold r.mutex.
fn (mut r Registry) register_histogram(name string, bounds []f64) &Histogram {
	assert valid_name(name, true), 'metrics: invalid instrument name ${name}'
	for existing in r.histograms.keys() {
		assert name !in [existing + '_bucket', existing + '_sum', existing + '_count'], 'metrics: instrument name conflicts with histogram samples'
	}
	assert name !in r.counters, 'metrics: instrument name already used'
	assert name !in r.gauges, 'metrics: instrument name already used'
	for suffix in ['_bucket', '_sum', '_count'] {
		sample := name + suffix
		assert sample !in r.counters && sample !in r.gauges && sample !in r.histograms, 'metrics: histogram sample name already used'
	}
	for i, bound in bounds {
		assert !math.is_nan(bound) && !math.is_inf(bound, 0), 'metrics: bucket bounds must be finite'
		assert i == 0 || bound > bounds[i - 1], 'metrics: bucket bounds must be strictly ascending'
	}
	if existing := r.histograms[name] {
		assert existing.bounds == bounds, 'metrics: bucket bounds differ'
	}
	if name !in r.histograms {
		r.histograms[name] = &Histogram{
			mutex:  sync.new_mutex()
			bounds: bounds.clone()
		}
	}
	return r.histograms[name] or { panic('metrics: missing histogram') }
}

// histogram returns the named histogram with the given bucket upper bounds
// (must be finite and strictly ascending), creating it on first use.
// Reusing a name requires the same bounds. Invalid configuration panics.
// It blocks until r.mutex is acquired; use try_histogram for a non-blocking
// attempt.
pub fn (mut r Registry) histogram(name string, bounds []f64) &Histogram {
	r.mutex.lock()
	defer { r.mutex.unlock() }
	return r.register_histogram(name, bounds)
}

// try_histogram is the non-blocking sibling of histogram: it uses try_lock on
// r.mutex and returns an error immediately when another thread holds it.
pub fn (mut r Registry) try_histogram(name string, bounds []f64) !&Histogram {
	if !r.mutex.try_lock() {
		return error('metrics: registry lock busy')
	}
	defer { r.mutex.unlock() }
	return r.register_histogram(name, bounds)
}

// add_locked increments the labeled series by v. The caller must hold c.mutex.
fn (mut c Counter) add_locked(v f64, k string) {
	c.vals[k] = c.vals[k] + v
}

// add increments the labeled series by v. Negative or NaN increments panic;
// use a gauge for values that decrease. It blocks until c.mutex is acquired;
// use try_add for a non-blocking attempt.
pub fn (mut c Counter) add(v f64, labels map[string]string) {
	assert v >= 0, 'metrics: counter increments must be nonnegative'
	k := series_map_key(SeriesId{'', label_key(labels)})
	c.mutex.lock()
	defer {
		c.mutex.unlock()
	}
	c.add_locked(v, k)
}

// try_add is the non-blocking sibling of add: it uses try_lock on c.mutex
// and returns an error immediately when another thread holds it. It shares
// add's validation and series-update logic.
pub fn (mut c Counter) try_add(v f64, labels map[string]string) ! {
	assert v >= 0, 'metrics: counter increments must be nonnegative'
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !c.mutex.try_lock() {
		return error('metrics: counter lock busy')
	}
	defer {
		c.mutex.unlock()
	}
	c.add_locked(v, k)
}

// get_locked returns the current value of the labeled series. The caller must
// hold c.mutex.
fn (c &Counter) get_locked(k string) f64 {
	return c.vals[k]
}

// get returns the current value of the labeled series (0 if absent). It blocks
// until c.mutex is acquired; use try_get for a non-blocking attempt.
pub fn (c &Counter) get(labels map[string]string) f64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	c.mutex.lock()
	defer {
		c.mutex.unlock()
	}
	return c.get_locked(k)
}

// try_get is the non-blocking sibling of get: it uses try_lock on c.mutex
// and returns an error immediately when another thread holds it.
pub fn (c &Counter) try_get(labels map[string]string) !f64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !c.mutex.try_lock() {
		return error('metrics: counter lock busy')
	}
	defer {
		c.mutex.unlock()
	}
	return c.get_locked(k)
}

// set_locked assigns the labeled series. The caller must hold g.mutex.
fn (mut g Gauge) set_locked(v f64, k string) {
	g.vals[k] = v
}

// set assigns the labeled series. It blocks until g.mutex is acquired; use
// try_set for a non-blocking attempt.
pub fn (mut g Gauge) set(v f64, labels map[string]string) {
	k := series_map_key(SeriesId{'', label_key(labels)})
	g.mutex.lock()
	defer {
		g.mutex.unlock()
	}
	g.set_locked(v, k)
}

// try_set is the non-blocking sibling of set: it uses try_lock on g.mutex
// and returns an error immediately when another thread holds it.
pub fn (mut g Gauge) try_set(v f64, labels map[string]string) ! {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !g.mutex.try_lock() {
		return error('metrics: gauge lock busy')
	}
	defer {
		g.mutex.unlock()
	}
	g.set_locked(v, k)
}

// inc_locked adds v to the labeled series. The caller must hold g.mutex.
fn (mut g Gauge) inc_locked(v f64, k string) {
	g.vals[k] = g.vals[k] + v
}

// inc adds v to the labeled series. It blocks until g.mutex is acquired; use
// try_inc for a non-blocking attempt.
pub fn (mut g Gauge) inc(v f64, labels map[string]string) {
	k := series_map_key(SeriesId{'', label_key(labels)})
	g.mutex.lock()
	defer {
		g.mutex.unlock()
	}
	g.inc_locked(v, k)
}

// try_inc is the non-blocking sibling of inc: it uses try_lock on g.mutex
// and returns an error immediately when another thread holds it.
pub fn (mut g Gauge) try_inc(v f64, labels map[string]string) ! {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !g.mutex.try_lock() {
		return error('metrics: gauge lock busy')
	}
	defer {
		g.mutex.unlock()
	}
	g.inc_locked(v, k)
}

// get_locked returns the current value of the labeled series. The caller must
// hold g.mutex.
fn (g &Gauge) get_locked(k string) f64 {
	return g.vals[k]
}

// get returns the current value of the labeled series (0 if absent). It blocks
// until g.mutex is acquired; use try_get for a non-blocking attempt.
pub fn (g &Gauge) get(labels map[string]string) f64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	g.mutex.lock()
	defer {
		g.mutex.unlock()
	}
	return g.get_locked(k)
}

// try_get is the non-blocking sibling of get: it uses try_lock on g.mutex
// and returns an error immediately when another thread holds it.
pub fn (g &Gauge) try_get(labels map[string]string) !f64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !g.mutex.try_lock() {
		return error('metrics: gauge lock busy')
	}
	defer {
		g.mutex.unlock()
	}
	return g.get_locked(k)
}

// record_locked adds one observation to the labeled series. The caller must
// hold h.mutex.
fn (mut h Histogram) record_locked(v f64, k string) {
	mut counts := h.buckets[k]
	if counts.len == 0 {
		counts = []u64{len: h.bounds.len + 1}
	}
	for i, b in h.bounds {
		if v <= b {
			counts[i]++
		}
	}
	counts[counts.len - 1]++ // +Inf bucket
	h.buckets[k] = counts
	h.sums[k] = h.sums[k] + v
	h.counts[k] = h.counts[k] + 1
}

// record adds one observation to the labeled series' buckets, sum and count.
// It blocks until h.mutex is acquired; use try_record for a non-blocking
// attempt.
pub fn (mut h Histogram) record(v f64, labels map[string]string) {
	assert 'le' !in labels, 'metrics: histogram label le is reserved'
	k := series_map_key(SeriesId{'', label_key(labels)})
	h.mutex.lock()
	defer {
		h.mutex.unlock()
	}
	h.record_locked(v, k)
}

// try_record is the non-blocking sibling of record: it uses try_lock on
// h.mutex and returns an error immediately when another thread holds it.
pub fn (mut h Histogram) try_record(v f64, labels map[string]string) ! {
	assert 'le' !in labels, 'metrics: histogram label le is reserved'
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !h.mutex.try_lock() {
		return error('metrics: histogram lock busy')
	}
	defer {
		h.mutex.unlock()
	}
	h.record_locked(v, k)
}

// bucket_counts_locked returns cumulative per-bucket counts. Caller holds
// h.mutex.
fn (h &Histogram) bucket_counts_locked(k string) []u64 {
	return h.buckets[k].clone()
}

// bucket_counts returns the cumulative per-bucket counts of the labeled
// series, plus one trailing +Inf entry. It blocks until h.mutex is acquired;
// use try_bucket_counts for a non-blocking attempt.
pub fn (h &Histogram) bucket_counts(labels map[string]string) []u64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	h.mutex.lock()
	defer {
		h.mutex.unlock()
	}
	return h.bucket_counts_locked(k)
}

// try_bucket_counts is the non-blocking sibling of bucket_counts: it uses
// try_lock on h.mutex and returns an error immediately when another thread
// holds it.
pub fn (h &Histogram) try_bucket_counts(labels map[string]string) ![]u64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !h.mutex.try_lock() {
		return error('metrics: histogram lock busy')
	}
	defer {
		h.mutex.unlock()
	}
	return h.bucket_counts_locked(k)
}

// sum_locked returns the sum of observations. The caller must hold h.mutex.
fn (h &Histogram) sum_locked(k string) f64 {
	return h.sums[k]
}

// sum returns the sum of observations of the labeled series. It blocks until
// h.mutex is acquired; use try_sum for a non-blocking attempt.
pub fn (h &Histogram) sum(labels map[string]string) f64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	h.mutex.lock()
	defer {
		h.mutex.unlock()
	}
	return h.sum_locked(k)
}

// try_sum is the non-blocking sibling of sum: it uses try_lock on h.mutex
// and returns an error immediately when another thread holds it.
pub fn (h &Histogram) try_sum(labels map[string]string) !f64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !h.mutex.try_lock() {
		return error('metrics: histogram lock busy')
	}
	defer {
		h.mutex.unlock()
	}
	return h.sum_locked(k)
}

// count_locked returns the number of observations. The caller must hold
// h.mutex.
fn (h &Histogram) count_locked(k string) u64 {
	return h.counts[k]
}

// count returns the number of observations of the labeled series. It blocks
// until h.mutex is acquired; use try_count for a non-blocking attempt.
pub fn (h &Histogram) count(labels map[string]string) u64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	h.mutex.lock()
	defer {
		h.mutex.unlock()
	}
	return h.count_locked(k)
}

// try_count is the non-blocking sibling of count: it uses try_lock on h.mutex
// and returns an error immediately when another thread holds it.
pub fn (h &Histogram) try_count(labels map[string]string) !u64 {
	k := series_map_key(SeriesId{'', label_key(labels)})
	if !h.mutex.try_lock() {
		return error('metrics: histogram lock busy')
	}
	defer {
		h.mutex.unlock()
	}
	return h.count_locked(k)
}

// lock_instrument acquires m with the requested wait policy, returning false
// when try_lock fails. One implementation serves both blocking and try_
// entry points.
fn lock_instrument(m &sync.Mutex, try_lock bool) bool {
	if try_lock {
		return m.try_lock()
	}
	m.lock()
	return true
}

// prometheus renders all series using one implementation for both the
// blocking and try_ entry points. try_lock selects try_lock instead of lock
// for the registry and each instrument mutex.
fn (mut r Registry) prometheus(try_lock bool) !string {
	if !lock_instrument(r.mutex, try_lock) {
		return error('metrics: registry lock busy')
	}
	defer { r.mutex.unlock() }
	mut out := []string{}
	for name in r.counters.keys() {
		mut c := r.counters[name] or { continue }
		if !lock_instrument(c.mutex, try_lock) {
			return error('metrics: counter lock busy')
		}
		out << '# HELP ${name} counter'
		out << '# TYPE ${name} counter'
		out << r.render_samples(name, c.vals)
		c.mutex.unlock()
	}
	for name in r.gauges.keys() {
		mut g := r.gauges[name] or { continue }
		if !lock_instrument(g.mutex, try_lock) {
			return error('metrics: gauge lock busy')
		}
		out << '# HELP ${name} gauge'
		out << '# TYPE ${name} gauge'
		out << r.render_samples(name, g.vals)
		g.mutex.unlock()
	}
	for name in r.histograms.keys() {
		mut h := r.histograms[name] or { continue }
		if !lock_instrument(h.mutex, try_lock) {
			return error('metrics: histogram lock busy')
		}
		out << '# HELP ${name} histogram'
		out << '# TYPE ${name} histogram'
		keys := h.buckets.keys()
		for k in keys {
			lbl := render_labels(k)
			prefix := if lbl == '' { '' } else { lbl + ',' }
			counts := h.buckets[k]
			for i, b in h.bounds {
				out << '${name}_bucket{${prefix}${bucket_le(b)}} ${counts[i]}'
			}
			out << '${name}_bucket{${prefix}${bucket_le_inf()}} ${counts[counts.len - 1]}'
			out << '${name}_sum{${lbl}} ${sample_value(h.sums[k])}'
			out << '${name}_count{${lbl}} ${h.counts[k]}'
		}
		h.mutex.unlock()
	}
	return out.join('\n') + '\n'
}

// to_prometheus renders all series in Prometheus text exposition format:
// one HELP/TYPE header pair per instrument plus one line per labeled series.
// It blocks until the registry mutex and each instrument mutex are acquired;
// use try_to_prometheus for a non-blocking attempt.
pub fn (mut r Registry) to_prometheus() string {
	return r.prometheus(false) or { panic('metrics: unexpected lock error: ${err}') }
}

// try_to_prometheus is the non-blocking sibling of to_prometheus: it uses
// try_lock on the registry and instrument mutexes and returns an error
// immediately when any of them is held.
pub fn (mut r Registry) try_to_prometheus() !string {
	return r.prometheus(true)
}

// render_samples renders counter/gauge series lines.
fn (mut r Registry) render_samples(name string, vals map[string]f64) string {
	mut out := []string{}
	for k, v in vals {
		lbl := render_labels(k)
		if lbl == '' {
			out << '${name} ${sample_value(v)}'
		} else {
			out << '${name}{${lbl}} ${sample_value(v)}'
		}
	}
	return out.join('\n')
}

// render_labels extracts canonical, already escaped `k="v"` pairs.
fn render_labels(k string) string {
	return k.all_after('\x00')
}

fn escape_label(value string) string {
	return value.replace('\\', '\\\\').replace('"', '\\"').replace('\n', '\\n')
}

fn valid_name(name string, metric bool) bool {
	if name == '' { return false }
	for i, ch in name {
		if (ch >= `a` && ch <= `z`) || (ch >= `A` && ch <= `Z`) || ch == `_`
			|| (metric && ch == `:`) || (i > 0 && ch >= `0` && ch <= `9`) {
			continue
		}
		return false
	}
	return true
}

fn sample_value(value f64) string {
	if math.is_nan(value) { return 'NaN' }
	if math.is_inf(value, 1) { return '+Inf' }
	if math.is_inf(value, -1) { return '-Inf' }
	return value.str()
}

// bucket_le renders the le="bound" label fragment.
fn bucket_le(b f64) string {
	return 'le="${b}"'
}

// bucket_le_inf renders the le="+Inf" label fragment.
fn bucket_le_inf() string {
	return 'le="+Inf"'
}
