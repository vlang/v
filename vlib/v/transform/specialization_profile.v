module transform

import time

// specialization_profile_prefix identifies timing records forwarded from an instance-check process.
pub const specialization_profile_prefix = '  [ttime] specialization'

enum SpecializationWork {
	instance_clone
	type_substitution
	type_resolution
	call_resolution
	body_recheck
	specialized_body_lowering
	late_body_lowering
}

struct SpecializationSample {
mut:
	calls int
	ns    u64
}

// Each worker accumulates its own samples. The parent combines them after the
// worker stops, so these inclusive elapsed times can overlap across threads.
struct SpecializationProfile {
mut:
	phase   string
	rounds  int
	samples [7]SpecializationSample
}

fn (p &SpecializationProfile) fork() &SpecializationProfile {
	return if isnil(p) { unsafe { nil } } else { &SpecializationProfile{} }
}

@[inline]
fn (p &SpecializationProfile) start() u64 {
	return if isnil(p) { u64(0) } else { time.sys_mono_now() }
}

@[direct_array_access; inline]
fn (mut p SpecializationProfile) record(work SpecializationWork, started u64) {
	if started != 0 {
		p.samples[int(work)].ns += time.sys_mono_now() - started
		p.samples[int(work)].calls++
	}
}

fn (mut p SpecializationProfile) merge(worker &SpecializationProfile) {
	if isnil(worker) {
		return
	}
	for i, sample in worker.samples {
		p.samples[i].calls += sample.calls
		p.samples[i].ns += sample.ns
	}
}

fn (p &SpecializationProfile) instances() int {
	return if isnil(p) { 0 } else { p.samples[int(SpecializationWork.instance_clone)].calls }
}

fn (mut p SpecializationProfile) report_round(queued int, instances_before int, drain_started u64) {
	if !isnil(p) {
		p.rounds++
		instances := p.instances() - instances_before
		drain_us := (time.sys_mono_now() - drain_started) / 1000
		eprintln('${specialization_profile_prefix} [${p.phase}] round=${p.rounds} queued=${queued} new_instances=${instances} drain_wall_us=${drain_us}')
	}
}

fn (p &SpecializationProfile) report() {
	if isnil(p) {
		return
	}
	for i, sample in p.samples {
		work := unsafe { SpecializationWork(i) } // Samples follow the enum order.
		eprintln('${specialization_profile_prefix} [${p.phase}] ${work} calls=${sample.calls} summed_elapsed_us=${sample.ns / 1000}')
	}
}
