module optimize

import os
import v.ssa

// Pass is a single optimizer step. Implementations are stateless; shared
// pipeline state (target options, CFG snapshot, dominator info) travels in
// the PassContext the manager threads through the run.
pub interface Pass {
	// label names the step for verifier checkpoints. An empty label
	// disables the structured checkpoint after this pass.
	label() string
	// run executes the step against the module.
	run(mut m ssa.Module, mut ctx PassContext)
}

// PassContext carries the shared state passes need beyond the module:
// the pipeline options plus the CFG snapshot and dominator info that
// SSA construction computes once and reuses.
pub struct PassContext {
mut:
	opts OptimizeOptions
	cfg  CfgData
	dom  DomInfo
}

// PassManager runs an ordered list of passes with optional structured
// verification after every labeled pass.
pub struct PassManager {
pub mut:
	passes []Pass
}

// new creates a PassManager value for optimize.
pub fn PassManager.new(passes []Pass) PassManager {
	return PassManager{
		passes: passes
	}
}

// add registers one pass at the end of the pipeline.
pub fn (mut pm PassManager) add(p Pass) {
	pm.passes << p
}

// run executes every pass in order. When verification is requested it runs
// the structured verifier after each labeled pass, exactly where the
// previous handwritten pipeline put its checkpoints.
pub fn (mut pm PassManager) run(mut m ssa.Module, opts OptimizeOptions) {
	mut ctx := PassContext{
		opts: opts
	}
	disabled_parts := os.getenv('V3_SSA_O3_DISABLE').split(',').map(it.trim_space())
	for i in 0 .. pm.passes.len {
		mut p := pm.passes[i]
		if p.label() != '' && p.label() in disabled_parts {
			continue
		}
		p.run(mut m, mut ctx)
		if p.label() != '' && (opts.verify_each_pass || opts.strict_verify) {
			verify_and_panic_with_options(m, p.label(), VerifyPanicOptions{
				allow_noncritical: !opts.strict_verify
			})
		}
	}
}

// default_pipeline builds the production pass list for the given options.
// It performs the same steps, in the same order and under the same
// conditions, as the previous handwritten pipeline.
pub fn default_pipeline(opts OptimizeOptions) []Pass {
	mut passes := []Pass{}
	passes << NormalizePass{}
	if opts.mem2reg {
		passes << InlinePass{}
	}
	passes << FoldPass{}
	if opts.o3 {
		passes << SccpPass{}
		passes << SpecializePass{}
	}
	passes << BranchPass{}
	if opts.mem2reg {
		passes << PreSsaPass{}
		passes << DominatorsPass{}
		passes << Mem2regPass{}
		passes << SimplifyPhiPass{}
		if opts.o3 {
			passes << LoopPass{}
			passes << SroaPass{}
		}
		passes << CsePass{}
		if opts.o3 {
			passes << GvnPass{}
		}
		passes << MemoryPass{}
		if opts.o3 {
			passes << MemoryO3Pass{}
		}
		passes << SimplifyPhi2Pass{}
		if opts.o3 {
			passes << VrangePass{}
			passes << JumpThreadPass{}
		}
	}
	if opts.eliminate_phis {
		passes << EliminatePhiPass{}
	}
	passes << CleanupPass{}
	passes << FinalizePass{}
	return passes
}

// NormalizePass rebuilds use-lists and the CFG, then runs the lenient
// verifier over the pipeline input.
struct NormalizePass {}

fn (p NormalizePass) label() string {
	return 'input'
}

fn (p NormalizePass) run(mut m ssa.Module, mut _ctx PassContext) {
	rebuild_use_lists(mut m)
	build_cfg(mut m)
	verify_ssa(m, 'initial normalization')
}

// InlinePass inlines small callees, then rebuilds use-lists.
struct InlinePass {}

fn (p InlinePass) label() string {
	return 'inline'
}

fn (p InlinePass) run(mut m ssa.Module, mut ctx PassContext) {
	inline_functions_with_pgo(mut m, ctx.opts.pgo_data)
	rebuild_use_lists(mut m)
	// Folding reads instruction operands. BranchPass rebuilds the CFG before
	// the next edge consumer unless the inline checkpoint needs it first.
	if ctx.opts.verify_each_pass || ctx.opts.strict_verify {
		build_cfg(mut m)
	}
}

// FoldPass folds constants. No checkpoint follows it.
struct FoldPass {}

fn (p FoldPass) label() string {
	return ''
}

fn (p FoldPass) run(mut m ssa.Module, mut _ctx PassContext) {
	constant_fold(mut m)
}

// BranchPass folds branches, rebuilds the CFG, and reprunes phi operands.
// No checkpoint follows it.
struct BranchPass {}

fn (p BranchPass) label() string {
	return ''
}

fn (p BranchPass) run(mut m ssa.Module, mut _ctx PassContext) {
	branch_fold(mut m)
	build_cfg(mut m)
	prune_phi_operands(mut m)
}

// PreSsaPass normalizes the CFG before SSA construction: dead code and
// unreachable blocks go, remaining blocks merge, phis forget dead edges.
// No checkpoint follows it.
struct PreSsaPass {}

fn (p PreSsaPass) label() string {
	return ''
}

fn (p PreSsaPass) run(mut m ssa.Module, mut _ctx PassContext) {
	dead_code_elimination(mut m)
	remove_unreachable_blocks(mut m)
	merge_blocks(mut m)
	prune_phi_operands(mut m)
}

// DominatorsPass snapshots the CFG and computes dominator info for the
// passes that follow.
struct DominatorsPass {}

fn (p DominatorsPass) label() string {
	return 'compute_dominators'
}

fn (p DominatorsPass) run(mut m ssa.Module, mut ctx PassContext) {
	ctx.cfg = cfg_data_from_module(m)
	ctx.dom = compute_dominators(mut m, &ctx.cfg)
}

// Mem2regPass promotes scalar allocas to SSA values and phi nodes.
struct Mem2regPass {}

fn (p Mem2regPass) label() string {
	return 'mem2reg'
}

fn (p Mem2regPass) run(mut m ssa.Module, mut ctx PassContext) {
	promote_memory_to_register(mut m, ctx.dom, &ctx.cfg)
	// Inlined copies only show their local destinations once argument
	// slots are promoted. The CFG is unchanged, so the dominators still hold.
	if lower_scalar_copies(mut m) {
		// Drop the dead address tests so the locals have only loads and stores.
		dead_code_elimination(mut m)
		rebuild_use_lists(mut m)
		promote_memory_to_register(mut m, ctx.dom, &ctx.cfg)
	}
	hoist_immutable_struct_fields(mut m)
	forward_readonly_call_args(mut m)
	pass_large_params_by_reference(mut m)
	propagate_copy_destinations(mut m)
	duplicate_phi_returns(mut m)
	split_string_phis(mut m)
}

// SimplifyPhiPass simplifies phi nodes after SSA construction.
struct SimplifyPhiPass {}

fn (p SimplifyPhiPass) label() string {
	return 'simplify_phi'
}

fn (p SimplifyPhiPass) run(mut m ssa.Module, mut _ctx PassContext) {
	simplify_phi_nodes(mut m)
}

// CsePass folds again now that locals are in SSA form, then eliminates
// common subexpressions.
struct CsePass {}

fn (p CsePass) label() string {
	return 'cse'
}

fn (p CsePass) run(mut m ssa.Module, mut _ctx PassContext) {
	constant_fold(mut m)
	common_subexpression_elimination(mut m, false)
}

// MemoryPass optimizes memory operations on SSA-form locals.
struct MemoryPass {}

fn (p MemoryPass) label() string {
	return 'memory'
}

fn (p MemoryPass) run(mut m ssa.Module, mut _ctx PassContext) {
	optimize_memory(mut m)
	if m.target.uses_native_ssa() {
		// Forwarding makes repeated loads, and the compares on them, the same.
		common_subexpression_elimination(mut m, true)
	}
	// Once CSE and forwarding leave one tested value per chain block.
	balance_equality_chains(mut m)
}

// SimplifyPhi2Pass simplifies phi nodes once more after memory
// optimization. No checkpoint follows it.
struct SimplifyPhi2Pass {}

fn (p SimplifyPhi2Pass) label() string {
	return ''
}

fn (p SimplifyPhi2Pass) run(mut m ssa.Module, mut _ctx PassContext) {
	// Promotion and forwarding can expose constant conditions in inlined
	// code. Remove dead edges before generating the phi copies for them.
	if !m.target.uses_native_ssa() {
		simplify_phi_nodes(mut m)
		return
	}
	mut threaded := fold_dominated_branches(mut m)
	for func in m.funcs {
		for block in func.blocks {
			if block != func.blocks[0] && thread_boolean_join(mut m, block) {
				threaded = true
			}
		}
	}
	if branch_fold(mut m) || threaded {
		build_cfg(mut m)
		remove_unreachable_blocks(mut m)
		build_cfg(mut m)
		prune_phi_operands(mut m)
	}
	simplify_phi_nodes(mut m)
}

// EliminatePhiPass lowers phi nodes to assign copies for backends that
// cannot resolve phis natively.
struct EliminatePhiPass {}

fn (p EliminatePhiPass) label() string {
	return 'eliminate_phi'
}

fn (p EliminatePhiPass) run(mut m ssa.Module, mut _ctx PassContext) {
	eliminate_phi_nodes(mut m)
}

// CleanupPass removes dead code and unreachable blocks, merges or rebuilds
// the CFG depending on the mode, and reprunes phi operands.
// No checkpoint follows it.
struct CleanupPass {}

fn (p CleanupPass) label() string {
	return ''
}

fn (p CleanupPass) run(mut m ssa.Module, mut ctx PassContext) {
	dead_code_elimination(mut m)
	remove_unreachable_blocks(mut m)
	if ctx.opts.mem2reg {
		build_cfg(mut m)
	} else {
		merge_blocks(mut m)
	}
	prune_phi_operands(mut m)
}

// FinalizePass runs the lenient verifier over the pipeline output.
struct FinalizePass {}

fn (p FinalizePass) label() string {
	return 'final'
}

fn (p FinalizePass) run(mut m ssa.Module, mut _ctx PassContext) {
	order_blocks_rpo(mut m)
	verify_ssa(m, 'optimization')
}

// o3_refresh restores the use lists and CFG after a pass that rewrote the IR.
fn o3_refresh(mut m ssa.Module) {
	rebuild_use_lists(mut m)
	build_cfg(mut m)
}

// SccpPass propagates constants and CFG reachability across phis and branches.
struct SccpPass {}

fn (p SccpPass) label() string {
	return 'sccp'
}

fn (p SccpPass) run(mut m ssa.Module, mut _ctx PassContext) {
	if sccp_optimize(mut m) {
		o3_refresh(mut m)
	}
}

// SpecializePass clones small callees for call sites with constant arguments.
struct SpecializePass {}

fn (p SpecializePass) label() string {
	return 'specialize'
}

fn (p SpecializePass) run(mut m ssa.Module, mut _ctx PassContext) {
	if specialize_constant_args(mut m) {
		o3_refresh(mut m)
	}
}

// LoopPass hoists loop-invariant code and reduces invariant induction arithmetic.
struct LoopPass {}

fn (p LoopPass) label() string {
	return 'loops'
}

fn (p LoopPass) run(mut m ssa.Module, mut _ctx PassContext) {
	if optimize_loops(mut m) {
		o3_refresh(mut m)
	}
}

// SroaPass replaces scalar-accessed non-escaping aggregates with scalars.
struct SroaPass {}

fn (p SroaPass) label() string {
	return 'sroa'
}

fn (p SroaPass) run(mut m ssa.Module, mut _ctx PassContext) {
	if sroa(mut m) {
		o3_refresh(mut m)
	}
}

// GvnPass eliminates globally equivalent pure expressions.
struct GvnPass {}

fn (p GvnPass) label() string {
	return 'gvn'
}

fn (p GvnPass) run(mut m ssa.Module, mut _ctx PassContext) {
	if gvn_optimize(mut m) {
		o3_refresh(mut m)
	}
}

// MemoryO3Pass forwards loads and removes dead stores across basic blocks.
struct MemoryO3Pass {}

fn (p MemoryO3Pass) label() string {
	return 'memory_o3'
}

fn (p MemoryO3Pass) run(mut m ssa.Module, mut _ctx PassContext) {
	if memory_o3(mut m) {
		o3_refresh(mut m)
	}
}

// VrangePass simplifies branches and comparisons using integer range bounds.
struct VrangePass {}

fn (p VrangePass) label() string {
	return 'vrange'
}

fn (p VrangePass) run(mut m ssa.Module, mut _ctx PassContext) {
	if vrange_simplify(mut m) {
		o3_refresh(mut m)
	}
}

// JumpThreadPass redirects edges whose outcome is implied by a predecessor.
struct JumpThreadPass {}

fn (p JumpThreadPass) label() string {
	return 'thread_jumps'
}

fn (p JumpThreadPass) run(mut m ssa.Module, mut _ctx PassContext) {
	if thread_jumps(mut m) {
		o3_refresh(mut m)
	}
}
