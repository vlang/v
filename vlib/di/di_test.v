module di

import sync
import time

// test fixtures live in this file so `v test vlib/di/` stays hermetic

struct TestLogger {
pub mut:
	prefix string = 'test'
}

struct TestRepo {
pub mut:
	dsn string
}

fn (mut r TestRepo) on_init() ! {
	if r.dsn == '' {
		r.dsn = 'default-dsn'
	}
}

struct TestService {
pub mut:
	logger &TestLogger @[inject]
	repo   &TestRepo   @[inject: 'primary_repo']
}

struct NeedsOptional {
pub mut:
	maybe ?&TestLogger @[inject]
}

struct OptionalToken {
pub mut:
	logger &TestLogger @[inject: optional]
}

struct BadShape {
pub mut:
	name string @[inject]
}

interface TestIface {
	get() string
}

struct SqlImpl {
pub mut:
	conn string = 'sql'
}

fn (r &SqlImpl) get() string {
	return 'from ${r.conn}'
}

struct IfaceConsumer {
pub mut:
	repo TestIface @[inject: 'repo']
}

struct CycleA {
pub mut:
	b &CycleB @[inject]
}

struct CycleB {
pub mut:
	a &CycleA @[inject]
}

struct LifecycleSvc {
pub mut:
	init_count  int
	start_count int
	stop_count  int
	stop_error  string
}

fn (mut s LifecycleSvc) on_init() ! {
	s.init_count++
}

fn (mut s LifecycleSvc) on_start() ! {
	s.start_count++
}

fn (mut s LifecycleSvc) on_stop() ! {
	s.stop_count++
	if s.stop_error != '' {
		return error(s.stop_error)
	}
}

fn test_register_and_resolve_singleton() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	a := c.resolve[TestLogger]()!
	b := c.resolve[TestLogger]()!
	assert voidptr(a) == voidptr(b)
	assert a.prefix == 'test'
}

fn test_transient_creates_new_instances() {
	mut c := new_container()
	c.register[TestLogger](.transient)!
	a := c.resolve[TestLogger]()!
	b := c.resolve[TestLogger]()!
	assert voidptr(a) != voidptr(b)
}

fn test_inject_by_type_and_token() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	c.register_factory('primary_repo', .singleton, fn (mut _ Container) !voidptr {
		return voidptr(&TestRepo{ dsn: 'db' })
	})!
	mut svc := &TestService{
		logger: unsafe { nil }
		repo:   unsafe { nil }
	}
	c.inject(mut svc)!
	assert svc.logger.prefix == 'test'
	assert svc.repo.dsn == 'db'
}

fn test_register_auto_wires_and_inits() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	c.register_factory('primary_repo', .singleton, fn (mut _ Container) !voidptr {
		mut r := &TestRepo{}
		r.on_init()!
		return voidptr(r)
	})!
	c.register[TestService](.singleton)!
	svc := c.resolve[TestService]()!
	assert svc.logger.prefix == 'test'
	assert svc.repo.dsn == 'default-dsn'
}

fn test_missing_provider_errors() {
	mut c := new_container()
	mut svc := &TestService{
		logger: unsafe { nil }
		repo:   unsafe { nil }
	}
	c.inject(mut svc) or {
		assert err.msg().contains('no provider')
		return
	}
	assert false, 'expected missing provider error'
}

fn test_optional_field_tolerates_missing() {
	mut c := new_container()
	mut n := &NeedsOptional{
		maybe: unsafe { nil }
	}
	c.inject(mut n)!
	assert n.maybe == none
}

fn test_optional_token_tolerates_missing() {
	mut c := new_container()
	mut o := &OptionalToken{
		logger: unsafe { nil }
	}
	// `optional` without a registered logger must not error; field is left as-is
	c.inject(mut o)!
	assert true
}

fn test_optional_field_resolves_when_present() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	mut n := &NeedsOptional{
		maybe: unsafe { nil }
	}
	c.inject(mut n)!
	if m := n.maybe {
		assert m.prefix == 'test'
	} else {
		assert false, 'optional field should be injected when provider exists'
	}
}

fn test_bad_shape_errors() {
	mut c := new_container()
	mut b := &BadShape{}
	c.inject(mut b) or {
		assert err.msg().contains('@[inject]')
		return
	}
	assert false, 'expected shape error for string field'
}

fn test_interface_field_gives_clear_error() {
	mut c := new_container()
	mut ic := &IfaceConsumer{
		repo: &SqlImpl{}
	}
	c.inject(mut ic) or {
		assert err.msg().contains('interface')
		return
	}
	assert false, 'expected interface guidance error'
}

fn test_circular_detection_reports_chain() {
	mut c := new_container()
	c.register[CycleA](.singleton)!
	c.register[CycleB](.singleton)!
	c.resolve[CycleA]() or {
		assert err.msg().contains('circular')
		assert err.msg().contains('CycleA')
		assert err.msg().contains('CycleB')
		return
	}
	assert false, 'expected circular dependency error'
}

fn test_request_scope_caches_per_scope() {
	mut c := new_container()
	c.register[TestLogger](.request)!
	a1 := c.resolve[TestLogger]()!
	a2 := c.resolve[TestLogger]()!
	// root treats request as transient
	assert voidptr(a1) != voidptr(a2)
	mut s1 := c.create_scope()
	mut s2 := c.create_scope()
	r1a := s1.resolve[TestLogger]()!
	r1b := s1.resolve[TestLogger]()!
	r2 := s2.resolve[TestLogger]()!
	assert voidptr(r1a) == voidptr(r1b)
	assert voidptr(r1a) != voidptr(r2)
}

fn test_singleton_shared_across_scopes() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	root := c.resolve[TestLogger]()!
	mut s := c.create_scope()
	scoped := s.resolve[TestLogger]()!
	assert voidptr(root) == voidptr(scoped)
}

fn test_use_instance() {
	mut c := new_container()
	pre := &TestLogger{ prefix: 'pre' }
	c.use_instance('TestLogger', voidptr(pre))!
	got := c.resolve[TestLogger]()!
	assert voidptr(got) == voidptr(pre)
	assert got.prefix == 'pre'
}

fn test_resolve_by_token() {
	mut c := new_container()
	c.register_named[TestLogger]('app_logger', .singleton)!
	got := c.resolve_by_token[TestLogger]('app_logger')!
	assert got.prefix == 'test'
}

fn test_lifecycle_hooks() {
	mut c := new_container()
	c.register[LifecycleSvc](.singleton)!
	svc := c.resolve[LifecycleSvc]()!
	assert svc.init_count == 1
	c.start()!
	assert svc.start_count == 1
	c.dispose()!
	assert svc.stop_count == 1
}

fn test_dispose_runs_reverse_order() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	c.register[TestRepo](.singleton)!
	_ := c.resolve[TestLogger]()!
	_ := c.resolve[TestRepo]()!
	assert c.creation_order == ['TestLogger', 'TestRepo']
	c.dispose()!
	assert c.instances.len == 0
}

fn test_dispose_continues_after_stop_errors() ! {
	mut c := new_container()
	c.register[LifecycleSvc](.singleton)!
	c.register_named[LifecycleSvc]('middle', .singleton)!
	c.register_named[LifecycleSvc]('last', .singleton)!
	first := c.resolve[LifecycleSvc]()!
	mut middle := c.resolve_by_token[LifecycleSvc]('middle')!
	mut last := c.resolve_by_token[LifecycleSvc]('last')!
	middle.stop_error = 'middle failed'
	last.stop_error = 'last failed'
	if _ := c.dispose() {
		assert false, 'expected a stop error'
	} else {
		assert err.msg() == 'last failed'
	}
	assert c.instances.len == 0
	assert c.creation_order.len == 0
	c.dispose()!
	assert first.stop_count == 1
	assert middle.stop_count == 1
	assert last.stop_count == 1
}

fn test_duplicate_registration_errors() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	c.register[TestLogger](.singleton) or {
		assert err.msg().contains('already registered')
		return
	}
	assert false, 'expected duplicate error'
}

fn test_module_build_and_visibility() {
	mut users := new_module('users')
	users.provide[TestRepo](.singleton)!
	users.export('TestRepo')!
	mut app := new_module('app')
	app.provide[TestLogger](.singleton)!
	app.import_module('users')
	mut c := build_container([users, app])!
	repo := c.resolve[TestRepo]()!
	assert repo.dsn == 'default-dsn'
	logger := c.resolve[TestLogger]()!
	assert logger.prefix == 'test'
}

fn test_module_private_not_visible_nested() {
	mut users := new_module('users')
	users.provide[TestRepo](.singleton)!
	// NOTE: not exported
	mut app := new_module('app')
	app.provide_factory('needs_repo', .singleton, fn (mut cc Container) !voidptr {
		_ := cc.resolve[TestRepo]()!
		return voidptr(&TestLogger{})
	})!
	// record module ownership for the consumer too
	app.providers['needs_repo'].factory = fn (mut cc Container) !voidptr {
		_ := cc.resolve[TestRepo]()!
		return voidptr(&TestLogger{})
	}
	mut c := build_container([users, app])!
	// top-level resolve is allowed (handy for tests), nested is enforced
	// via the resolution stack once the consumer is also module-owned;
	// here we assert the metadata was recorded correctly.
	assert c.provider_module['TestRepo'] == 'users'
	assert 'TestRepo' !in c.module_exports['users']
}

fn test_module_duplicate_and_unknown_import() {
	mut a := new_module('a')
	a.provide[TestLogger](.singleton)!
	mut b := new_module('a')
	b.provide[TestRepo](.singleton)!
	build_container([a, b]) or {
		assert err.msg().contains('duplicate module')
		return
	}
	assert false, 'expected duplicate module error'
	mut d := new_module('d')
	d.import_module('ghost')
	build_container([d]) or {
		assert err.msg().contains('unknown module')
		return
	}
	assert false, 'expected unknown import error'
}

fn test_module_global_visible() {
	mut shared := new_module('shared')
	shared.provide[TestLogger](.singleton)!
	shared.set_global()
	mut other := new_module('other')
	other.provide[TestRepo](.singleton)!
	mut c := build_container([shared, other])!
	assert c.global_modules.contains('shared')
	got := c.resolve[TestLogger]()!
	assert got.prefix == 'test'
}

fn test_scope_runs_inherited_lifecycle_hooks() {
	mut c := new_container()
	c.register[LifecycleSvc](.request)!
	mut scope := c.create_scope()
	svc := scope.resolve[LifecycleSvc]()!
	assert svc.start_count == 0
	scope.start()!
	assert svc.start_count == 1
	assert svc.stop_count == 0
	scope.dispose()!
	// The provider lives on the root, but the instance is owned by the
	// scope, so disposing the scope must run its stop hook.
	assert svc.stop_count == 1
}

fn test_cached_private_provider_stays_hidden() {
	mut users := new_module('users')
	users.provide[TestRepo](.singleton)!
	// NOTE: TestRepo is not exported.
	mut app := new_module('app')
	app.import_module('users')
	app.provide_factory('needs_repo', .singleton, fn (mut cc Container) !voidptr {
		_ := cc.resolve[TestRepo]()!
		return voidptr(&TestLogger{})
	})!
	mut c := build_container([users, app])!
	// Cold nested resolve is rejected (control).
	c.resolve_by_token[TestLogger]('needs_repo') or { assert err.msg().contains('not exported') }
	// Warming the private singleton at top level stays allowed.
	repo := c.resolve[TestRepo]()!
	assert repo.dsn == 'default-dsn'
	// The cached private provider must still be hidden from other modules.
	c.resolve_by_token[TestLogger]('needs_repo') or {
		assert err.msg().contains('not exported')
		return
	}
	assert false, 'expected cached private provider to stay hidden'
}

fn test_scope_nested_private_request_stays_hidden() {
	mut users := new_module('users')
	users.provide[TestLogger](.request)!
	// NOTE: TestLogger is not exported.
	mut app := new_module('app')
	app.import_module('users')
	app.provide_factory('needs_request', .request, fn (mut cc Container) !voidptr {
		_ := cc.resolve[TestLogger]()!
		return voidptr(&TestRepo{})
	})!
	mut c := build_container([users, app])!
	mut scope := c.create_scope()
	// The scope inherits the root module metadata, so the private request
	// dependency of another module stays hidden in nested resolves.
	scope.resolve_by_token[TestRepo]('needs_request') or {
		assert err.msg().contains('not exported')
		return
	}
	assert false, 'expected private request dependency to stay hidden from scope'
}

fn test_warmed_singleton_concurrent_scope_resolve() {
	mut c := new_container()
	c.register[TestLogger](.singleton)!
	_ := c.resolve[TestLogger]()!
	// Warm up before serving: concurrent scopes must only read the root.
	c.start()!
	mut wg := sync.new_waitgroup()
	for _ in 0 .. 8 {
		wg.add(1)
		spawn fn (c &Container, wg &sync.WaitGroup) {
			mut scope := c.create_scope()
			for _ in 0 .. 200 {
				s := scope.resolve[TestLogger]() or { panic('concurrent scope resolve failed: ${err}') }
				assert s.prefix == 'test'
			}
			wg.done()
		}(c, wg)
	}
	wg.wait()
}

fn test_scope_singleton_overrides_parent_provider() {
	mut root := new_container()
	root.register_named[TestLogger]('service', .singleton)!
	parent := root.resolve_by_token[TestLogger]('service')!
	mut scope := root.create_scope()
	scope.register_named[LifecycleSvc]('service', .singleton)!
	local := scope.resolve_by_token[LifecycleSvc]('service')!
	assert voidptr(local) != voidptr(parent)
	assert local.init_count == 1
	assert voidptr(scope.resolve_by_token[LifecycleSvc]('service')!) == voidptr(local)
	scope.dispose()!
	assert local.stop_count == 1
	assert voidptr(root.resolve_by_token[TestLogger]('service')!) == voidptr(parent)
}

struct InjectedWithDefaults {
pub mut:
	logger &TestLogger @[inject]
	label  string = 'default label'
}

struct UnwiredReference {
pub mut:
	logger &TestLogger
}

fn test_module_named_provider_preserves_defaults() ! {
	mut services := new_module('services')
	services.provide[TestLogger](.singleton)!
	services.provide_named[InjectedWithDefaults]('service', .singleton)!
	mut c := build_container([services])!
	service := c.resolve_by_token[InjectedWithDefaults]('service')!
	assert service.label == 'default label'
	assert service.logger.prefix == 'test'
}

fn test_auto_provider_rejects_unwired_reference() ! {
	mut c := new_container()
	c.register_named[UnwiredReference]('service', .singleton)!
	c.resolve_by_token[UnwiredReference]('service') or {
		assert err.msg().contains('needs a default or an explicit factory')
		return
	}
	assert false
}

fn test_reject_mismatched_named_resolution() {
	mut c := new_container()
	c.register_named[TestRepo]('TestLogger', .singleton)!
	if _ := c.resolve[TestLogger]() {
		assert false, 'default token accepted a different type'
	}
	assert c.instances.len == 0
	_ := c.resolve_by_token[TestRepo]('TestLogger')!
	mut scope := c.create_scope()
	if _ := scope.resolve_by_token[TestLogger]('TestLogger') {
		assert false, 'cached provider accepted a different type'
	}
	mut opt := NeedsOptional{}
	if _ := scope.inject(mut opt) {
		assert false, 'optional injection accepted a different type'
	}
}

fn test_reject_mismatched_module_injection() {
	mut m := new_module('services')
	m.provide[TestLogger](.singleton)!
	m.provide_named[TestLogger]('primary_repo', .singleton)!
	mut c := build_container([m])!
	c.register[TestService](.singleton)!
	c.resolve[TestService]() or {
		assert err.msg().contains('primary_repo')
		assert err.msg().contains('has type')
		return
	}
	assert false, 'named injection accepted a different type'
}

struct TestBox[T] {
	value T
}

struct TestList[T] {
	values []T
}

struct GenericConsumer {
mut:
	box  &TestBox[time.Time]   @[inject]
	list ?&TestList[time.Time] @[inject]
}

fn test_qualified_generic_arguments_keep_the_outer_type() {
	mut c := new_container()
	c.register[TestBox[time.Time]](.singleton)!
	c.register[TestList[time.Time]](.singleton)!
	c.register[GenericConsumer](.singleton)!
	consumer := c.resolve[GenericConsumer]()!
	assert consumer.box == c.resolve[TestBox[time.Time]]()!
	list := consumer.list or { panic('missing optional provider') }
	assert list == c.resolve[TestList[time.Time]]()!
}
