module eventbus

// EventHandlerFn is a callback invoked synchronously on the publishing thread.
// receiver and args are opaque voidptr values: the caller must ensure their
// concrete types, alignment, and lifetimes match what the handler expects.
// Handlers must not block indefinitely, because publish has no timeout.
pub type EventHandlerFn = fn (receiver voidptr, args voidptr, sender voidptr)

pub struct Publisher[T] {
mut:
	registry &Registry[T] = unsafe { nil }
}

pub struct Subscriber[T] {
mut:
	registry &Registry[T] = unsafe { nil }
}

pub struct Registry[T] {
mut:
	events []EventHandler[T]
}

// EventHandler stores one subscription. handler and receiver may be nil;
// when receiver is non-nil it is passed back to handler as a voidptr whose
// lifetime the caller must guarantee.
pub struct EventHandler[T] {
	name     T
	handler  EventHandlerFn = unsafe { nil }
	receiver voidptr        = unsafe { nil }
	once     bool
}

// EventBus binds a publisher and subscriber to one shared Registry.
// It contains no locks: publish, clear_all, and subscription changes are
// non-blocking with respect to locks and channels, but are not thread-safe
// and must be serialized by the caller when used from multiple threads.
pub struct EventBus[T] {
pub mut:
	registry   &Registry[T]   = unsafe { nil }
	publisher  &Publisher[T]  = unsafe { nil }
	subscriber &Subscriber[T] = unsafe { nil }
}

// EventBus.new[T] creates a new eventbus with event type T. It waits on no
// locks or channels and performs no IO.
pub fn EventBus.new[T]() &EventBus[T] {
	registry := &Registry[T]{
		events: []
	}
	return &EventBus[T]{registry, &Publisher[T]{registry}, &Subscriber[T]{registry}}
}

// new[T] creates a new eventbus with event type T. It waits on no locks or
// channels and performs no IO.
pub fn new[T]() &EventBus[T] {
	return EventBus.new[T]()
}

// publish publishes an event with provided Params & name. It blocks until all
// matching handlers have returned; there is no timeout because handler
// execution is caller-supplied. It does not acquire locks or wait on channels,
// but is not thread-safe with other Registry operations.
pub fn (eb &EventBus[T]) publish(name T, sender voidptr, args voidptr) {
	mut publisher := eb.publisher
	publisher.publish(name, sender, args)
}

// clear_all clears all subscribers. It does not block on locks or channels,
// but is not thread-safe with concurrent publish or subscription changes.
pub fn (eb &EventBus[T]) clear_all() {
	mut publisher := eb.publisher
	publisher.clear_all()
}

// has_subscriber checks if a subscriber to an event exists. It does not block
// on locks or channels, but is not thread-safe with concurrent mutations.
pub fn (eb &EventBus[T]) has_subscriber(name T) bool {
	return eb.registry.check_subscriber(name)
}

// publish publishes an event with provided Params & name, blocking until the
// callbacks finish; see EventBus.publish for the blocking contract.
fn (mut pb Publisher[T]) publish(name T, sender voidptr, args voidptr) {
	mut handled_receivers := map[voidptr]bool{}
	mut found_onces := 0
	for event in pb.registry.events {
		if event.name == name {
			if event.once {
				found_onces++
			}
			if handled_receivers[event.receiver] {
				continue
			}
			event.handler(event.receiver, args, sender)
			handled_receivers[event.receiver] = true
		}
	}
	if found_onces > 0 {
		pb.registry.events = pb.registry.events.filter(!(it.name == name && it.once))
	}
}

// clear_all clears all subscribers.
fn (mut p Publisher[T]) clear_all() {
	p.registry.events.clear()
}

// subscribe subscribes to an event `name`. It does not block on locks or
// channels, but is not thread-safe with concurrent publish or subscription
// changes.
pub fn (mut s Subscriber[T]) subscribe(name T, handler EventHandlerFn) {
	s.registry.events << EventHandler[T]{
		name:    name
		handler: handler
	}
}

// subscribe_method subscribes to an event `name` and also sets the `receiver`
// as a parameter. It does not block on locks or channels, but is not
// thread-safe with concurrent Registry operations.
pub fn (mut s Subscriber[T]) subscribe_method(name T, handler EventHandlerFn, receiver voidptr) {
	s.registry.events << EventHandler[T]{
		name:     name
		handler:  handler
		receiver: receiver
	}
}

// unsubscribe_method unsubscribes a receiver for only one method. It does not
// block on locks or channels, but is not thread-safe with concurrent Registry
// operations.
pub fn (mut s Subscriber[T]) unsubscribe_method(name T, receiver voidptr) {
	s.registry.events = s.registry.events.filter(!(it.name == name && it.receiver == receiver))
}

// unsubscribe_receiver unsubscribes a receiver from all events. It does not
// block on locks or channels, but is not thread-safe with concurrent Registry
// operations.
pub fn (mut s Subscriber[T]) unsubscribe_receiver(receiver voidptr) {
	s.registry.events = s.registry.events.filter(it.receiver != receiver)
}

// subscribe_once subscribes only once to an event `name`. It does not block on
// locks or channels, but is not thread-safe with concurrent Registry
// operations.
pub fn (mut s Subscriber[T]) subscribe_once(name T, handler EventHandlerFn) {
	s.registry.events << EventHandler[T]{
		name:    name
		handler: handler
		once:    true
	}
}

// is_subscribed checks if we are subscribed to an event `name`. It does not
// block on locks or channels, but is not thread-safe with concurrent mutations.
pub fn (s &Subscriber[T]) is_subscribed(name T) bool {
	return s.registry.check_subscriber(name)
}

// is_subscribed_method checks whether a receiver was already subscribed for
// any events. It does not block on locks or channels, but is not thread-safe
// with concurrent mutations.
pub fn (s &Subscriber[T]) is_subscribed_method(name T, receiver voidptr) bool {
	return s.registry.events.any(it.name == name && it.receiver == receiver)
}

// unsubscribe unsubscribes from an event `name`. It does not block on locks or
// channels, but is not thread-safe with concurrent Registry operations.
pub fn (mut s Subscriber[T]) unsubscribe(name T, handler EventHandlerFn) {
	// v := voidptr(handler)
	s.registry.events = s.registry.events.filter(!(it.name == name && it.handler == handler))
}

// Registry Methods
fn (r &Registry[T]) check_subscriber(name T) bool {
	return r.events.any(it.name == name)
}
