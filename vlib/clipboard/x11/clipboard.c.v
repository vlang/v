// Currently there is only X11 Selections support and no way to handle Wayland
// but since Wayland isn't extremely adopted, we are covering almost all Linux distros.
module x11

import time
import sync

$if freebsd {
	#flag -I/usr/local/include
	#flag -L/usr/local/lib
} $else $if openbsd {
	#flag -I/usr/X11R6/include
	#flag -L/usr/X11R6/lib
}

#flag -lX11

// Include X11 headers BEFORE any type definitions to avoid incomplete type errors
#preinclude <X11/Xlib.h>
#preinclude <X11/Xatom.h>
#preinclude <X11/Xutil.h>

// X11 types are defined by X11 headers
// For V check mode, we need to define C.Display
@[typedef]
pub struct C.Display {
pub mut:
	_ int // opaque - actual definition from X11 headers
}

// Local type aliases for convenience
type Window = u64
type Atom = u64
type Time = u64

// Forward declarations for V type checking (actual types from X11 headers)
@[typedef]
pub struct C.XSelectionEvent {
pub mut:
	type      int
	display   &C.Display = unsafe { nil }
	requestor Window
	selection Atom
	target    Atom
	property  Atom
	time      Time
}

@[typedef]
pub struct C.XSelectionClearEvent {
pub mut:
	window    Window
	selection Atom
}

@[typedef]
pub struct C.XSelectionRequestEvent {
pub mut:
	display   &C.Display = unsafe { nil }
	owner     Window
	requestor Window
	selection Atom
	target    Atom
	property  Atom
	time      Time
}

@[typedef]
pub struct C.XDestroyWindowEvent {
pub mut:
	window Window
}

fn C.XInitThreads() i32

fn C.XCloseDisplay(d &C.Display) int

fn C.XFlush(d &C.Display) int

fn C.XDestroyWindow(d &C.Display, w Window) int

fn C.XSelectInput(d &C.Display, w Window, mask i64) int

fn C.XNextEvent(d &C.Display, e &C.XEvent) int

fn C.XSetSelectionOwner(d &C.Display, a Atom, w Window, time Time) int

fn C.XGetSelectionOwner(d &C.Display, a Atom) Window

fn C.XChangeProperty(d &C.Display, requestor Window, property Atom, typ Atom, format i32, mode i32, data voidptr,
	nelements i32) i32

fn C.XSendEvent(d &C.Display, requestor Window, propagate i32, mask i64, event &C.XEvent) int

fn C.XInternAtom(d &C.Display, typ &char, only_if_exists i32) Atom

fn C.XCreateSimpleWindow(d &C.Display, root Window, x i32, y i32, width u32, height u32, border_width u32,
	border u64, background u64) Window

fn C.XOpenDisplay(name &char) &C.Display

fn C.XConvertSelection(d &C.Display, selection Atom, target Atom, property Atom, requestor Window, time Time) i32

fn C.XSync(d &C.Display, discard i32) i32

fn C.XGetWindowProperty(d &C.Display, w Window, property Atom, offset i64, length i64, delete i32, req_type Atom,
	actual_type_return &Atom, actual_format_return &int, nitems &u64, bytes_after_return &u64, prop_return &&u8) i32

fn C.XDeleteProperty(d &C.Display, w Window, property Atom) i32

fn C.DefaultScreen(display &C.Display) i32

fn C.RootWindow(display &C.Display, screen_number i32) Window

fn C.BlackPixel(display &C.Display, screen_number i32) u32

fn C.WhitePixel(display &C.Display, screen_number i32) u32

fn C.XFree(data voidptr) int

// X11 event type constants
pub const C.DestroyNotify int
pub const C.SelectionClear int
pub const C.SelectionRequest int
pub const C.SelectionNotify int
pub const C.PropertyNotify int // X11 property/selection constants

pub const C.CurrentTime int
pub const C.PropModeReplace int
pub const C.StructureNotifyMask i64
pub const C.PropertyChangeMask i64

fn todo_del() {}

// X11 event types are defined in vlib/x/x11/x11.v
// XEvent union is defined here since it's used by clipboard

@[typedef]
union C.XEvent {
pub mut:
	type              int
	xdestroywindow    C.XDestroyWindowEvent
	xselectionclear   C.XSelectionClearEvent
	xselectionrequest C.XSelectionRequestEvent
	xselection        C.XSelectionEvent
}

const atom_names = ['TARGETS', 'CLIPBOARD', 'PRIMARY', 'SECONDARY', 'TEXT', 'UTF8_STRING', 'text/plain',
	'text/html']
const atom_types = [AtomType.targets, .clipboard, .primary, .secondary, .text, .utf8_string,
	.text_plain, .text_html]

// UNSUPPORTED TYPES: MULTIPLE, INCR, TIMESTAMP, image/bmp, image/jpeg, image/tiff, image/png
// all the atom types we need
// currently we only support text
// in the future, maybe we can extend this
// to support other mime types
enum AtomType {
	xa_atom     = 0 // value 4
	xa_string   = 1 // value 31
	targets     = 2
	clipboard   = 3
	primary     = 4
	secondary   = 5
	text        = 6
	utf8_string = 7
	text_plain  = 8
	text_html   = 9
}

@[heap]
pub struct Clipboard {
mut:
	display   &C.Display = unsafe { nil }
	listener  thread
	selection Atom // the selection atom
	window    Window
	atoms     []Atom
	mutex     &sync.Mutex = sync.new_mutex()
	text      string // text data sent or received
	got_text  bool
	requested Atom
	paste_mu  &sync.Mutex = sync.new_mutex()
	is_owner  bool // to save selection owner state
}

struct Property {
	actual_type   Atom
	actual_format int
	nitems        u64
	data          &u8 = unsafe { nil }
}

// new_clipboard returns a new `Clipboard` instance allocated on the heap.
// The `Clipboard` resources can be released with `free()`
pub fn new_clipboard() &Clipboard {
	return new_x11_clipboard(.clipboard)
}

// new_x11_clipboard initializes a new clipboard of the given selection type.
// Multiple clipboard instance types can be initialized and used separately.
fn new_x11_clipboard(selection AtomType) &Clipboard {
	if selection !in [.clipboard, .primary, .secondary] {
		panic('Wrong AtomType. Must be one of .primary, .secondary or .clipboard.')
	}
	// init x11 thread support
	status := C.XInitThreads()
	if status == 0 {
		println('WARN: this system does not support threads; clipboard will cause the program to lock.')
	}

	display := new_display()

	if display == unsafe { nil } {
		println('ERROR: No X Server running. Clipboard cannot be used.')
		return &Clipboard{
			display: unsafe { nil }
			mutex:   sync.new_mutex()
		}
	}

	mut cb := &Clipboard{
		display: display
		window:  create_xwindow(display)
		atoms:   []Atom{cap: atom_names.len + 2}
		mutex:   sync.new_mutex()
	}
	cb.intern_atoms()
	cb.selection = cb.get_atom(selection)
	// DestroyNotify wakes the listener even when it is blocked in XNextEvent.
	C.XSelectInput(display, cb.window, C.StructureNotifyMask)
	cb.listener = spawn cb.start_listener()
	return cb
}

// check_availability returns `true` if the clipboard is available for use.
pub fn (cb &Clipboard) check_availability() bool {
	return cb.display != unsafe { nil }
}

// free releases the clipboard resources.
pub fn (mut cb Clipboard) free() {
	if isnil(cb.mutex) {
		return
	}
	if cb.check_availability() {
		cb.mutex.lock()
		// Ignore pending conversions once their destination window is gone.
		cb.requested = Atom(0)
		C.XDestroyWindow(cb.display, cb.window)
		C.XFlush(cb.display)
		cb.mutex.unlock()
		cb.listener.wait()
		C.XCloseDisplay(cb.display)
		cb.display = unsafe { nil }
		cb.window = Window(0)
	}
	// Release the autofree copy without freeing borrowed text in manual memory mode.
	cb.text = ''
	cb.mutex.destroy()
	cb.paste_mu.destroy()
	// The listener has stopped and both mutexes belong exclusively to this clipboard.
	unsafe {
		cb.atoms.free()
		free(cb.mutex)
		free(cb.paste_mu)
		cb.mutex = nil
		cb.paste_mu = nil
	}
}

// clear clears the clipboard (sets it to an empty string).
pub fn (mut cb Clipboard) clear() {
	cb.mutex.lock()
	C.XSetSelectionOwner(cb.display, cb.selection, Window(0), Time(C.CurrentTime))
	C.XFlush(cb.display)
	cb.is_owner = false
	cb.text = ''
	cb.mutex.unlock()
}

// has_ownership returns `true` if the `Clipboard` has the content ownership.
pub fn (cb &Clipboard) has_ownership() bool {
	return cb.is_owner
}

fn (cb &Clipboard) take_ownership() {
	C.XSetSelectionOwner(cb.display, cb.selection, cb.window, Time(C.CurrentTime))
	C.XFlush(cb.display)
}

// set_text stores `text` in the system clipboard.
pub fn (mut cb Clipboard) set_text(text string) bool {
	if cb.window == Window(0) {
		return false
	}
	cb.mutex.lock()
	cb.text = text
	cb.is_owner = true
	cb.take_ownership()
	C.XFlush(cb.display)
	cb.mutex.unlock()
	// sleep a little bit
	time.sleep(1 * time.millisecond)
	return cb.is_owner
}

// get_text returns the current selection or an empty string on timeout or conversion failure.
pub fn (mut cb Clipboard) get_text() string {
	cb.paste_mu.lock()
	defer { cb.paste_mu.unlock() }
	cb.mutex.lock()
	if cb.window == Window(0) || cb.is_owner {
		result := if cb.is_owner && cb.window != Window(0) { cb.text } else { '' }
		cb.mutex.unlock()
		return result
	}
	cb.got_text = false
	cb.text = ''
	cb.requested = cb.get_atom(.targets)
	C.XConvertSelection(cb.display, cb.selection, cb.requested, cb.selection, cb.window,
		Time(C.CurrentTime))
	C.XFlush(cb.display)
	cb.mutex.unlock()
	for _ in 0 .. 5 {
		time.sleep(50 * time.millisecond)
		cb.mutex.lock()
		if cb.got_text || cb.requested == Atom(0) {
			result := if cb.got_text { cb.text } else { '' }
			cb.mutex.unlock()
			return result
		}
		cb.mutex.unlock()
	}
	cb.mutex.lock()
	cb.requested = Atom(0)
	cb.mutex.unlock()
	return ''
}

// transmit_selection is crucial to handling all the different data types.
// If we ever support other mimetypes they should be handled here.
fn (mut cb Clipboard) transmit_selection(xse &C.XSelectionEvent) bool {
	unsafe {
		if xse.target == cb.get_atom(.targets) {
			targets := cb.get_supported_targets()
			C.XChangeProperty(xse.display, xse.requestor, xse.property, cb.get_atom(.xa_atom), 32,
				C.PropModeReplace, targets.data, targets.len)
		} else if cb.is_supported_target(xse.target) && cb.is_owner && cb.text != '' {
			cb.mutex.lock()
			C.XChangeProperty(xse.display, xse.requestor, xse.property, xse.target, 8,
				C.PropModeReplace, cb.text.str, cb.text.len)
			cb.mutex.unlock()
		} else {
			return false
		}
	}
	return true
}

fn (mut cb Clipboard) start_listener() {
	event := C.XEvent{}
	for {
		time.sleep(1 * time.millisecond)
		C.XNextEvent(cb.display, &event)
		if unsafe { event.type == 0 } {
			println('error')
			continue
		}
		match unsafe { event.type } {
			C.DestroyNotify {
				if unsafe { event.xdestroywindow.window == cb.window } {
					// we are done
					return
				}
			}
			C.SelectionClear {
				unsafe {
					if event.xselectionclear.window == cb.window
						&& event.xselectionclear.selection == cb.selection {
						cb.mutex.lock()
						cb.is_owner = false
						cb.text = ''
						cb.mutex.unlock()
					}
				}
			}
			C.SelectionRequest {
				unsafe {
					if event.xselectionrequest.selection == cb.selection {
						xsre := &event.xselectionrequest

						xse := C.XSelectionEvent{
							type:      C.SelectionNotify // 31
							display:   xsre.display
							requestor: xsre.requestor
							selection: xsre.selection
							time:      xsre.time
							target:    xsre.target
							property:  xsre.property
						}
						if !cb.transmit_selection(&xse) {
							xse.property = Atom(0)
						}
						C.XSendEvent(cb.display, xse.requestor, 0, 0,
							voidptr(&xse))
						C.XFlush(cb.display)
					}
				}
			}
			C.SelectionNotify {
				// The event type selects this member of the XEvent union.
				cb.receive_selection(unsafe { event.xselection })
			}
			C.PropertyNotify {}
			else {}
		}
	}
}

/*
* Helpers
*/
// intern_atoms initializes all the atoms we need.
fn (mut cb Clipboard) intern_atoms() {
	cb.atoms << Atom(4) // XA_ATOM
	cb.atoms << Atom(31) // XA_STRING
	for i, atom_type in atom_types {
		only_if_exists := if atom_type == .utf8_string { 1 } else { 0 }
		mut atom := C.XInternAtom(cb.display, &char(atom_names[i].str), only_if_exists)
		if atom_type == .utf8_string && atom == Atom(0) {
			atom = cb.get_atom(.xa_string)
		}
		cb.atoms << atom
	}
}

fn (mut cb Clipboard) receive_selection(event C.XSelectionEvent) {
	cb.mutex.lock()
	defer { cb.mutex.unlock() }
	if event.selection != cb.selection || cb.requested == Atom(0) || event.target != cb.requested {
		return
	}
	cb.requested = Atom(0)
	if event.property == Atom(0) || cb.is_owner {
		return
	}
	prop := read_property(cb.display, cb.window, event.property)
	defer {
		if prop.data != 0 { C.XFree(prop.data) }
	}
	C.XDeleteProperty(cb.display, cb.window, event.property)
	if event.target == cb.get_atom(.targets) {
		cb.requested = cb.pick_target(prop)
		if cb.requested != Atom(0) {
			C.XConvertSelection(cb.display, cb.selection, cb.requested, cb.selection, cb.window,
				Time(C.CurrentTime))
			C.XFlush(cb.display)
		}
	} else if prop.data != 0 && prop.actual_format == 8 && cb.is_supported_target(prop.actual_type) {
		// XFree releases the property on return, so copy the bytes into V storage.
		cb.text = unsafe { prop.data.vstring_with_len(int(prop.nitems)).clone() }
		cb.got_text = true
	}
}

fn read_property(d &C.Display, w Window, p Atom) Property {
	actual_type := Atom(0)
	actual_format := 0
	nitems := u64(0)
	bytes_after := u64(0)
	ret := &u8(unsafe { nil })
	mut read_bytes := 1024
	for {
		if ret != 0 {
			C.XFree(ret)
		}
		C.XGetWindowProperty(d, w, p, 0, read_bytes, 0, Atom(0), &actual_type, &actual_format,
			&nitems, &bytes_after, &ret)
		read_bytes *= 2
		if bytes_after == 0 {
			break
		}
	}
	return Property{actual_type, actual_format, nitems, ret}
}

// pick_target finds the best target given a local copy of a property.
fn (cb &Clipboard) pick_target(prop Property) Atom {
	// The list of targets is a list of atoms, so it should have type XA_ATOM
	// but it may have the type TARGETS instead.
	if (prop.actual_type != cb.get_atom(.xa_atom) && prop.actual_type != cb.get_atom(.targets))
		|| prop.actual_format != 32 {
		// This would be really broken. Targets have to be an atom list
		// and applications should support this. Nevertheless, some
		// seem broken (MATLAB 7, for instance), so ask for STRING
		// next instead as the lowest common denominator
		return cb.get_atom(.xa_string)
	} else {
		// Xlib returns a property of format 32 as an array of longs, and an Atom is one.
		atom_list := unsafe { &Atom(voidptr(prop.data)) }

		mut to_be_requested := Atom(0)

		// This is higher than the maximum priority.
		mut priority := int(max_i32)

		for i in 0 .. prop.nitems {
			// See if this data type is allowed and of higher priority (closer to zero)
			// than the present one.

			target := unsafe { atom_list[i] }
			if cb.is_supported_target(target) {
				index := cb.get_target_index(target)
				if priority > index && index >= 0 {
					priority = index
					to_be_requested = target
				}
			}
		}
		return to_be_requested
	}
}

fn (cb &Clipboard) get_atoms(types ...AtomType) []Atom {
	mut atoms := []Atom{}
	for typ in types {
		atoms << cb.atoms[typ]
	}
	return atoms
}

fn (cb &Clipboard) get_atom(typ AtomType) Atom {
	return cb.atoms[typ]
}

fn (cb &Clipboard) is_supported_target(target Atom) bool {
	return cb.get_target_index(target) >= 0
}

fn (cb &Clipboard) get_target_index(target Atom) int {
	for i, atom in cb.get_supported_targets() {
		if atom == target {
			return i
		}
	}
	return -1
}

fn (cb &Clipboard) get_supported_targets() []Atom {
	return cb.get_atoms(AtomType.utf8_string, .xa_string, .text, .text_plain, .text_html)
}

fn create_xwindow(display &C.Display) Window {
	n := C.DefaultScreen(display)
	return C.XCreateSimpleWindow(display, C.RootWindow(display, n), 0, 0, 1, 1, 0, C.BlackPixel(display,
		n), C.WhitePixel(display, n))
}

fn new_display() &C.Display {
	return C.XOpenDisplay(unsafe { nil })
}

// new_primary returns a new X11 `PRIMARY` type `Clipboard` instance allocated on the heap.
// Please note: new_primary only works on X11 based systems.
pub fn new_primary() &Clipboard {
	return new_x11_clipboard(.primary)
}
