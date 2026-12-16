module lwm2m

// ObjectTree is the set of objects a client exposes, addressed by LwM2M paths
// like `/3/0/0`.
//
// It also keeps the EXECUTE handlers of executable resources: the object model
// only declares data, so the action of an executable resource is registered
// separately with on_execute.
//
// ObjectTree is not synchronized: a Client serializes access to the tree it
// serves, but a bare tree used from several threads needs external locking.
pub struct ObjectTree {
pub mut:
	objects []Object
mut:
	executables map[string]ExecuteHandler
}

// parse_path splits a path into object, instance and resource ids. `/` is the
// root and has no ids; every other path must start with `/` and have at most
// three numeric segments.
fn parse_path(path string) ![]u16 {
	if path == '/' {
		return []u16{}
	}
	if !path.starts_with('/') {
		return err_bad_path
	}
	mut ids := []u16{}
	for part in path[1..].split('/') {
		if part == '' || part.len > 5 {
			return err_bad_path
		}
		mut value := 0
		for ch in part {
			if ch < `0` || ch > `9` {
				return err_bad_path
			}
			value = value * 10 + int(ch - `0`)
		}
		if value > 0xffff {
			return err_bad_path
		}
		ids << u16(value)
	}
	return ids
}

// find_object returns the object with the given id.
fn (t &ObjectTree) find_object(id u16) !Object {
	for object in t.objects {
		if object.id == id {
			return object
		}
	}
	return err_object_not_found
}

// find_instance returns one instance of an object.
fn (t &ObjectTree) find_instance(object_id u16, instance_id u16) !Instance {
	object := t.find_object(object_id)!
	for instance in object.instances {
		if instance.id == instance_id {
			return instance
		}
	}
	return err_instance_not_found
}

// find_resource returns one resource of an object instance.
fn (t &ObjectTree) find_resource(object_id u16, instance_id u16, resource_id u16) !Resource {
	instance := t.find_instance(object_id, instance_id)!
	for resource in instance.resources {
		if resource.id == resource_id {
			return resource
		}
	}
	return err_resource_not_found
}

// find returns the value at a resource path such as `/3/0/0`.
pub fn (t &ObjectTree) find(path string) !ResourceValue {
	ids := parse_path(path)!
	if ids.len != 3 {
		return err_bad_path
	}
	return t.find_resource(ids[0], ids[1], ids[2])!.value
}

// has reports whether a path names an existing object, instance or resource.
pub fn (t &ObjectTree) has(path string) bool {
	ids := parse_path(path) or { return false }
	match ids.len {
		1 {
			t.find_object(ids[0]) or { return false }
			return true
		}
		2 {
			t.find_instance(ids[0], ids[1]) or { return false }
			return true
		}
		3 {
			t.find_resource(ids[0], ids[1], ids[2]) or { return false }
			return true
		}
		else { return false }
	}
}

// set replaces the value at a resource path such as `/3/0/0`. The resource must
// exist and the new value must have its type.
pub fn (mut t ObjectTree) set(path string, value ResourceValue) ! {
	ids := parse_path(path)!
	if ids.len != 3 {
		return err_bad_path
	}
	mut object_index := -1
	for i, object in t.objects {
		if object.id == ids[0] {
			object_index = i
			break
		}
	}
	if object_index < 0 {
		return err_object_not_found
	}
	mut instance_index := -1
	for i, instance in t.objects[object_index].instances {
		if instance.id == ids[1] {
			instance_index = i
			break
		}
	}
	if instance_index < 0 {
		return err_instance_not_found
	}
	old_instance := t.objects[object_index].instances[instance_index]
	mut resource_index := -1
	for i, resource in old_instance.resources {
		if resource.id == ids[2] {
			resource_index = i
			break
		}
	}
	if resource_index < 0 {
		return err_resource_not_found
	}
	old := old_instance.resources[resource_index]
	if value_type_name(old.value) != value_type_name(value) {
		return err_type_mismatch
	}
	mut resources := old_instance.resources.clone()
	resources[resource_index] = Resource{
		id:    ids[2]
		value: value
	}
	mut instances := t.objects[object_index].instances.clone()
	instances[instance_index] = Instance{
		id:        old_instance.id
		resources: resources
	}
	mut objects := t.objects.clone()
	objects[object_index] = Object{
		id:        t.objects[object_index].id
		instances: instances
	}
	t.objects = objects
}

// on_execute registers the handler run by EXECUTE on an existing resource.
pub fn (mut t ObjectTree) on_execute(path string, handler ExecuteHandler) ! {
	ids := parse_path(path)!
	if ids.len != 3 {
		return err_bad_path
	}
	t.find_resource(ids[0], ids[1], ids[2])!
	if t.executables.len == 0 {
		t.executables = map[string]ExecuteHandler{}
	}
	t.executables[path] = handler
}

// noop_execute is the handler returned when a resource has none.
fn noop_execute(_args []u8) ! {}

// executable returns the EXECUTE handler of a resource and whether it has
// one. The pair is returned instead of an option because option values of
// function types are not reliable in this compiler.
pub fn (t &ObjectTree) executable(path string) (ExecuteHandler, bool) {
	if path in t.executables {
		return t.executables[path], true
	}
	return noop_execute, false
}

// resource_tlv encodes one resource as a TLV entry: a Multiple Resource entry
// for a multiple resource, a Resource with Value entry otherwise.
fn resource_tlv(resource Resource) !TlvEntry {
	value := resource.value
	match value {
		MultiResource {
			mut children := []TlvEntry{}
			for instance in value.instances {
				children << TlvEntry{
					typ:   .resource_instance
					id:    instance.id
					value: value_to_bytes(instance.value)!
				}
			}
			return TlvEntry{
				typ:      .multiple_resource
				id:       resource.id
				children: children
			}
		}
		else {
			return TlvEntry{
				typ:   .resource_with_value
				id:    resource.id
				value: value_to_bytes(value)!
			}
		}
	}
}

// instance_tlv encodes an object instance, with its resources as children.
fn instance_tlv(instance Instance) !TlvEntry {
	mut children := []TlvEntry{}
	for resource in instance.resources {
		children << resource_tlv(resource)!
	}
	return TlvEntry{
		typ:      .object_instance
		id:       instance.id
		children: children
	}
}

// to_tlv encodes the object, instance or resource at path as a TLV payload.
pub fn (t &ObjectTree) to_tlv(path string) ![]u8 {
	ids := parse_path(path)!
	match ids.len {
		1 {
			object := t.find_object(ids[0])!
			mut entries := []TlvEntry{}
			for instance in object.instances {
				entries << instance_tlv(instance)!
			}
			return encode_tlv(entries)
		}
		2 {
			instance := t.find_instance(ids[0], ids[1])!
			mut entries := []TlvEntry{}
			for resource in instance.resources {
				entries << resource_tlv(resource)!
			}
			return encode_tlv(entries)
		}
		3 {
			resource := t.find_resource(ids[0], ids[1], ids[2])!
			entry := resource_tlv(resource)!
			return encode_tlv([entry])
		}
		else { return err_bad_path }
	}
}

// apply_resource_tlv writes one decoded resource entry into an instance. The
// existing resource value tells how to decode the bytes, since TLV has no type
// information; resource instances of a multiple resource keep the type of the
// instance with the same id, or of the first instance for a new id.
fn apply_resource_tlv(mut t ObjectTree, object_id u16, instance_id u16, entry TlvEntry) ! {
	path := '/${object_id}/${instance_id}/${entry.id}'
	existing := t.find(path)!
	match entry.typ {
		.resource_with_value {
			value := value_from_bytes(entry.value, existing)!
			t.set(path, value)!
		}
		.multiple_resource {
			mut fallback := ResourceValue([]u8{})
			if existing is MultiResource {
				if existing.instances.len > 0 {
					fallback = existing.instances[0].value
				}
			}
			mut instances := []ResourceInstance{}
			for child in entry.children {
				if child.typ != .resource_instance {
					return err_tlv_type
				}
				mut hint := fallback
				if existing is MultiResource {
					for instance in existing.instances {
						if instance.id == child.id {
							hint = instance.value
						}
					}
				}
				instances << ResourceInstance{
					id:    child.id
					value: value_from_bytes(child.value, hint)!
				}
			}
			t.set(path, MultiResource{ instances: instances })!
		}
		else { return err_tlv_type }
	}
}

// apply_tlv decodes a TLV payload and writes it into the object, instance or
// resource at path. A resource entry must match the resource ID in the path.
// Only existing objects, instances and resources are
// written; creating instances from a server payload is not supported, because
// the type of a new resource cannot be recovered from TLV bytes.
// If any entry is invalid, the entire tree remains unchanged.
pub fn (mut t ObjectTree) apply_tlv(path string, data []u8) ! {
	ids := parse_path(path)!
	entries := decode_tlv(data)!
	// set replaces the arrays along the changed path. Stage those replacements
	// separately so a later error cannot expose a partial write.
	mut staged := ObjectTree{
		objects: t.objects
	}
	match ids.len {
		1 {
			t.find_object(ids[0])!
			for entry in entries {
				if entry.typ != .object_instance {
					return err_tlv_type
				}
				t.find_instance(ids[0], entry.id)!
				for child in entry.children {
					apply_resource_tlv(mut staged, ids[0], entry.id, child)!
				}
			}
		}
		2 {
			t.find_instance(ids[0], ids[1])!
			for entry in entries {
				apply_resource_tlv(mut staged, ids[0], ids[1], entry)!
			}
		}
		3 {
			t.find_resource(ids[0], ids[1], ids[2])!
			if entries.len != 1 || entries[0].id != ids[2] {
				return err_tlv_type
			}
			apply_resource_tlv(mut staged, ids[0], ids[1], entries[0])!
		}
		else { return err_bad_path }
	}
	t.objects = staged.objects
}
