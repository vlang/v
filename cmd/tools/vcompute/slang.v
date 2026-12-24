module main

import compute
import json2

// SlangReflection mirrors the parts of Slang's version 1.1 reflection JSON that
// the compute metadata reads.

struct SlangReflection {
	version      string
	parameters   []SlangParameter
	entry_points []SlangEntryPoint @[json: 'entryPoints']
}

// SlangParameter is one top-level shader parameter.
struct SlangParameter {
	name    string
	binding SlangBinding
	typ     SlangType @[json: 'type']
}

// SlangBinding is a binding location; `space` is absent on some targets.
struct SlangBinding {
	space int
	index int
}

// SlangType describes the shape and access of a parameter type.
struct SlangType {
	kind        string
	base_shape  string @[json: 'baseShape']
	access      string
	result_type SlangResultType @[json: 'resultType']
}

// SlangResultType describes the element type of a resource.
struct SlangResultType {
	scalar_type string @[json: 'scalarType']
}

// SlangEntryPoint is one reflected entry point.
struct SlangEntryPoint {
	name              string
	stage             string
	thread_group_size []u32 @[json: 'threadGroupSize']
	bindings          []SlangEntryBinding
}

// SlangEntryBinding names one resource the entry point uses.
struct SlangEntryBinding {
	name    string
	binding SlangBinding
}

// parse_slang_reflection maps one Slang reflection document to the entry point
// metadata of a compute program. It reads only fields the document contains:
// resources come from the entry point's bindings, matched by name against the
// top-level parameters, and a binding without a parameter is skipped.
fn parse_slang_reflection(text string) ![]compute.EntryPointInfo {
	reflection := json2.decode[SlangReflection](text, json2.DecoderOptions{})!
	mut entries := []compute.EntryPointInfo{cap: reflection.entry_points.len}
	for entry in reflection.entry_points {
		mut resources := []compute.ResourceInfo{cap: entry.bindings.len}
		for binding in entry.bindings {
			mut matched := false
			mut parameter := SlangParameter{}
			for candidate in reflection.parameters {
				if candidate.name == binding.name {
					parameter = candidate
					matched = true
					break
				}
			}
			if !matched {
				continue
			}
			resources << compute.ResourceInfo{
				name:         parameter.name
				kind:         if parameter.typ.kind == 'samplerState' {
					'samplerState'
				} else {
					parameter.typ.base_shape
				}
				access:       parameter.typ.access
				group_or_set: binding.binding.space
				binding:      binding.binding.index
				element_type: parameter.typ.result_type.scalar_type
				minimum_size: 0
				layout:       ''
			}
		}
		mut stage := entry.stage
		if stage == '' {
			stage = 'compute'
		}
		entries << compute.EntryPointInfo{
			name:                  entry.name
			stage:                 stage
			workgroup_size:        entry.thread_group_size
			resources:             resources
			required_capabilities: []string{}
		}
	}
	return entries
}
