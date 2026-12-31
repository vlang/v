module mcp

import json2 as json
import rand

// create_task calls the `job` tool of `server` as a task and returns its id.
fn create_task(mut server Server) !string {
	caps := '{"extensions":{"${tasks_extension}":{}}}'
	meta := '"_meta":{"${meta_protocol_version_key}":"${protocol_version_2026_07_28}","${meta_client_capabilities_key}":${caps}}'
	line := '{"jsonrpc":"2.0","id":1,"method":"tools/call","params":{"name":"job","arguments":{},${meta}}}'
	dispatch := server.dispatch_message(line, stdio_session_id, .stdio)!
	response := decode_response(dispatch.response)!
	assert response.error.code == 0, response.error.message
	return json.decode[json.Any](response.result)!.as_map()['taskId']!.str()
}

fn is_uuid_v4(id string) bool {
	if id.len != 36 || id[14] != `4` || id[19] !in [`8`, `9`, `a`, `b`] {
		return false
	}
	for i, c in id {
		if i in [8, 13, 18, 23] {
			if c != `-` {
				return false
			}
		} else if !c.is_hex_digit() || c.is_capital() {
			return false
		}
	}
	return true
}

fn test_task_ids_do_not_come_from_the_rand_module() {
	mut server_value := new_server(name: 'ids', version: '1', enable_tasks: true)
	mut server := &server_value
	server.add_tool(Tool{
		name:      'job'
		execution: ToolExecution{
			task_support: 'optional'
		}
	}, fn (ctx Context, _ string) !ToolResult {
		if ctx.can_run_as_task() {
			return ctx.run_as_task()
		}
		return tool_text_result('done')
	})!
	// Replay the stream of the default `rand` generator: an id drawn from it
	// after the same seed would be one of these.
	rand.seed([u32(7), 11])
	mut predicted := map[string]bool{}
	for _ in 0 .. 64 {
		predicted[rand.uuid_v4()] = true
	}
	rand.seed([u32(7), 11])
	mut ids := map[string]bool{}
	for _ in 0 .. 4 {
		id := create_task(mut server)!
		assert is_uuid_v4(id), id
		assert id !in predicted
		assert id !in ids
		ids[id] = true
	}
	assert is_uuid_v4(new_task_id()!)
	server.close()
}

struct TaskIdDraws {
mut:
	ids  []string
	next int
}

fn test_a_new_task_never_replaces_a_stored_one() {
	mut state := ServerState{}
	state.tasks['taken'] = TaskRecord{
		id:             'taken'
		status_message: 'first'
	}
	mut draws := &TaskIdDraws{
		ids: ['taken', 'taken', 'free']
	}
	mut record := TaskRecord{
		status_message: 'second'
	}
	store_new_task(mut state, mut record, fn [mut draws] () !string {
		id := draws.ids[draws.next]
		draws.next++
		return id
	})!
	assert record.id == 'free'
	assert state.tasks['free'].status_message == 'second'
	assert state.tasks['taken'].status_message == 'first'

	mut again := TaskRecord{
		status_message: 'third'
	}
	store_new_task(mut state, mut again, fn () !string {
		return 'taken'
	}) or {
		assert err.msg().contains('task id')
		assert state.tasks['taken'].status_message == 'first'
		assert state.tasks.len == 2
		return
	}
	assert false, 'a run of taken ids must fail'
}
