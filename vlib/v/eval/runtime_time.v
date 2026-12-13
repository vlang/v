module eval

import runtime
import time
import v.flat

struct RuntimeTimeMethod {
	found  bool
	result MethodCallResult
}

fn (mut e Eval) maybe_call_runtime_time_builtin(module_name string, fn_name string, args []Value) !MaybeValue {
	if module_name !in ['time', 'runtime'] { return MaybeValue{} }
	if e.comptime_mode {
		return error('vmeta: host operation `${module_name}.${fn_name}` is not available at compile time')
	}
	if module_name == 'runtime' {
		match fn_name {
			'nr_cpus' { return runtime_os_value(Value(i64(runtime.nr_cpus()))) }
			'nr_jobs' { return runtime_os_value(Value(i64(runtime.nr_jobs()))) }
			'is_32bit' { return runtime_os_value(Value(runtime.is_32bit())) }
			'is_64bit' { return runtime_os_value(Value(runtime.is_64bit())) }
			'is_little_endian' { return runtime_os_value(Value(runtime.is_little_endian())) }
			'is_big_endian' { return runtime_os_value(Value(runtime.is_big_endian())) }
			'used_memory' {
				amount := runtime.used_memory() or { return signed_parser_error(err, false) }
				return runtime_os_success(e.adapt_value_to_type_name(Value(i64(amount)), flat.source_type_u64))
			}
			'total_memory', 'free_memory' {
				amount := if fn_name == 'total_memory' {
					runtime.total_memory() or { return signed_parser_error(err, false) }
				} else {
					runtime.free_memory() or { return signed_parser_error(err, false) }
				}
				return runtime_os_success(e.adapt_value_to_type_name(Value(i64(amount)), flat.source_type_uint))
			}
			else { return MaybeValue{} }
		}
	}
	match fn_name {
		'sys_mono_now' {
			return runtime_os_value(e.adapt_value_to_type_name(Value(i64(time.sys_mono_now())), flat.source_type_u64))
		}
		'now' { return runtime_os_value(e.runtime_time_value(time.now())) }
		'utc' { return runtime_os_value(e.runtime_time_value(time.utc())) }
		'unix_now' {
			return runtime_os_value(e.adapt_value_to_type_name(Value(time.unix_now()), flat.source_type_i64))
		}
		'ticks' {
			return runtime_os_value(e.adapt_value_to_type_name(Value(time.ticks()), flat.source_type_i64))
		}
		'offset' { return runtime_os_value(Value(i64(time.offset()))) }
		'unix', 'unix_milli', 'unix_micro', 'unix_nano', 'unix_nanosecond', 'unix_microsecond' {
			if args.len == 0 { return error('v.eval: time.${fn_name} expects a timestamp') }
			epoch := e.value_as_int(args[0])!
			value := match fn_name {
				'unix' { time.unix(epoch) }
				'unix_milli' { time.unix_milli(epoch) }
				'unix_micro' { time.unix_micro(epoch) }
				'unix_nano' { time.unix_nano(epoch) }
				else {
					if args.len != 2 {
						return error('v.eval: time.${fn_name} expects a fractional timestamp')
					}
					fraction := int(e.value_as_int(args[1])!)
					if fn_name == 'unix_nanosecond' {
						time.unix_nanosecond(epoch, fraction)
					} else {
						time.unix_microsecond(epoch, fraction)
					}
				}
			}
			return runtime_os_value(e.runtime_time_value(value))
		}
		'since', 'until' {
			if args.len != 1 { return error('v.eval: time.${fn_name} expects a time') }
			value := e.runtime_time_from_value(args[0])!
			elapsed := if fn_name == 'since' { time.since(value) } else { time.until(value) }
			return runtime_os_value(runtime_duration_value(elapsed))
		}
		'sleep' {
			if args.len != 1 { return error('v.eval: time.sleep expects a duration') }
			time.sleep(time.Duration(e.value_as_int(args[0])!))
			return runtime_os_value(void_value())
		}
		'new_stopwatch' {
			mut auto_start := true
			if args.len > 0 {
				if args[0] !is StructValue {
					return error('v.eval: time.new_stopwatch expects StopWatchOptions')
				}
				options := args[0] as StructValue
				auto_start = e.value_as_bool(options.fields['auto_start'] or { Value(true) })!
			}
			return runtime_os_value(Value(StructValue{
				type_name: flat.source_type_id('time.StopWatch')
				fields:    {
					'elapsed': e.adapt_value_to_type_name(Value(i64(0)), flat.source_type_u64)
					'started': Value(auto_start)
					'start':   e.adapt_value_to_type_name(Value(if auto_start {
						i64(time.sys_mono_now())
					} else {
						i64(0)
					}), flat.source_type_u64)
					'end':     e.adapt_value_to_type_name(Value(i64(0)), flat.source_type_u64)
				}
			}))
		}
		else { return MaybeValue{} }
	}
}

fn runtime_time_constant(name string) MaybeValue {
	value := match name {
		'nanosecond' { time.nanosecond }
		'microsecond' { time.microsecond }
		'millisecond' { time.millisecond }
		'second' { time.second }
		'minute' { time.minute }
		'hour' { time.hour }
		'infinite' { time.infinite }
		else { return MaybeValue{} }
	}
	return runtime_os_value(runtime_duration_value(value))
}

fn runtime_duration_value(duration time.Duration) Value {
	return EnumValue{ type_name: flat.source_type_id('time.Duration'), value: i64(duration) }
}

fn (e &Eval) maybe_call_runtime_time_method(receiver Value, receiver_type u32, method_name string, args []Value) !RuntimeTimeMethod {
	actual_type := e.runtime_type_id(receiver)
	is_duration := receiver_type == flat.source_type_id('time.Duration') || actual_type == flat.source_type_id('time.Duration')
	if is_duration && method_name in ['nanoseconds', 'microseconds', 'milliseconds', 'seconds',
		'minutes', 'hours', 'days', 'str'] {
		if e.comptime_mode { return RuntimeTimeMethod{} }
		duration := time.Duration(e.value_as_int(receiver)!)
		value := match method_name {
			'nanoseconds' {
				e.adapt_value_to_type_name(Value(duration.nanoseconds()), flat.source_type_i64)
			}
			'microseconds' {
				e.adapt_value_to_type_name(Value(duration.microseconds()), flat.source_type_i64)
			}
			'milliseconds' {
				e.adapt_value_to_type_name(Value(duration.milliseconds()), flat.source_type_i64)
			}
			'seconds' { Value(duration.seconds()) }
			'minutes' { Value(duration.minutes()) }
			'hours' { Value(duration.hours()) }
			'days' { Value(duration.days()) }
			else { Value(duration.str()) }
		}
		return RuntimeTimeMethod{ found: true, result: MethodCallResult{ value: value, receiver: receiver } }
	}
	if receiver !is StructValue { return RuntimeTimeMethod{} }
	if receiver.type_name == flat.source_type_id('time.StopWatch') {
		if method_name !in ['start', 'restart', 'stop', 'pause', 'elapsed'] {
			return RuntimeTimeMethod{}
		}
		if e.comptime_mode {
			return error('vmeta: host operation `time.StopWatch.${method_name}` is not available at compile time')
		}
		mut fields := receiver.fields.clone()
		started := e.value_as_bool(fields['started'] or { Value(false) })!
		start := u64(e.value_as_int(fields['start'] or { Value(i64(0)) })!)
		end := u64(e.value_as_int(fields['end'] or { Value(i64(0)) })!)
		elapsed := u64(e.value_as_int(fields['elapsed'] or { Value(i64(0)) })!)
		match method_name {
			'elapsed' {
				total := if started {
					(if end == 0 { time.sys_mono_now() } else { end }) - start + elapsed
				} else {
					elapsed
				}
				return RuntimeTimeMethod{
					found:  true
					result: MethodCallResult{
						value:    runtime_duration_value(time.Duration(i64(total)))
						receiver: receiver
					}
				}
			}
			'start', 'restart' {
				fields['start'] = e.adapt_value_to_type_name(Value(i64(time.sys_mono_now())), flat.source_type_u64)
				fields['end'] = e.adapt_value_to_type_name(Value(i64(0)), flat.source_type_u64)
				fields['started'] = Value(true)
				if method_name == 'restart' {
					fields['elapsed'] = e.adapt_value_to_type_name(Value(i64(0)), flat.source_type_u64)
				}
			}
			'stop' {
				fields['end'] = e.adapt_value_to_type_name(Value(i64(time.sys_mono_now())), flat.source_type_u64)
			}
			'pause' {
				if started {
					additional := (if end == 0 { time.sys_mono_now() } else { end }) - start
					fields['elapsed'] = e.adapt_value_to_type_name(Value(i64(elapsed + additional)), flat.source_type_u64)
				}
				fields['start'] = e.adapt_value_to_type_name(Value(i64(0)), flat.source_type_u64)
				fields['started'] = Value(false)
			}
			else {}
		}
		return RuntimeTimeMethod{
			found:  true
			result: MethodCallResult{
				value:            void_value()
				receiver_changed: true
				receiver:         StructValue{ ...receiver, fields: fields }
			}
		}
	}
	if receiver.type_name != flat.source_type_id('time.Time') || method_name !in [
		'unix',
		'local_unix',
		'unix_milli',
		'unix_micro',
		'unix_nano',
		'add',
		'add_seconds',
		'add_days',
		'local',
		'utc_to_local',
		'local_to_utc',
		'is_zero',
		'is_utc',
		'str',
		'format',
		'format_ss',
		'format_ss_milli',
		'format_ss_micro',
		'format_ss_nano',
		'format_rfc3339',
		'format_rfc3339_nano',
		'custom_format',
		'ymmdd',
		'hhmmss',
	] {
		return RuntimeTimeMethod{}
	}
	if e.comptime_mode { return RuntimeTimeMethod{} }
	native := e.runtime_time_from_value(receiver)!
	value := match method_name {
		'unix' { e.adapt_value_to_type_name(Value(native.unix()), flat.source_type_i64) }
		'local_unix' {
			e.adapt_value_to_type_name(Value(native.local_unix()), flat.source_type_i64)
		}
		'unix_milli' {
			e.adapt_value_to_type_name(Value(native.unix_milli()), flat.source_type_i64)
		}
		'unix_micro' {
			e.adapt_value_to_type_name(Value(native.unix_micro()), flat.source_type_i64)
		}
		'unix_nano' { e.adapt_value_to_type_name(Value(native.unix_nano()), flat.source_type_i64) }
		'add', 'add_seconds', 'add_days' {
			if args.len != 1 { return error('v.eval: time.Time.${method_name} expects an amount') }
			amount := e.value_as_int(args[0])!
			changed := match method_name {
				'add' { native.add(time.Duration(amount)) }
				'add_seconds' { native.add_seconds(int(amount)) }
				else { native.add_days(int(amount)) }
			}
			e.runtime_time_value(changed)
		}
		'local' { e.runtime_time_value(native.local()) }
		'utc_to_local' { e.runtime_time_value(native.utc_to_local()) }
		'local_to_utc' { e.runtime_time_value(native.local_to_utc()) }
		'is_zero' { Value(native.is_zero()) }
		'is_utc' { Value(native.is_utc()) }
		'str' { Value(native.str()) }
		'format' { Value(native.format()) }
		'format_ss' { Value(native.format_ss()) }
		'format_ss_milli' { Value(native.format_ss_milli()) }
		'format_ss_micro' { Value(native.format_ss_micro()) }
		'format_ss_nano' { Value(native.format_ss_nano()) }
		'format_rfc3339' { Value(native.format_rfc3339()) }
		'format_rfc3339_nano' { Value(native.format_rfc3339_nano()) }
		'ymmdd' { Value(native.ymmdd()) }
		'hhmmss' { Value(native.hhmmss()) }
		else { Value(native.custom_format(e.expect_string_arg(args, 0)!)) }
	}
	return RuntimeTimeMethod{ found: true, result: MethodCallResult{ value: value, receiver: receiver } }
}

fn (e &Eval) runtime_time_value(value time.Time) Value {
	return StructValue{
		type_name: flat.source_type_id('time.Time')
		fields:    {
			'unix':                 e.adapt_value_to_type_name(Value(value.local_unix()), flat.source_type_i64)
			'loc':                  Value(ReferenceValue{ type_name: flat.source_type_id('&time.Location') })
			'year':                 Value(i64(value.year))
			'month':                Value(i64(value.month))
			'day':                  Value(i64(value.day))
			'hour':                 Value(i64(value.hour))
			'minute':               Value(i64(value.minute))
			'second':               Value(i64(value.second))
			'nanosecond':           Value(i64(value.nanosecond))
			'is_local':             Value(value.is_local)
			'local_offset_known':   Value(value.is_local)
			'local_offset_seconds': e.adapt_value_to_type_name(Value(value.local_unix() - value.unix()), flat.source_type_i32)
		}
	}
}

fn (e &Eval) runtime_time_from_value(value Value) !time.Time {
	if value is ReferenceValue { return e.runtime_time_from_value(e.reference_read(value)!) }
	if value !is StructValue {
		return error('v.eval: expected time.Time')
	}
	if value.type_name != flat.source_type_id('time.Time') {
		return error('v.eval: expected time.Time')
	}
	if location := value.fields['loc'] {
		if location is ReferenceValue && !is_nil_reference(location) {
			return error('v.eval: native time operations do not support custom locations')
		}
	}
	seconds := e.value_as_int(value.fields['unix'] or { Value(i64(0)) })!
	nanos := int(e.value_as_int(value.fields['nanosecond'] or { Value(i64(0)) })!)
	is_local := e.value_as_bool(value.fields['is_local'] or { Value(false) })!
	if seconds != 0 {
		wall := time.unix_nanosecond(seconds, nanos)
		return if is_local { wall.as_local() } else { wall }
	}
	return time.Time{
		year:       int(e.value_as_int(value.fields['year'] or { Value(i64(0)) })!)
		month:      int(e.value_as_int(value.fields['month'] or { Value(i64(0)) })!)
		day:        int(e.value_as_int(value.fields['day'] or { Value(i64(0)) })!)
		hour:       int(e.value_as_int(value.fields['hour'] or { Value(i64(0)) })!)
		minute:     int(e.value_as_int(value.fields['minute'] or { Value(i64(0)) })!)
		second:     int(e.value_as_int(value.fields['second'] or { Value(i64(0)) })!)
		nanosecond: nanos
		is_local:   is_local
	}
}
