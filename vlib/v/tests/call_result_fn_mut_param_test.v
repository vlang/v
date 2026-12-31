struct CallResultArgs {
mut:
	n int
}

type CallResultAction = fn (mut args CallResultArgs) !

fn parse_call_result_action(s string) !CallResultAction {
	if s == '' {
		return error('empty')
	}
	return fn [s] (mut args CallResultArgs) ! {
		args.n += s.len
	}
}

fn test_call_returned_fn_with_mut_param_directly() {
	mut args := CallResultArgs{}
	parse_call_result_action('abc')!(mut args)!
	assert args.n == 3
}
