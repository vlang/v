module main

import net.http
import veb

// HttpError is an error whose status and message can be sent to the client.
struct HttpError {
	Error
	status  http.Status
	message string
}

fn (err HttpError) msg() string {
	return err.message
}

fn http_error(status http.Status, message string) IError {
	return HttpError{
		status:  status
		message: message
	}
}

// fail answers with an HttpError as is. Any other error, such as a database one,
// is logged, and the client only gets a generic 500 response.
fn (mut ctx Context) fail(err IError) veb.Result {
	if err is HttpError {
		ctx.res.set_status(err.status)
		return ctx.text(err.message)
	}
	eprintln('error: ${ctx.req.method} ${ctx.req.url}: ${err}')
	return ctx.server_error('internal server error')
}
