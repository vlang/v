module other

struct Server {}

const server = Server{}

fn (s Server) start() ! {}

pub fn run() ! {
	server.start()!
}
