type Jobs = chan int

struct Pipes {
	names chan string = chan string{cap: 2}
	jobs  Jobs        = Jobs{ cap: 2 }
}

const queue = chan int{cap: 2}
const jobs = Jobs{ cap: 2 }
const pipes = Pipes{}

fn test_channel_constant() {
	assert queue.cap == 2
	queue <- 1
	queue <- 2
	first := <-queue
	second := <-queue
	assert first == 1
	assert second == 2
}

fn test_channel_alias_constant() {
	jobs <- 3
	jobs <- 4
	first := <-jobs
	second := <-jobs
	assert first == 3
	assert second == 4
}

fn test_channels_in_fields_of_a_constant() {
	pipes.names <- 'a'
	pipes.jobs <- 5
	name := <-pipes.names
	job := <-pipes.jobs
	assert name == 'a'
	assert job == 5
}

fn test_channel_alias_literal() {
	local := Jobs{
		cap: 1
	}
	local <- 6
	job := <-local
	assert job == 6
}
