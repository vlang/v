module main

import net.quic

fn test_external_stream_recv_half_positional_literal() ! {
	reassembler := quic.new_stream_reassembler()
	half := quic.StreamRecvHalf{.reset_recvd, reassembler, u64(42), u64(7)}
	assert half.state == .reset_recvd
	assert half.reassembler == reassembler
	assert half.final_size? == 42
	assert half.error_code? == 7
}
