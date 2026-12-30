module utp

import math

const min_packet_size = 150
const min_timeout_us = u64(500000)
const max_timeout_us = u64(60000000)
const max_sent_packets = 1024
const target_delay_us = 100000.0

struct SentPacket {
mut:
	kind               PacketType
	seq                u16
	payload            []u8
	wire_size          int
	first_sent         u64
	last_sent          u64
	transmissions      int = 1
	acked              bool
	fast_retransmitted bool
}

struct DelayBucket {
	second u64
	value  u32
	valid  bool
}

struct AckResult {
	valid      bool
	fin_acked  bool
	retransmit []u16
}

struct Sender {
	max_packet_size int
	buffer_limit    int
mut:
	next_seq          u16
	last_ack          u16
	sent              []SentPacket
	in_flight         int
	payload_in_flight int
	peer_window       u32 = 65535
	max_window        f64
	packet_size       int
	duplicate_acks    int
	rtt               f64
	rtt_var           f64
	has_rtt           bool
	base_timeout      u64 = 1000000
	timeout           u64 = 1000000
	delay_buckets     [120]DelayBucket
}

fn new_sender(initial_seq u16, packet_size int, buffer_limit int) Sender {
	return Sender{
		max_packet_size: packet_size
		buffer_limit:    buffer_limit
		next_seq:        initial_seq
		last_ack:        seq_add(initial_seq, 65535)
		max_window:      f64(packet_size * 2)
		packet_size:     packet_size
	}
}

fn (sender &Sender) payload_limit() int {
	if sender.sent.len >= max_sent_packets {
		return 0
	}
	congestion_room := int(sender.max_window) - sender.in_flight - header_size
	peer_room := i64(sender.peer_window) - i64(sender.payload_in_flight)
	return math.max(0, math.min(sender.packet_size - header_size, math.min(congestion_room, int(math.min(peer_room,
		i64(sender.max_packet_size))))))
}

fn (mut sender Sender) track(kind PacketType, payload []u8, now u64) SentPacket {
	packet := SentPacket{
		kind:       kind
		seq:        sender.next_seq
		payload:    payload.clone()
		wire_size:  header_size + payload.len
		first_sent: now
		last_sent:  now
	}
	sender.next_seq = seq_add(sender.next_seq, 1)
	sender.in_flight += packet.wire_size
	sender.payload_in_flight += payload.len
	sender.sent << packet
	return packet
}

fn (mut sender Sender) update_rtt(sample u64) {
	if !sender.has_rtt {
		sender.rtt = f64(sample)
		sender.rtt_var = f64(sample) / 2.0
		sender.has_rtt = true
	} else {
		difference := sender.rtt - f64(sample)
		absolute := if difference < 0 { -difference } else { difference }
		sender.rtt_var += (absolute - sender.rtt_var) / 4.0
		sender.rtt += (f64(sample) - sender.rtt) / 8.0
	}
	sender.base_timeout = u64(math.min(f64(max_timeout_us), math.max(f64(min_timeout_us),
		sender.rtt + sender.rtt_var * 4.0)))
}

// Each one-second bucket stores a minimum. The fixed 120-bucket history bounds
// memory independently of packet rate and expires the base delay after two minutes.
fn (mut sender Sender) base_delay(delay u32, now u64) u32 {
	second := now / 1000000
	slot := int(second % 120)
	bucket := sender.delay_buckets[slot]
	if !bucket.valid || bucket.second != second || delay_before(delay, bucket.value) {
		sender.delay_buckets[slot] = DelayBucket{ second: second, value: delay, valid: true }
	}
	mut base := delay
	for sample in sender.delay_buckets {
		if sample.valid && second >= sample.second && second - sample.second < 120
			&& delay_before(sample.value, base) {
			base = sample.value
		}
	}
	return base
}

fn (mut sender Sender) update_window(acked_bytes int, delay u32, now u64) {
	if delay == 0 || acked_bytes == 0 {
		return
	}
	base := sender.base_delay(delay, now)
	queue_delay := f64(timestamp_difference(delay, base))
	delay_factor := (target_delay_us - queue_delay) / target_delay_us
	window_factor := math.min(1.0, f64(acked_bytes) / math.max(1.0, sender.max_window))
	gain := f64(sender.packet_size) * delay_factor * window_factor
	sender.max_window = math.min(f64(sender.buffer_limit), math.max(0.0, sender.max_window + gain))
	sender.packet_size = math.min(sender.max_packet_size, math.max(min_packet_size, int(sender.max_window)))
}

// acknowledge ignores stale ACKs and rejects ACKs for sequence numbers never
// sent. Selective ACKs outside the live window cannot release unsent data.
fn (mut sender Sender) acknowledge(ack u16, mask []u8, delay u32, now u64, can_duplicate bool) !AckResult {
	advance := seq_distance(sender.last_ack, ack)
	if advance >= 32768 {
		return AckResult{}
	}
	span := seq_distance(sender.last_ack, seq_add(sender.next_seq, 65535))
	if advance > span {
		return error('utp: acknowledgement exceeds the send window')
	}
	old_ack := sender.last_ack
	mut acked_bytes := 0
	mut fin_acked := false
	for i in 0 .. sender.sent.len {
		mut packet := sender.sent[i]
		cumulative := seq_distance(old_ack, packet.seq) <= advance
		if !packet.acked && (cumulative || sack_contains(ack, mask, packet.seq)) {
			packet.acked = true
			sender.in_flight -= packet.wire_size
			sender.payload_in_flight -= packet.payload.len
			acked_bytes += packet.wire_size
			if packet.transmissions == 1 {
				sender.update_rtt(now - packet.first_sent)
			}
			if packet.kind == .fin {
				fin_acked = true
			}
			packet.payload = []u8{}
			sender.sent[i] = packet
		}
	}
	if advance > 0 || sender.sent.len == 0 {
		sender.duplicate_acks = 0
	} else if can_duplicate {
		sender.duplicate_acks = math.min(3, sender.duplicate_acks + 1)
	}
	sender.last_ack = ack
	if acked_bytes > 0 {
		sender.timeout = sender.base_timeout
		sender.update_window(acked_bytes, delay, now)
	}
	mut retransmit := []u16{}
	mut acks_after := 0
	for reverse in 0 .. sender.sent.len {
		i := sender.sent.len - reverse - 1
		mut packet := sender.sent[i]
		if packet.acked {
			acks_after++
			continue
		}
		if !packet.fast_retransmitted && (acks_after >= 3
			|| (sender.duplicate_acks >= 3 && packet.seq == seq_add(ack, 1))) {
			packet.fast_retransmitted = true
			sender.sent[i] = packet
			retransmit << packet.seq
		}
	}
	if retransmit.len > 0 {
		sender.max_window *= 0.5
	}
	sender.sent = sender.sent.filter(seq_before(ack, it.seq))
	return AckResult{ valid: true, fin_acked: fin_acked, retransmit: retransmit }
}

fn (sender &Sender) next_timeout() ?u64 {
	for packet in sender.sent {
		if !packet.acked {
			return deadline_after(packet.last_sent, sender.timeout)
		}
	}
	return none
}

fn (sender &Sender) oldest() ?SentPacket {
	for packet in sender.sent {
		if !packet.acked {
			return packet
		}
	}
	return none
}

fn (mut sender Sender) retransmit(seq u16, now u64) ?SentPacket {
	for i in 0 .. sender.sent.len {
		if sender.sent[i].seq == seq && !sender.sent[i].acked {
			sender.sent[i].transmissions++
			sender.sent[i].last_sent = now
			return sender.sent[i]
		}
	}
	return none
}

fn (mut sender Sender) on_timeout() {
	sender.timeout = math.min(max_timeout_us, sender.timeout * 2)
	sender.max_window = min_packet_size
	sender.packet_size = min_packet_size
	sender.duplicate_acks = 0
}
