#include <stdlib.h>
/* A block of the output of a process is 65536 bytes (process_output_read_size in vlib/os/fd.c.v).
   This header counts the blocks of that size that malloc gives out and that free takes back.
   After deny_process_output_block(), malloc gives out none. */
#define PROCESS_OUTPUT_BLOCKS_LISTED 256
static int process_output_block_denied;
static int process_output_blocks_taken_n;
static int process_output_blocks_given_back_n;
static void *process_output_blocks_out[PROCESS_OUTPUT_BLOCKS_LISTED];
static void deny_process_output_block(void) { process_output_block_denied = 1; }
static int process_output_blocks_taken(void) { return process_output_blocks_taken_n; }
static int process_output_blocks_given_back(void) { return process_output_blocks_given_back_n; }
static void *process_output_block_test_malloc(size_t size) {
	void *block;
	int i;
	if (size != 65536) return malloc(size);
	if (process_output_block_denied) return NULL;
	block = malloc(size);
	if (block == NULL) return NULL;
	process_output_blocks_taken_n++;
	/* A block that finds no free place in the list is never counted as given back. */
	for (i = 0; i < PROCESS_OUTPUT_BLOCKS_LISTED; i++) {
		if (process_output_blocks_out[i] == NULL) {
			process_output_blocks_out[i] = block;
			break;
		}
	}
	return block;
}
static void process_output_block_test_free(void *block) {
	int i;
	for (i = 0; block != NULL && i < PROCESS_OUTPUT_BLOCKS_LISTED; i++) {
		if (process_output_blocks_out[i] == block) {
			process_output_blocks_out[i] = NULL;
			process_output_blocks_given_back_n++;
			break;
		}
	}
	free(block);
}
#define malloc(size) process_output_block_test_malloc(size)
#define free(block) process_output_block_test_free(block)
