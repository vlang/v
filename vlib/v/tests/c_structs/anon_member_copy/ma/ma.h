#ifndef ANON_MEMBER_COPY_MA_H
#define ANON_MEMBER_COPY_MA_H

typedef struct {
	int id;
} ma_device_id;

// `format` and `extra` are not declared on the V side.
typedef struct {
	struct {
		int format;
		const ma_device_id* pDeviceID;
		int channels;
		struct {
			int rate;
			int extra[3];
		} detail;
	} playback;
	struct {
		const ma_device_id* pDeviceID;
		int channels;
	} capture;
	// Member names that V spells differently in its own declarations.
	struct {
		int log;
		struct {
			int x;
		} read;
	} kw;
	struct {
		int z;
	} slots[2];
	struct {
		int w;
	} *extra;
} ma_device_config;

typedef struct {
	struct {
		int level;
	} log;
} ma_context;

static int ma_device_id_value(const ma_device_id* id) {
	return id ? id->id : -1;
}

static int ma_playback_size(void) {
	return (int)sizeof(((ma_device_config*)0)->playback);
}

static ma_device_config ma_make_config(int channels) {
	ma_device_config config = {0};
	config.playback.format = 9;
	config.playback.channels = channels;
	return config;
}

static int ma_playback_format(const ma_device_config* config) {
	return config->playback.format;
}

#endif
