#ifndef V_PTHREAD_I386_ABI_H
#define V_PTHREAD_I386_ABI_H

/* Extras the i386 bare runtime provides beyond the pthread surface. */
void v_i386_thread_cleanup(void);
int v_sync_tls_create(void *storage);
int v_sync_tls_delete(const void *storage);
int v_sync_tls_set(const void *storage, const void *value);
void *v_sync_tls_get(const void *storage);

#endif
