#ifndef V_NET_IFADDRS_LINUX_H
#define V_NET_IFADDRS_LINUX_H

#if __has_include(<net/if.h>)
#include <net/if.h>
#else
#include <linux/if.h>
#endif

#if __has_include(<ifaddrs.h>)
#include <ifaddrs.h>
#else
/* The bundled Linux sysroot has the glibc symbols but omits their header. */
struct sockaddr;
struct ifaddrs {
    struct ifaddrs *ifa_next;
    char *ifa_name;
    unsigned int ifa_flags;
    struct sockaddr *ifa_addr;
    struct sockaddr *ifa_netmask;
    union {
        struct sockaddr *ifu_broadaddr;
        struct sockaddr *ifu_dstaddr;
    } ifa_ifu;
    void *ifa_data;
};
#define ifa_dstaddr ifa_ifu.ifu_dstaddr

#ifdef __cplusplus
extern "C" {
#endif
int getifaddrs(struct ifaddrs **);
void freeifaddrs(struct ifaddrs *);
#ifdef __cplusplus
}
#endif
#endif

#endif
