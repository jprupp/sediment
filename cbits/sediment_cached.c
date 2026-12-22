/*
 * Reads of files from the page cache only: see sediment_cached.h.
 */

#define _GNU_SOURCE
#include <errno.h>
#include <sys/types.h>
#include <sys/uio.h>
#include <unistd.h>
#ifdef __linux__
#include <sys/vfs.h>
#endif

#include "sediment_cached.h"

#ifdef __linux__
/* The magic numbers of tmpfs and ramfs in statfs, as linux/magic.h gives
 * them */
#define TMPFS_MAGIC_NUMBER 0x01021994
#define RAMFS_MAGIC_NUMBER 0x858458f6

/* Whether the file of "fd" is on a file system that holds its files in
 * memory */
static int in_memory(int fd)
{
    struct statfs system;
    if (fstatfs(fd, &system) != 0)
        return 0;
    return system.f_type == TMPFS_MAGIC_NUMBER || system.f_type == RAMFS_MAGIC_NUMBER;
}
#endif

int64_t sediment_cached_read(int fd, void *buffer, size_t size, uint64_t at)
{
#if defined(__linux__) && defined(RWF_NOWAIT)
    struct iovec part = {buffer, size};
    for (;;) {
        ssize_t got = preadv2(fd, &part, 1, (off_t)at, RWF_NOWAIT);
        if (got >= 0)
            return got;
        if (errno == EINTR)
            continue;
        if (errno == EAGAIN)
            return SEDIMENT_NOT_CACHED;
        if (!in_memory(fd))
            return SEDIMENT_NO_ANSWER;
        do
            got = pread(fd, buffer, size, (off_t)at);
        while (got < 0 && errno == EINTR);
        return got >= 0 ? got : SEDIMENT_NO_ANSWER;
    }
#else
    (void)fd;
    (void)buffer;
    (void)size;
    (void)at;
    return SEDIMENT_NO_ANSWER;
#endif
}
