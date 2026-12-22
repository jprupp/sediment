/*
 * Reads of files past the page cache: see sediment_read.h.
 */

#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <unistd.h>

#include "sediment_read.h"

#define ALIGN SEDIMENT_READ_ALIGN

/* Bytes of one call of the system, a multiple of the alignment: the
 * measures of sediment_read.h read past the cache in calls of
 * this size. */
#define CALL ((size_t)8 << 20)

static size_t round_up(size_t n) { return (n + ALIGN - 1) / ALIGN * ALIGN; }

int sediment_read_open(const char *path, int direct)
{
#ifdef O_DIRECT
    if (direct) {
        int fd = open(path, O_RDONLY | O_CLOEXEC | O_DIRECT);
        if (fd >= 0 || errno != EINVAL)
            return fd;
    }
#else
    (void)direct;
#endif
    return open(path, O_RDONLY | O_CLOEXEC);
}

/* Whether the descriptor reads past the cache. Sets errno and gives -1
 * when the system cannot say. */
static int is_direct(int fd)
{
#ifdef O_DIRECT
    int flags = fcntl(fd, F_GETFL);
    return flags < 0 ? -1 : (flags & O_DIRECT) != 0;
#else
    (void)fd;
    return 0;
#endif
}

/* Turns a descriptor that reads past the cache into one that reads
 * through it, after the file system refused a read. Returns 0, or -1
 * with errno set. */
static int through_cache(int fd)
{
#ifdef O_DIRECT
    int flags = fcntl(fd, F_GETFL);
    if (flags < 0)
        return -1;
    return fcntl(fd, F_SETFL, flags & ~O_DIRECT);
#else
    (void)fd;
    return 0;
#endif
}

int64_t sediment_read_at(int fd, void *buffer, uint64_t at, size_t size)
{
    if (size == 0)
        return 0;
    int direct = is_direct(fd);
    if (direct < 0)
        return -1;
    /* The read starts at a multiple of the alignment, "head" bytes
     * before the place asked, so that the bytes asked land at the same
     * place of the buffer past the cache and through it */
    size_t head = (size_t)(at % ALIGN);
    off_t start = (off_t)(at - head);
    size_t end = head + size;
    unsigned char *bytes = buffer;
    size_t got = 0;
    while (got < end) {
        /* Past the cache, "got" stays a multiple of the alignment until
         * the end of the file, so that each read starts at one, and the
         * last one ends at "end" rounded up, inside the buffer */
        size_t want = direct ? round_up(end - got) : end - got;
        ssize_t n = pread(fd, bytes + got, want < CALL ? want : CALL, start + (off_t)got);
        if (n > 0)
            got += (size_t)n;
        else if (n == 0)
            break;
        else if (errno == EINTR)
            continue;
        else if (errno == EINVAL && direct && through_cache(fd) == 0)
            direct = 0;
        else
            return -1;
    }
    if (got <= head)
        return 0;
    return (int64_t)(got < end ? got - head : size);
}

int64_t sediment_read_start(const char *path, void *buffer, size_t size,
                                   int direct)
{
    int fd = sediment_read_open(path, direct);
    if (fd < 0)
        return -1;
    int64_t got = sediment_read_at(fd, buffer, 0, size);
    int error = errno;
    close(fd);
    errno = error;
    return got;
}
