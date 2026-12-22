/*
 * Reads of files from the page cache only, for sediment: not a
 * kernel, but a call of the system that the Haskell libraries of the
 * package do not give (preadv2 with RWF_NOWAIT, Linux 4.14 and glibc
 * 2.26).
 *
 * Why: a question about the index reads its places in its own thread,
 * with no thread started for them, as long as the bytes are in memory,
 * and fans its reads out over threads only when they would wait for the
 * drive (Sediment.CacheFirst, the Haskell binding, says why). A
 * read that fails at once when its bytes are not in memory tells the two
 * apart, before anything waits.
 *
 * Linux answers EAGAIN when a page asked is not in the cache, and gives
 * the bytes up to the first such page when the first ones are. tmpfs and
 * ramfs refuse such reads (EOPNOTSUPP on Linux 7.0), but hold their files
 * in memory: they are read with pread, which waits for no drive. Another
 * file system that refuses them (a network file system, say), an older
 * kernel (ENOSYS, EOPNOTSUPP or EINVAL) and a system that is not Linux
 * have no answer: the caller then reads as if the bytes were not in
 * memory, as it did before this read existed.
 */

#ifndef SEDIMENT_CACHED_H
#define SEDIMENT_CACHED_H

#include <stddef.h>
#include <stdint.h>

/* What sediment_cached_read returns when the first byte asked is
 * not in the page cache. */
#define SEDIMENT_NOT_CACHED (-1)

/* What sediment_cached_read returns when the system cannot say
 * whether the bytes are in memory, or refuses the read for another
 * reason: the caller reads the place again with pread, which gives the
 * reason. */
#define SEDIMENT_NO_ANSWER (-2)

/* Reads at most "size" bytes from byte "at" of the file of "fd" into
 * "buffer", from the page cache only. Returns the count of bytes read,
 * fewer than "size" when the file ends or when a page past the first is
 * not in the cache, 0 at the end of the file, or one of the two values
 * above. Never waits for a drive. */
int64_t sediment_cached_read(int fd, void *buffer, size_t size, uint64_t at);

#endif
