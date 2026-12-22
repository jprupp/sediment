/*
 * Reads of files past the page cache, for sediment: not a kernel,
 * but calls of the system that the Haskell libraries of the package do
 * not give (O_DIRECT).
 *
 * Why: the first build reads files that it does not read again soon, in
 * large sequential pieces: step 2 every block file and undo file of the
 * node, about 800 GB on mainnet, and steps 3, 4 and 5 the files that step
 * 2 wrote, about 300 GB. Through the page cache, the system copies each byte
 * once more, and must then push these pages out of the cache to make
 * room. On the NVMe drive of the development machine, cold reads of 13.4
 * GB of block files took 0.22 s of system time for each GB with 4 threads
 * and 0.6 to 0.7 s with 24, against 0.075 s and 0.13 to 0.19 s past the
 * cache, and ran at 4.7 GB/s against 7.1 with 4 threads. The scan of 77
 * GB of the node's files took 25 s in place of 36.5 inside 4 cores, and
 * 13.5 s in place of 17.8 on 24 cores: haskoin-indexer's docs/design/first-build.md, "Reads past the
 * cache of the system". Steps 3, 4 and 5 took 9% to 28% less time
 * inside 4 cores: "Steps 3, 4 and 5 past the cache" there.
 *
 * A read past the cache wants its memory, its place in the file and its
 * size to be multiples of the block size of the file system. So a read
 * starts at the place asked rounded down to SEDIMENT_READ_ALIGN,
 * into memory aligned to it, and ends at a multiple of it: the bytes
 * asked land at buffer + at % SEDIMENT_READ_ALIGN, and the buffer
 * holds that count and the bytes asked, rounded up to the alignment. A
 * file system that refuses such reads (EINVAL: some network and overlay
 * file systems) is read through the cache, at the same places, with the
 * same result. A system without O_DIRECT always reads through the cache.
 *
 * Sediment.Drive is the Haskell binding.
 */

#ifndef SEDIMENT_READ_H
#define SEDIMENT_READ_H

#include <stddef.h>
#include <stdint.h>

/* The alignment of the memory and the unit of the places and the sizes
 * of a read past the cache: the largest block size of the usual file
 * systems. */
#define SEDIMENT_READ_ALIGN 4096

/* Opens the file at "path" to read. With "direct" not 0, past the page
 * cache when the file system allows it; with 0, through the cache.
 * Returns a descriptor, or -1 with errno set. */
int sediment_read_open(const char *path, int direct);

/* Reads at most "size" bytes from byte "at" of the file of "fd", which
 * sediment_read_open opened, into "buffer": they land at buffer +
 * at % SEDIMENT_READ_ALIGN. The buffer is aligned to
 * SEDIMENT_READ_ALIGN and holds at % SEDIMENT_READ_ALIGN +
 * size rounded up to it. Returns the count of these bytes read, less
 * than "size" only when the file is shorter, or -1 with errno set. A read
 * past the cache that the file system refuses turns the descriptor into
 * one that reads through the cache, for this read and the next ones. */
int64_t sediment_read_at(int fd, void *buffer, uint64_t at, size_t size);

/* Reads at most "size" bytes from the start of the file at "path" into
 * "buffer", as sediment_read_open and sediment_read_at do,
 * and closes the file. */
int64_t sediment_read_start(const char *path, void *buffer, size_t size,
                                   int direct);

#endif
