/*
 * A check of the reads of sediment_read.h, for run.sh. It writes
 * files of sizes that are and are not multiples of the alignment, one
 * larger than a call of the system, in a new folder of TMPDIR (or /tmp),
 * and reads them, past the page cache and through it:
 *
 * - parts at places that are and are not multiples of the alignment,
 *   with sizes below, at and above what the file holds after the place;
 * - the start of each file, by sediment_read_start;
 * - parts into memory one byte past an alignment, which a file system
 *   that reads past the cache refuses (EINVAL): the read then goes
 *   through the cache, at the same places.
 *
 * Each buffer has exactly the room that the header asks for, so that the
 * address sanitizer catches a read past it. A file system that refuses
 * reads past the cache is read through it: both give the same bytes, so
 * the check holds on either. tmpfs takes the memory one byte off past
 * the cache, so the fallback runs only where TMPDIR is on a drive.
 *
 * Prints what failed and exits with 1, or exits with 0.
 */

#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "sediment_read.h"

#define ALIGN SEDIMENT_READ_ALIGN

static int failures = 0;
static int fallbacks = 0;

static void fail(const char *what, size_t file, size_t at, size_t size, int direct)
{
    if (failures++ < 20)
        printf("FAIL %s: file of %zu bytes, %zu asked at %zu, direct %d\n", what,
               file, size, at, direct);
}

static unsigned char byte_at(size_t i) { return (unsigned char)(i * 131 + i / 4096); }

static void write_file(const char *path, size_t size)
{
    FILE *f = fopen(path, "wb");
    for (size_t i = 0; i < size; i++)
        fputc(byte_at(i), f);
    fclose(f);
}

static size_t round_up(size_t n) { return (n + ALIGN - 1) / ALIGN * ALIGN; }

/* Whether the count and the bytes of a read are those of the file */
static void check_bytes(int64_t got, const unsigned char *bytes, size_t file,
                        size_t at, size_t size, int direct)
{
    size_t left = at < file ? file - at : 0;
    size_t want = size < left ? size : left;
    if (got != (int64_t)want) {
        fail("count of bytes", file, at, size, direct);
        return;
    }
    for (size_t i = 0; i < want; i++)
        if (bytes[i] != byte_at(at + i)) {
            fail("bytes", file, at, size, direct);
            return;
        }
}

/* A part read into memory "offset" bytes past an alignment, with the
 * room that the header asks for */
static void check_part(const char *path, size_t file, size_t at, size_t size,
                       int direct, size_t offset)
{
    size_t head = at % ALIGN;
    size_t room = round_up(head + size) + offset;
    unsigned char *memory = aligned_alloc(ALIGN, room > 0 ? round_up(room) : ALIGN);
    unsigned char *buffer = memory + offset;
    int fd = sediment_read_open(path, direct);
    if (fd < 0) {
        fail("open", file, at, size, direct);
        free(memory);
        return;
    }
    int before = fcntl(fd, F_GETFL);
    int64_t got = sediment_read_at(fd, buffer, at, size);
    check_bytes(got, buffer + head, file, at, size, direct);
    int after = fcntl(fd, F_GETFL);
    /* A read into aligned memory must stay past the cache, or the reads
     * of the build go through it unseen. A file system whose blocks are
     * larger than the alignment would fail here, rightly: the build then
     * reads through the cache. */
    if ((before & O_DIRECT) && !(after & O_DIRECT)) {
        if (offset == 0 && size > 0)
            fail("an aligned read left the cache", file, at, size, direct);
        fallbacks++;
    }
    close(fd);
    free(memory);
}

static void check_start(const char *path, size_t file, size_t size, int direct)
{
    size_t room = round_up(size);
    unsigned char *buffer = aligned_alloc(ALIGN, room > 0 ? room : ALIGN);
    int64_t got = sediment_read_start(path, buffer, size, direct);
    check_bytes(got, buffer, file, 0, size, direct);
    free(buffer);
}

int main(void)
{
    const char *tmp = getenv("TMPDIR");
    char folder[4096];
    snprintf(folder, sizeof folder, "%s/read_check.XXXXXX", tmp ? tmp : "/tmp");
    if (mkdtemp(folder) == NULL) {
        printf("FAIL no folder: %s\n", strerror(errno));
        return 1;
    }
    char path[4200];
    snprintf(path, sizeof path, "%s/file", folder);

    const size_t files[] = {0, 1, 123, ALIGN, 3 * ALIGN + 123,
                            ((size_t)8 << 20) * 2 + 777};
    for (size_t f = 0; f < sizeof files / sizeof files[0]; f++) {
        size_t file = files[f];
        write_file(path, file);
        const size_t places[] = {0, 1, 100, ALIGN - 1, ALIGN, ALIGN + 5, file / 2,
                                 file > 0 ? file - 1 : 0, file, file + 1};
        const size_t sizes[] = {0, 1, 100, ALIGN, file, file + 1, file + 5000};
        for (int direct = 0; direct <= 1; direct++) {
            for (size_t p = 0; p < sizeof places / sizeof places[0]; p++)
                for (size_t s = 0; s < sizeof sizes / sizeof sizes[0]; s++) {
                    check_part(path, file, places[p], sizes[s], direct, 0);
                    check_part(path, file, places[p], sizes[s], direct, 1);
                }
            for (size_t s = 0; s < sizeof sizes / sizeof sizes[0]; s++)
                check_start(path, file, sizes[s], direct);
        }
        unlink(path);
    }

    unsigned char buffer[ALIGN] __attribute__((aligned(ALIGN)));
    errno = 0;
    if (sediment_read_start(path, buffer, 10, 1) != -1 || errno != ENOENT)
        fail("a missing file gives -1 and ENOENT", 0, 0, 10, 1);
    errno = 0;
    if (sediment_read_open(path, 1) != -1 || errno != ENOENT)
        fail("a missing file opens with -1 and ENOENT", 0, 0, 0, 1);

    rmdir(folder);
    printf("read: %d failures, %d reads through the cache after a refusal\n",
           failures, fallbacks);
    return failures > 0;
}
