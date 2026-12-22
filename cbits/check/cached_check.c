/*
 * A check of the reads of sediment_cached.h, for run.sh. It writes
 * a file of 3 pages and a half in a new folder of TMPDIR (or /tmp), and
 * reads it from the cache only:
 *
 * - parts at places inside the file, across pages, up to its end and
 *   past it, just after the write, when the pages are in the cache: the
 *   bytes of the file, or no answer from a file system that cannot read
 *   from the cache only;
 * - the same file after its pages were pushed out of the cache: no byte,
 *   or no answer. The system may keep a page that it was asked to push
 *   out, so the check accepts the bytes too, but says so.
 *
 * Each buffer has exactly the room asked for, so that the address
 * sanitizer catches a read past it. On tmpfs, every read gives the bytes,
 * as from memory: the check of a read after the drop then runs only where
 * TMPDIR is on a drive.
 *
 * Prints what failed and exits with 1, or exits with 0.
 */

#define _GNU_SOURCE
#include <fcntl.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <unistd.h>

#include "sediment_cached.h"

#define FILE_SIZE (4096 * 3 + 2048)

static int failures = 0;

static unsigned char byte_at(size_t i) { return (unsigned char)(i * 131 + i / 4096); }

/* Reads "size" bytes at "at", and checks the count and the bytes against
 * the file: the bytes up to its end, or no answer */
static int64_t check_part(int fd, size_t at, size_t size)
{
    unsigned char *buffer = malloc(size ? size : 1);
    int64_t got = sediment_cached_read(fd, buffer, size, at);
    size_t expected = at >= FILE_SIZE ? 0 : (FILE_SIZE - at < size ? FILE_SIZE - at : size);
    if (got >= 0) {
        if ((size_t)got != expected) {
            printf("FAIL: %zu asked at %zu, %lld read, %zu expected\n", size, at, (long long)got, expected);
            failures++;
        }
        for (int64_t i = 0; i < got; i++)
            if (buffer[i] != byte_at(at + (size_t)i)) {
                printf("FAIL: %zu asked at %zu, byte %lld differs\n", size, at, (long long)i);
                failures++;
                break;
            }
    } else if (got != SEDIMENT_NO_ANSWER && got != SEDIMENT_NOT_CACHED) {
        printf("FAIL: %zu asked at %zu, %lld returned\n", size, at, (long long)got);
        failures++;
    }
    free(buffer);
    return got;
}

int main(void)
{
    const char *tmp = getenv("TMPDIR");
    char folder[4096];
    snprintf(folder, sizeof folder, "%s/cached_check.XXXXXX", tmp ? tmp : "/tmp");
    if (!mkdtemp(folder)) {
        perror("mkdtemp");
        return 1;
    }
    char path[4200];
    snprintf(path, sizeof path, "%s/file", folder);
    FILE *f = fopen(path, "wb");
    for (size_t i = 0; i < FILE_SIZE; i++)
        fputc(byte_at(i), f);
    fclose(f);
    int fd = open(path, O_RDONLY);

    /* In the cache, just written */
    size_t places[] = {0, 1, 4095, 4096, 5000, FILE_SIZE - 1, FILE_SIZE, FILE_SIZE + 10};
    size_t sizes[] = {0, 1, 100, 4096, 9000, FILE_SIZE + 100};
    int answered = 0;
    for (size_t p = 0; p < sizeof places / sizeof *places; p++)
        for (size_t s = 0; s < sizeof sizes / sizeof *sizes; s++)
            answered += check_part(fd, places[p], sizes[s]) != SEDIMENT_NO_ANSWER;

    /* Out of the cache: written to the drive, then dropped */
    fsync(fd);
    posix_fadvise(fd, 0, 0, POSIX_FADV_DONTNEED);
    int64_t cold = check_part(fd, 4096, 100);
    printf("from the cache: %d of %zu parts answered; after the drop: %s\n", answered,
           (sizeof places / sizeof *places) * (sizeof sizes / sizeof *sizes),
           cold == SEDIMENT_NOT_CACHED ? "not in the cache"
           : cold == SEDIMENT_NO_ANSWER ? "no answer"
                                               : "still in the cache");

    close(fd);
    unlink(path);
    rmdir(folder);
    return failures ? 1 : 0;
}
