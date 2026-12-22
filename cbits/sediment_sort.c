/*
 * A radix sort of fixed-size records in place, from the first byte of the
 * key to the last. sediment_sort.h says why and how to use it.
 *
 * The record size is known only at run time, so a record is moved by
 * swaps of 8, 4 and 1 bytes, each through memcpy of a fixed size, which
 * the compiler turns into plain loads and stores. The sizes that the
 * first build sorts, and the other multiples of 4 up to 32 bytes, also
 * have a copy of the sort of their own (SORT_OF_SIZE), where the size is
 * a constant: a swap is then a few loads and stores, with no loop.
 *
 * The pass that moves the records into their groups reads where it
 * writes: the record that it takes out of a place says where the next
 * one goes. On a bucket larger than the caches, each of these reads
 * waited for memory before the next could start. Each group is filled
 * from its start to its end, so the pass asks the processor to fetch the
 * bytes a little further in the group it just wrote to (PREFETCH), which
 * are in the cache when the pass comes back to that group.
 *
 * Keys are compared byte by byte, in a loop of this file: the small
 * groups are sorted by insertion, and there a call of memcmp of the C
 * library for each comparison made the whole sort of 16 MB twice as slow.
 * The keys of a small group differ in their first bytes, so the loop
 * stops early: it was as fast as reading 8 bytes at a time as one
 * big-endian number, or faster. The small helpers are "inline" because
 * GCC 15 at -O2 did not inline them otherwise, even in the loops that call
 * them for each record.
 *
 * Measured and rejected: reading each digit at a bit offset, so that a
 * pass also skips the bits that all keys of a group share inside a byte.
 * It gained under a tenth on buckets of 170 MB whose keys share 12 bits,
 * and lost on buckets of 16 MB.
 */

#include <stdint.h>
#include <string.h>

#include "sediment_sort.h"

/* A group of this many records or fewer is sorted by insertion, which is
 * faster than a pass that clears and walks 256 counts for a few records. */
#define SMALL 32

/* The values of one byte. */
#define RADIX 256

/* How far ahead in a group the moving pass fetches, in bytes: two lines
 * of the cache. */
#define PREFETCH 128

/* For a function that must keep its frame to itself. sort_from calls
 * itself once for each byte of the key, and its frame is small. A compiler
 * that put split inside it would add the counts of a pass, 6 KB, to each
 * nested frame, and the stack of the kernel would no longer be bounded as
 * the header says. */
#if defined(__GNUC__) || defined(__clang__)
#define NOINLINE __attribute__((noinline))
#define ALWAYS_INLINE static inline __attribute__((always_inline))
#define FETCH(address) __builtin_prefetch(address, 1)
#else
#define NOINLINE
#define ALWAYS_INLINE static inline
#define FETCH(address) ((void)(address))
#endif

/* Where the key is in a record. */
struct layout {
    size_t record_size;
    size_t key_offset;
    size_t key_size;
};

ALWAYS_INLINE void swap_records(uint8_t *a, uint8_t *b, size_t size)
{
    size_t i = 0;
    for (; i + 8 <= size; i += 8) {
        uint64_t x, y;
        memcpy(&x, a + i, 8);
        memcpy(&y, b + i, 8);
        memcpy(a + i, &y, 8);
        memcpy(b + i, &x, 8);
    }
    if (i + 4 <= size) {
        uint32_t x, y;
        memcpy(&x, a + i, 4);
        memcpy(&y, b + i, 4);
        memcpy(a + i, &y, 4);
        memcpy(b + i, &x, 4);
        i += 4;
    }
    for (; i < size; i++) {
        uint8_t x = a[i];
        a[i] = b[i];
        b[i] = x;
    }
}

/* The order of the "length" bytes at "a" and at "b", as memcmp gives it:
 * below 0, 0 or above 0. */
static inline int compare_keys(const uint8_t *a, const uint8_t *b,
                               size_t length)
{
    for (size_t i = 0; i < length; i++)
        if (a[i] != b[i])
            return a[i] < b[i] ? -1 : 1;
    return 0;
}

/* Sorts "count" records of "rs" bytes by their keys from byte "depth" of
 * the key, the bytes before it being equal in all of them. */
ALWAYS_INLINE void insertion_sort(uint8_t *records, size_t count,
                                  const struct layout *l, size_t depth,
                                  size_t rs)
{
    size_t from = l->key_offset + depth;
    size_t length = l->key_size - depth;
    for (size_t i = 1; i < count; i++)
        for (size_t j = i; j > 0; j--) {
            uint8_t *before = records + (j - 1) * rs;
            uint8_t *after = records + j * rs;
            if (compare_keys(before + from, after + from, length) <= 0)
                break;
            swap_records(before, after, rs);
        }
}

/* Counts the records of each value of the byte at "place" of a record. */
ALWAYS_INLINE void count_values(const uint8_t *records, size_t count, size_t rs,
                         size_t place, size_t counts[RADIX])
{
    memset(counts, 0, RADIX * sizeof counts[0]);
    for (size_t i = 0; i < count; i++)
        counts[records[i * rs + place]]++;
}

/* Moves each record to the group of the value of its byte at "place", the
 * groups in the order of the values, with "counts" records in each. A
 * record is swapped to the next free place of its group until the place
 * being filled holds a record of its own group. */
ALWAYS_INLINE void move_to_groups(uint8_t *records, size_t rs, size_t place,
                                  const size_t counts[RADIX])
{
    size_t next[RADIX], end[RADIX];
    size_t start = 0;
    for (int v = 0; v < RADIX; v++) {
        next[v] = start;
        start += counts[v];
        end[v] = start;
    }
    for (int v = 0; v < RADIX; v++)
        while (next[v] < end[v]) {
            uint8_t *here = records + next[v] * rs;
            uint8_t other = here[place];
            if (other == v) {
                next[v]++;
            } else {
                uint8_t *there = records + next[other]++ * rs;
                /* an address past the array is fetched, never read: the
                 * sum is made on an integer, where it is defined */
                FETCH((const void *)((uintptr_t)there + PREFETCH));
                swap_records(here, there, rs);
            }
        }
}

/* One pass over "count" records of "rs" bytes whose keys are equal
 * before byte "depth": puts them in groups by the first byte of the keys,
 * from "depth", where they are not all equal, and answers the place of
 * that byte in the key. A byte that every record has moves nothing.
 * Answers the key size when nothing is left to do: the keys are equal, or
 * the records were few and are now sorted by insertion. */
ALWAYS_INLINE size_t split(uint8_t *records, size_t count,
                           const struct layout *l, size_t depth, size_t rs)
{
    size_t counts[RADIX];
    for (; depth < l->key_size; depth++) {
        if (count <= SMALL) {
            insertion_sort(records, count, l, depth, rs);
            return l->key_size;
        }
        size_t place = l->key_offset + depth;
        count_values(records, count, rs, place, counts);
        if (counts[records[place]] != count) {
            move_to_groups(records, rs, place, counts);
            return depth;
        }
    }
    return l->key_size;
}

/* Sorts each group of the records of "rs" bytes that a pass made at
 * byte "depth", with "sort_group", from the next byte.
 *
 * The frame of a sort holds no counts: the end of each group is found by
 * reading the byte of its records again, which the pass over the group
 * needs in the cache right after. This cost nothing that could be
 * measured, where 256 counts kept in each frame took 2 KB of stack for
 * each byte of the key. */
ALWAYS_INLINE void sort_groups(uint8_t *records, size_t count,
                               const struct layout *l, size_t depth, size_t rs,
                               void (*sort_group)(uint8_t *, size_t,
                                                  const struct layout *,
                                                  size_t))
{
    size_t place = l->key_offset + depth;
    size_t start = 0;
    while (start < count) {
        uint8_t value = records[start * rs + place];
        size_t end = start + 1;
        while (end < count && records[end * rs + place] == value)
            end++;
        if (end - start > 1)
            sort_group(records + start * rs, end - start, l, depth + 1);
        start = end;
    }
}

/*
 * The sort of records of the size RS, which is a constant or the
 * expression l->record_size: split_NAME makes one pass, and sort_NAME
 * sorts "count" records whose keys are equal before byte "depth".
 *
 * sort_NAME calls itself for each group, nested once for each byte of
 * the key at most, so its frame must stay small: split_NAME, which holds
 * the counts and the places of a pass, 6 KB, is kept out of it.
 */
#define SORT_OF_SIZE(NAME, RS)                                                \
    static NOINLINE size_t split_##NAME(uint8_t *records, size_t count,       \
                                        const struct layout *l, size_t depth) \
    {                                                                         \
        return split(records, count, l, depth, RS);                           \
    }                                                                         \
    static void sort_##NAME(uint8_t *records, size_t count,                   \
                            const struct layout *l, size_t depth)             \
    {                                                                         \
        depth = split_##NAME(records, count, l, depth);                       \
        if (depth < l->key_size)                                              \
            sort_groups(records, count, l, depth, RS, sort_##NAME);           \
    }

SORT_OF_SIZE(any, l->record_size)
SORT_OF_SIZE(8, 8)
SORT_OF_SIZE(12, 12)
SORT_OF_SIZE(16, 16)
SORT_OF_SIZE(20, 20)
SORT_OF_SIZE(24, 24)
SORT_OF_SIZE(28, 28)
SORT_OF_SIZE(32, 32)

int sediment_sort(void *records, size_t size, size_t record_size,
                         size_t key_offset, size_t key_size)
{
    if (record_size == 0 || key_offset > record_size ||
        key_size > record_size - key_offset ||
        key_size > SEDIMENT_SORT_MAX_KEY)
        return SEDIMENT_SORT_BAD_LAYOUT;
    if (size % record_size != 0)
        return SEDIMENT_SORT_PARTIAL_RECORD;
    if (size == 0 || key_size == 0)
        return SEDIMENT_SORT_OK;
    struct layout l = {record_size, key_offset, key_size};
    size_t count = size / record_size;
    switch (record_size) {
    case 8: sort_8(records, count, &l, 0); break;
    case 12: sort_12(records, count, &l, 0); break;
    case 16: sort_16(records, count, &l, 0); break;
    case 20: sort_20(records, count, &l, 0); break;
    case 24: sort_24(records, count, &l, 0); break;
    case 28: sort_28(records, count, &l, 0); break;
    case 32: sort_32(records, count, &l, 0); break;
    default: sort_any(records, count, &l, 0); break;
    }
    return SEDIMENT_SORT_OK;
}
