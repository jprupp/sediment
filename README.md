# sediment: a store for data that only grows, for Haskell

Sediment holds the pieces of a store for data that is mostly added and
seldom changed, such as the index of a block chain. It keeps the data in flat
files on the drive and a little of it in memory. There is no log, no
compaction and no background thread: a writer adds records at the end of its
files, folds a small recent layer into a large sorted base now and then, and
commits by renaming one text file, the manifest.

It was moved out of [haskoin-indexer](https://github.com/jprupp/haskoin-indexer),
which serves the Bitcoin block chain from it. It knows nothing of Bitcoin.

## The pieces

| Module | What it holds |
| --- | --- |
| `Sediment` | The handle of a folder: open with its recovery, push, rollback, views let go also after an exception, and reads that give the files' answer and the layer's over it. `Sediment.Handle` holds its insides, for the fold. |
| `Sediment.RunRecord` | A record of a sorted run: its key, the length of its value and the value; an empty value is a key that is gone. |
| `Sediment.Array` | Records of a fixed size, the record at number N at N × size. |
| `Sediment.Slots` | Slots of a fixed size filled once in place. Each starts with a stamp, and a view sees only the slots stamped below its bound. The undo list written before the fills lets a start after a crash take back what a fold did not commit. |
| `Sediment.HashIndex` | A hash index: a key gives the few payloads whose 2-byte fingerprints match in its bucket. The directory of the buckets stays in memory. |
| `Sediment.Seeded` | SipHash-2-4 under a random seed, in Haskell (`keyed`, and `keyed128` with 128 bits of output): keys that others can choose go through it before an index cuts them (`Seeded` in `HashIndex`). |
| `Sediment.Run` | A sorted run: fixed-size records in blocks of 4 kB, and the first key of each block in memory, so that a key takes one read. |
| `Sediment.Packed` | Records of one size sorted in memory, for the tip layer of haskoin-indexer. |
| `Sediment.Schema` | The tables of a folder (arrays, slots, indexes, runs with their `combine`) and the `Step` that one block adds to them. |
| `Sediment.Recent` | The recent layer: the steps above the settled ones as one immutable value, in segments of sorted records merged by size; push, rollback, take-oldest for a fold, and reads that combine the few records of a key. |
| `Sediment.Fold` | The fold of the recent layer into the base, and the removal of files that no manifest names. |
| `Sediment.Join` | Reads of the spans of keys across the base and the recent layer. |
| `Sediment.Manifest` | The manifest: lines of words, a version, and the checks of its lines. Its rename is the commit. |
| `Sediment.Manifest.Typed` | The manifest of a folder as a value, version 2: generation, seed, step, and every array, slots table, index and run with its files and counts. |
| `Sediment.File`, `Sediment.CacheFirst` | Files read at a place with `pread`, from the page cache first and from the drive only when needed. Never `mmap`. |
| `Sediment.Parallel` | Many reads at once, with the reads already in memory done in the thread of the caller. |
| `Sediment.Drive` | Durable writes, renames and syncs. |
| `Sediment.Buckets`, `Sediment.Tasks` | The bucket files and the worker threads of a build. |
| `Sediment.Sort` | A sort of fixed-size records by a key at an offset, in C. |
| `Sediment.Vlq` | Numbers of varying length. |

All of it is plain `IO`; a failure is a value (`Either`) or an exception that
says which file and why.

## Building

    stack build
    stack test

or, with Nix, `nix develop` and then `haskell-dev test`.

## Licence

MIT; see `LICENSE`.
