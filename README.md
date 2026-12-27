# sediment: a store for data that only grows, for Haskell

Sediment holds the pieces of a store for data that is mostly added and
seldom changed, such as the index of a block chain. It keeps the data in flat
files on the drive and a little of it in memory. There is no log to replay.
A writer adds records at the end of its files, folds a small recent layer
into a large sorted base now and then, and commits by renaming one text
file, the manifest. Words with a special meaning here (folder, step, layer, fold, join, manifest, view) are defined in "Words used".

It was moved out of [haskoin-indexer](https://github.com/jprupp/haskoin-indexer),
which serves the Bitcoin block chain from it. It knows nothing of Bitcoin.

## Words used

| Word | Meaning |
| --- | --- |
| folder | The directory that holds a whole store: its files, the manifest and `writer.lock`. One process at a time writes it. |
| step | What one block adds to the tables, numbered by its height and named by its hash. Steps arrive in order. |
| layer | The newest steps, in memory only. A push adds a step to it, a rollback takes steps off it. Nothing is written to the drive for either. |
| settled | In the files. The manifest names the newest settled step; the layer holds the steps above it. |
| fold | The upkeep that writes the oldest steps of the layer to the files, once the layer holds `keep + foldEvery` steps, so that `keep` stay. A reorganisation deeper than `keep` steps cannot be undone: build the store again. |
| join | The upkeep that merges the small recent tier of a keyed table into a new base, once the file of that tier passes `joinAbove` bytes. |
| table | A named set of records in a folder. There are four kinds: *arrays* (records of one size, only ever added), *slots* (records of one size, added empty and filled once), *indexes* (a key gives a few candidate records) and *runs* (records sorted by a key of one size). |
| tier | A keyed table (an index or a run) has two: a large *base*, written by the first build and by a join, and a small *recent* tier, written again by each fold. |
| generation | A number in the manifest that rises with each commit. The files of an index or a run carry the generation that wrote them, as in `txids.397.idx`. |
| undo list | The file `undo`, which a fold writes before it fills slots in place, so that a start after a crash can set those fills back to empty. |
| manifest | One text file that names the files in use and the settled step. Renaming a new one over the old is the only commit. |
| view | An unchanging picture: the files of one manifest and one value of the layer. A reader takes one, answers from it alone and lets it go. |
| stamp, bound | A slot is added empty and filled once, later, in place. A filled slot starts with a stamp that grows with age. A table of slots has a bound that only rises, and a view takes a slot as filled only if its stamp is below the bound of the view. A fold fills slots at or above the old bound, so no view sees a fill that did not commit. |

## The manifest

The file `manifest` in the folder is text: a first line `sediment-manifest 4`,
then one line for each fact, then a line `end`. A writer makes the next one as
`manifest.new`, syncs it and renames it over `manifest`. These lines are
written in this order (a reader takes them in any order):

| Line | Fields |
| --- | --- |
| `generation N` | The generation of the manifest. |
| `seed HEX` | 32 digits of lower-case hex: the secret seed of the seeded indexes. |
| `keep N` | The `keep` of the folder's options. A folder opened with another `keep` is refused. |
| `step HEIGHT HASH` | The settled step; left out for a folder with no step yet. |
| `array NAME FILE RECORD-SIZE COUNT` | An array. |
| `slots NAME FILE RECORD-SIZE stamp STAMP-SIZE COUNT bound BOUND` | A table of slots. |
| `index NAME TIER INDEX-FILE DIRECTORY-FILE BUCKET-BITS FINGERPRINT PAYLOAD COUNT INDEX-CHECKSUM DIRECTORY-CHECKSUM [seeded]` | One tier of an index. |
| `run NAME TIER FILE KEYS-FILE KEY-SIZE COUNT CHECKSUM KEYS-CHECKSUM [zstd]` | One tier of a run. The count is the bytes of its file; `zstd` says that its blocks are compressed. |
| `tag KEY VALUE` | A word that the user of the folder keeps with it. |

The file names are `NAME.arr`, `NAME.slt`, `NAME.G.idx` with `NAME.G.dir`, and
`NAME.G.run` with `NAME.G.keys`, where `G` is the generation. A name is made of
ASCII letters, digits, `-` and `_`. A manifest with no `end`, a missing
`generation`, `seed` or `keep` line, a line it does not know, a name twice or a
number out of its range is refused, as is a version that is neither 4 nor 3.

## Compressed runs

The records of a run are cut into blocks of at most 4,096 bytes, and each block
is compressed alone with zstd (level 1). The table of first keys, in memory, has
the offset of each compressed block, so a lookup is still one search in memory
and one read. On the runs of mainnet's addresses and coins the files take 59 %
and 67 % of the space. A lookup whose block is on the drive takes up to
a fifth longer (108 µs for 91 with the coins, 95 for 92 with the addresses); one
whose block is in memory takes 5 to 9 µs in place of 2 to 3.

A folder of version 3, whose runs are not compressed, opens and reads as
before. Its first fold or join writes the manifest as version 4, and each new
tier of a run compressed, so the base is compressed at its next join. A program
that knows only version 3 then refuses the folder.

## Checksums

A file that is never changed once written has an
XXH64 in the manifest, in 16 digits of lower-case hex:

```
index txids base txids.397.idx txids.397.dir 23 2 4 1468167077 91b1c4e80d2f7a36 0c5de2a9b8147f63 seeded
run addresses base addresses.397.run addresses.397.keys 16 104000000000 7af3082c5de1946b 28c9b7f0461ea3d5 zstd
```

An index has two checksums (`.idx` and `.dir`), a run has two (`.run` and
`.keys`).

- **Covered:** the `.idx`, `.dir`, `.run` and `.keys` files. The checksum is
  taken when the file is written. The first build (`Sediment.Build`) makes it of
  the bytes as it writes them; a fold or a join reads the new file once, before
  it is synced.
- **Not covered:** arrays and slots (a fold changes them in place), the undo
  list, and damage in memory before a file is written. A checksum finds a file
  that changed after it was written; it does not find a wrong value that was
  written.
- **Of what:** the bytes of the file, so of a run as it is compressed.
- **When it is checked:** before a fold or a join reads old files to write new
  ones, and by `Sediment.Verify.verify`, which can run beside a running
  program. Never when the folder is opened, and never when a read is answered.
- **A mismatch** stops the fold, the join or the command with an error that
  names the file. Nothing is repaired, retried or skipped. Build the folder
  again. The folder does not remember the damage: after a `FileDamaged` the
  program stops calling `maintain`, or it reads the same files again each time.
- **A fold or a join** checks what it then reads: the open files, and the tables
  in memory. It reads the records a second time to merge them, and that read is
  not checked.
- **Version 2 folders** are refused as another version. They must be built
  again; there is no migration.
- `xxhsum -H64 FILE` prints the same value as the manifest holds for FILE.

## After a crash

- **Safe:** everything up to the settled step. The manifest is written and
  synced after the files it names and renamed last, so it is whole whenever it
  exists. At the next `open` the folder is taken back to it: the fills of a
  fold that did not commit are set back to empty, the records it appended are
  cut off, and files that no manifest names are deleted.
- **Not kept:** the layer. A crash or a close loses the steps above the settled
  one. The caller reads `settled` after `open` and pushes them again from its
  own source, such as the block files of a node.
- **Not covered:** a folder changed by hand, one on a network file system, and a
  drive that loses writes it said it had synced. A file damaged later is found
  only by a checksum (see Checksums), not by `open`. `open` refuses a folder that
  holds table files and no manifest, and changes nothing in it.

## An example

One sorted run, `balances`, with a key of 8 bytes; of two values for a key, the
newer wins. The code below is compiled and run by `test/Sediment/ExampleSpec.hs`.

```haskell
import Sediment qualified as S

schema :: S.Schema
schema =
  S.Schema
    { S.arrays = [], S.slots = [], S.indexes = [],
      S.runs = [S.RunSpec {S.name = "balances", S.keySize = 8, S.combine = \_key _older newer -> newer}]
    }

options :: S.Options
options = S.Options {S.keep = 100, S.foldEvery = 144, S.joinAbove = 2 * 1024 * 1024 * 1024}

-- A step for block n that sets the value of one key.
step :: Word -> ByteString -> S.Step
step n value =
  S.Step
    { S.id = S.StepId {S.height = fromIntegral n, S.hash = "hash" <> value},
      S.appended = [], S.grown = [], S.fills = [], S.bounds = [],
      S.entries = [], S.records = [("balances", [("account1", value)])],
      S.tags = []
    }

example :: FilePath -> IO (Maybe ByteString)
example folder = do
  Right store <- S.open folder schema options
  Just balances <- pure (S.runTable store "balances")
  _ <- S.withPushed store (step 0 "ten") (const (pure ()))
  _ <- S.withPushed store (step 1 "twelve") (const (pure ()))
  _ <- S.maintain store -- folds or joins when due; here nothing is
  answer <- S.withView store (\view -> S.find view balances "account1")
  S.close store
  pure answer -- Just "twelve"
```

## The pieces

| Module | What it holds |
| --- | --- |
| `Sediment` | The handle of a folder, and the place to start: open with its recovery, push, rollback, views let go also after an exception, and reads that give the files' answer and the layer's over it, of one key (`find`), of many at once (`finds`) or of a range. `Sediment.Handle` holds its insides, for the fold. |
| `Sediment.RunRecord` | A record of a sorted run: its key, the length of its value and the value; an empty value is a key that is gone. |
| `Sediment.Array` | Records of a fixed size, the record at number N at N × size. |
| `Sediment.Slots` | Slots of a fixed size filled once in place. Each starts with a stamp, and a view sees only the slots stamped below its bound. The undo list, written before the fills, lets a start after a crash take back what a fold did not commit. |
| `Sediment.HashIndex` | A hash index: a key gives the few payloads whose fingerprints (2 bytes in a large index, more in a small one) match in its bucket. The directory of the buckets stays in memory. |
| `Sediment.Seeded` | SipHash-2-4 under a random seed, in Haskell (`keyed`, and `keyed128` with 128 bits of output): keys that others can choose go through it before an index cuts them (`Seeded` in `HashIndex`). |
| `Sediment.Run` | A sorted run: records that start with a key of one size, in blocks of 4 kB at most, and the first key of each block in memory, so that a key takes one read. |
| `Sediment.Blocks` | The file of a run: its blocks compressed, read and written. |
| `Sediment.RunParts` | The files of a run made by several tasks at once, each a part of its records, and written in order by one thread, with the checksums made meanwhile. |
| `Sediment.IndexParts` | The file of a hash index written by several tasks at once, from files of its records in any order, within a given memory. |
| `Sediment.Zstd` | One block compressed with zstd, and read back, with contexts that are used again. |
| `Sediment.Key` | A key compared with the keys inside a string of records, eight bytes at a time, and the search of sorted records for a key. |
| `Sediment.Packed` | Records of one size sorted in memory: the tip layer of haskoin-indexer, which is not the recent layer of the handle. |
| `Sediment.Schema` | The tables of a folder (arrays, slots, indexes, runs with their `combine`) and the `Step` that one block adds to them. |
| `Sediment.Recent` | The recent layer: the steps above the settled ones as one immutable value, in segments of sorted records merged by size; push, rollback, take-oldest for a fold, and reads that combine the few records of a key. |
| `Sediment.Settle` | `maintain`: the fold of the oldest steps into the files, and the join of a recent tier into its base. |
| `Sediment.Fold` | What a fold shares with any store: a recent run written again from the one before it, and the removal of files that no manifest names. |
| `Sediment.Join` | What a join of a run needs: the base and the recent tier cut at the same keys, and the parts merged by several threads. |
| `Sediment.Manifest` | The manifest: lines of words, a version, and the checks of its lines. Its rename is the commit. |
| `Sediment.Manifest.Typed` | The manifest of a folder as a value, version 4: generation, seed, step, and every array, slots table, index and run with its files, counts and checksums. |
| `Sediment.Checksum` | XXH64 of a file, read in pieces (about 1 MiB of memory), or of bytes added as they are written. |
| `Sediment.Verify` | `verify`: checks every checksummed file of a folder against its manifest. `checkFile` checks one. |
| `Sediment.File`, `Sediment.CacheFirst` | Files read at a place with `pread`, from the page cache first and from the drive only when needed. Never `mmap`. |
| `Sediment.Parallel` | Many reads at once, with the reads already in memory done in the thread of the caller. |
| `Sediment.Drive` | Durable writes, renames and syncs. |
| `Sediment.Build` | The first build of a folder from nothing, in bulk, with its threads (`addRunParts` for a large run, `addIndex` for an index); `commit` writes the manifest. |
| `Sediment.Buckets`, `Sediment.Tasks` | The bucket files and the worker threads of a build. |
| `Sediment.Lock`, `Sediment.Names` | `writer.lock` of the one writer, and the names of the files of a folder. |
| `Sediment.Sort` | A sort of fixed-size records by a key at an offset, in C. |
| `Sediment.Vlq` | Numbers of varying length. |

All of it is plain `IO`; a failure is a value (`Either`) or an exception that
says which file and why.

## Building

The `stack.yaml` and the Nix flake that build this package are in
[jprupp/haskoin](https://github.com/jprupp/haskoin), which has every package of the
project as a submodule, this one in `repos/sediment`. In a clone of it:

```sh
stack test sediment                                       # build and test with Stack
nix build '.?submodules=1#sediment'                       # the library
nix build '.?submodules=1#checks.x86_64-linux.sediment'   # the same, with its tests run in Nix's sandbox
nix develop '.?submodules=1#sediment'                     # a shell with GHC and the dependencies
```

[haskell-dev](https://github.com/jprupp/tools) is the everyday tool: in the folder of this package, `haskell-dev build`,
`haskell-dev test` and `haskell-dev docs` run Cabal in that shell, compiling only what changed; `--stack` runs one of
them with Stack instead.

Nix sees only files that git knows: `git add -N` a new file before building. The flake names the project's binary
cache, `https://packages.haskoin.com/nix`; Nix uses it for a user it trusts, or with `--accept-flake-config`.

## Licence

MIT; see `LICENSE`.
