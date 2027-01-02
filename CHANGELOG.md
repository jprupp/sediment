# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/)
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## [0.1.0] - 2026-12-31

### Changed

- The blocks of the runs of a folder are compressed with zstd, each block alone.
  The runs of mainnet's addresses and coins take 59 % and 67 % of the space, and
  a lookup is still one read. The manifest is version 4. A folder of version 3
  opens, with no new build: each fold or join writes the new tier compressed. A
  program that knows only version 3 refuses the folder after that.
- `Sediment.Build` makes the checksums of its files as it writes them, and reads
  no file back.
- `Sediment.Build.addRunParts` has one thread that writes the parts in their
  order, beside the tasks that make them. A task no longer waits for the drive or
  for the part before its own. The parts that wait for that thread are in memory
  of the C heap, so they take no more than the memory that the caller gives.
- `Sediment.Build.addIndex` and `addIndexWith` take a count of tasks and the
  memory that they share, and build the index on those tasks
  (`Sediment.IndexParts`). The files have the same bytes as before, for any count
  of tasks and any memory. A part of an index takes a third of the memory it
  took, and an index of one part goes through a temporary file as well.
- `Sediment.Seeded.pokeKeyed128` writes the hash of 128 bits straight to memory.
- `Sediment.Drive.writeAt` names its place in the call of the system, so several
  threads can write through one descriptor.
- `closeBlockWriter` gives the checksum of the file with its table.
  `Sediment.Zstd.compressedAll`, of many blocks at once, replaces `compressed`.
- `joinAbove` counts the bytes of the file of the recent tier, compressed.
- `RunEntry` and `RunFile` have a `form`: `Plain` or `Zstd`. `RunFile` is of
  `Sediment.Blocks`, and `Sediment.Handle` gives it as before.

### Fixed

- A folder that was closed can be opened again at once, also while another thread
  of the process starts a program (`Sediment.Lock.releaseLock`). That program had a
  copy of the lock until it ran, and the folder was refused with `LockHeld`.
- `Sediment.Checksum.addBytes` copies the bytes that it keeps before it returns.
  It copied them at its next use, so memory freed or changed in between gave a
  wrong checksum. No caller before the index of several tasks did that.
- A run in writing no longer keeps about a byte of memory for each byte
  written: a run of 400 MB held 396 MiB, and now 4.
- The recent layer merges its segments from bytes to bytes, with no object of
  the heap for a record: a push that merges many blocks takes far less time.

### Added

- `Sediment.Build.addRunParts`: a run written from parts that several tasks make,
  compress and write at once (`Sediment.RunParts`), with its checksums made
  meanwhile. It reads as one of `addRun`.
- `Sediment.Checksum`: `noBytes`, `addBytes` and `checksumSoFar`, the checksum of a
  file that is being written. `Sediment.Run.movedKeys`: a piece of a table of
  first keys, for the place of its part in the file.
- `Sediment.HashIndex.cutRecords` and `buildPartInPlace`: the records and a part of
  a hash index made in memory of the caller, with no object of the heap for a
  record. `Sediment.Seeded.keyedWord` (`keyed` as a number) and
  `Sediment.Drive.startToDrive` serve them.
- Checksums: the manifest is version 3. Each file that is never changed once
  written (`.idx`, `.dir`, `.run`, `.keys`) has an XXH64 in the manifest
  (`Sediment.Checksum`), taken when the file is written. A fold or a join checks
  the old files it reads, and `Sediment.Verify.verify` checks a whole folder;
  nothing is checked on open or on a read. A mismatch stops with an error that
  names the file. Arrays, slots and the undo list have none. Folders of version
  2 are refused and must be built again. `xxhsum -H64 FILE` prints the same
  value.
- The pieces of a store for data that only grows, moved out of haskoin-indexer:
  arrays of fixed records (`Sediment.Array`), slots filled in place with their
  undo list (`Sediment.Slots`), sorted runs in blocks of 4 kB with a table of
  first keys (`Sediment.Run`), records sorted in memory (`Sediment.Packed`),
  the fold of a recent layer into its base and the join of the two
  (`Sediment.Settle`, `Sediment.Fold`, `Sediment.Join`), the first build of a
  folder in bulk (`Sediment.Build`), a text manifest (`Sediment.Manifest`),
  reads at a place from the page cache first (`Sediment.File`,
  `Sediment.CacheFirst`), several reads at once (`Sediment.Parallel`), durable
  writes (`Sediment.Drive`), the files and tasks of a build (`Sediment.Buckets`,
  `Sediment.Tasks`), a sort kernel in C (`Sediment.Sort`) and numbers of
  varying length (`Sediment.Vlq`).
- `Sediment.Slots`: slots with a stamp and a bound, for a store whose views
  read the file while a fold fills it: `readSlots` hides a slot whose stamp is
  empty or at or above the bound of the view; `growSlots` adds empty slots;
  `fillSteps` and `fillForFold` write the undo list of a fold (`UndoList`, its
  generation and the slots of each table), the fills and the sync, in that
  order, and refuse a stamp below the bound before the fold or not below the
  one it commits; `takeBack` sets back what a fold that did not commit filled,
  torn fills included, and cuts the file to the count of its manifest.
- `Sediment.HashIndex`: a hash index from a key to the few payloads whose
  fingerprints match, with a directory of buckets in memory. An index that
  grows gains buckets: `layoutFor` gives a small index a wider fingerprint
  (`knownBits`), so that a fold or a join can make it again from its own
  records with the buckets of its count.
- `Sediment.Seeded`: a random seed and SipHash-2-4 in Haskell (`keyed`: 8 bytes;
  `keyed128`: the 128-bit variant, 16 bytes), checked against
  the published outputs. `HashLayout` has a new field, `cut`: `AsIs` for keys
  that are hashes already, or `Seeded seed` to hash each key first, for keys
  that others can choose. A seeded index takes keys of any length.
- `Sediment.Manifest.Typed`: the manifest of a folder as a value, in version 3
  of the format (generation, seed, keep, step, arrays, slots with stamp and
  bound, indexes and runs by tier, tags), written and read on the line codec of
  `Sediment.Manifest`, with a reason for each refusal. `formatName` and
  `formatVersion` are the name and the version on the first line of each
  manifest that it writes, for a caller that tells an older folder from a newer
  one.
- `Sediment.Schema`: the tables of a folder (arrays, slots, indexes and runs
  with their `combine`), and `Step`, what one block adds to them.
- `Sediment.Recent`: the recent layer as an immutable value on the floor of the
  files. Segments of consecutive steps, each table one byte string of records
  sorted by key and step; the two newest merge when the newer covers at least
  as many steps. `push` (the next height only; it refuses a
  step that grows or fills a slots table and gives it no bound, a bound that
  falls, and a fill whose stamp is the empty one or is not from the bound before
  up to the step's), `rollback` (`TooDeep` below
  the floor), `takeOldest` (what a fold writes, combined per key), and reads of
  array records, slots, index candidates and run keys, combined older first.
- Reads of many keys: `finds` reads a list of keys of a run table at once.
  `prefixOfKey` and `candidatesAt` read a hash index in two steps, for a caller
  that hashes a key once; `readInto` reads into memory that the caller has;
  `firstRecordWhere` searches records of one size.
- `Sediment`, the handle of a folder (`Sediment.Handle` holds its insides, for
  the fold): `open` takes `writer.lock`, makes a new folder empty or refuses one
  of another version, keep or schema, or one that holds files of tables and no
  manifest (`NoManifest`; `create` of a build: `TablesThere`), and takes the folder back to its manifest
  (the undo list, the counts, the files that no manifest names); `push` and
  `rollback` publish a new view in one swap; `current` and `release` count the
  views of a manifest's files, which close with the last one, and `withView`,
  `withPushed` and `withRolledBack` let a view go also after an exception; a
  read of a view that was released throws; reads over the
  files and the layer through tables checked once by name. `Sediment.RunRecord`
  writes and reads the records of a sorted run.
- `Sediment.Build`: the first build of a folder from nothing. `create` takes
  `writer.lock` of a folder with no table; the caller writes the arrays and
  slots at `pathOf`, and `addRun` and `addIndex` take records from any number of
  threads and sort them in memory or through bucket files; `commit` writes the
  manifest, and the folder then opens with the handle; it refuses a bound above
  the empty stamp of its table. `seedOf` gives the seed
  of the seeded indexes; `abandon` gives up the build and lets go of the lock.
- `Sediment.Settle`: `maintain` folds the oldest steps of the layer to the
  files once it holds `keep + foldEvery`, down to `keep` (undo list, arrays and
  new slots, fills, new recent tiers, each synced, then the manifest's rename),
  else joins the recent tier of one table that passes `joinAbove` into its
  base, dropping the keys that are gone. Both read, merge
  and write a piece of 256 KiB of each tier at a time, so the memory they take
  does not grow with the tiers, but for the tables of first keys. Pushes and rollbacks go on during it;
  a rollback below a running fold is `TooDeep`; `close` waits for it. A handle
  whose manifest is not the one on the drive refuses upkeep until it is opened
  again. A read
  combines a run key's values from an empty value, so a key that is not there
  is one that is gone.
- `Sediment.Key`: a key compared with the keys inside a string of records, eight
  bytes at a time and without a slice for each.

### Removed

- `stack.yaml` and `flake.nix`: those of [jprupp/haskoin](https://github.com/jprupp/haskoin)
  build the package.
