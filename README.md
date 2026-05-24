# ppad-lmdb

[![](https://img.shields.io/hackage/v/ppad-lmdb?color=blue)](https://hackage.haskell.org/package/ppad-lmdb)
![](https://img.shields.io/badge/license-MIT-brightgreen)
[![](https://img.shields.io/badge/haddock-lmdb-lightblue)](https://docs.ppad.tech/lmdb)

Minimal Haskell bindings to [LMDB][lmdb] (Lightning Memory-Mapped
Database), an embedded ACID key-value store. LMDB is single-writer,
zero-copy on reads, MMAP-backed, and has no server process; this
library exposes just enough of its C API to use it as a persistent
key-value blob store.

The upstream LMDB C source is vendored under `cbits/` at release
`LMDB_0.9.33`; no external `liblmdb` is required.

## Usage

A sample GHCi session:

```
  > :set -XOverloadedStrings
  > import qualified Database.LMDB as L
  >
  > -- open an environment + dbi, write a value, read it back
  > let flags = L.defaultEnvFlags { L.envNoSubdir = True }
  > L.withEnv "/tmp/mydb" flags $ \env -> do
  >   L.withWriteTxn env $ \txn -> do
  >     dbi <- L.openDbi txn Nothing True
  >     L.put txn dbi "hello" "world"
  >   L.withReadTxn env $ \txn -> do
  >     dbi <- L.openDbi txn Nothing False
  >     L.get txn dbi "hello"
  Just "world"
```

Read-only and read-write transactions are distinguished at the type
level via a phantom parameter, so writing from a read-only transaction
is a compile-time error.

## Documentation

Haddocks (API documentation, etc.) are hosted at
[docs.ppad.tech/lmdb](https://docs.ppad.tech/lmdb).

## Development

You'll require [Nix][nixos] with [flake][flake] support enabled. Enter a
development shell with:

```
$ nix develop
```

Then do e.g.:

```
$ cabal repl ppad-lmdb
```

to get a REPL for the main library.

[lmdb]: https://www.symas.com/lmdb
[nixos]: https://nixos.org/
[flake]: https://nixos.org/manual/nix/unstable/command-ref/new-cli/nix3-flake.html
