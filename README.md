# lmdb

![](https://img.shields.io/badge/license-MIT-brightgreen)

Minimal Haskell bindings to [LMDB][lmdb] (Lightning Memory-Mapped
Database), an embedded ACID key-value store. LMDB is single-writer,
zero-copy on reads, MMAP-backed, and has no server process; this
library exposes just enough of its C API to use it as a persistent
key-value blob store.

Links against the system `liblmdb` via `pkg-config`. The bundled
`flake.nix` provides one via `pkgs.lmdb`.

## Usage

A sample GHCi session:

```
  > :set -XOverloadedStrings
  > import qualified Database.LMDB as L
  >
  > -- open an environment + dbi, write a value, read it back
  > L.withEnv "/tmp/mydb" L.defaultEnvFlags { L.envNoSubdir = True } $ \env -> do
  >   L.withWriteTxn env $ \txn -> do
  >     dbi <- L.openDbi txn Nothing True
  >     L.put txn dbi "hello" "world"
  >   L.withReadTxn env $ \txn -> do
  >     dbi <- L.openDbi txn Nothing False
  >     L.get txn dbi "hello"
  Just "world"
```

Read-only transactions and read-write transactions are distinguished
at the type level via a phantom parameter, so writing from a read-only
transaction is a compile-time error.

## Documentation

Haddocks are exported from the `Database.LMDB` module.

[lmdb]: https://www.symas.com/lmdb
