{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Concurrent
  ( forkIO
  , isCurrentThreadBound
  , newEmptyMVar
  , putMVar
  , rtsSupportsBoundThreads
  , takeMVar
  , yield
  )
import qualified Control.Exception as E
import Control.Monad (forM, forM_, replicateM_)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.Map.Strict as Map
import qualified Database.LMDB as L
import System.Directory
  ( createDirectory
  , getTemporaryDirectory
  , removeDirectoryRecursive
  )
import System.FilePath ((</>))
import System.IO.Error (isAlreadyExistsError)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck as QC

main :: IO ()
main = defaultMain $ testGroup "ppad-lmdb"
  [ unitTests
  , propTests
  ]

-- helpers --------------------------------------------------------------------

-- | Run an action against a fresh temporary db directory. The
--   directory is unique to the call, so tests may run concurrently,
--   and is removed afterwards even if the action throws.
withTmpEnv :: L.EnvFlags -> (L.Env -> IO a) -> IO a
withTmpEnv envFlags k = do
  tmpRoot <- getTemporaryDirectory
  E.bracket (fresh tmpRoot (0 :: Int)) removeDirectoryRecursive $ \dir ->
    L.withEnv dir envFlags k
  where
    fresh root n = do
      let dir = root </> ("ppad-lmdb-test-" ++ show n)
      r <- E.try (createDirectory dir)
      case r of
        Right () -> pure dir
        Left e
          | isAlreadyExistsError e -> fresh root (n + 1)
          | otherwise              -> E.throwIO e

-- shared bigger map for tests
flags :: L.EnvFlags
flags = L.defaultEnvFlags
  { L.envMapSize = 64 * 1024 * 1024
  , L.envMaxDbs  = 4
  }

writeKV
  :: L.Env -> [(BS.ByteString, BS.ByteString)] -> IO ()
writeKV env kvs = L.withWriteTxn env $ \txn -> do
  dbi <- L.openDbi txn Nothing True
  forM_ kvs $ \(k, v) -> L.put txn dbi k v

readKey :: L.Env -> BS.ByteString -> IO (Maybe BS.ByteString)
readKey env k = L.withReadTxn env $ \txn -> do
  dbi <- L.openDbi txn Nothing False
  L.get txn dbi k

-- | Run each action in its own forkIO thread and wait for all of
--   them, rethrowing the first failure.
forkAll :: [IO ()] -> IO ()
forkAll acts = do
  dones <- forM acts $ \act -> do
    done <- newEmptyMVar
    _ <- forkIO $
      (E.try act :: IO (Either E.SomeException ())) >>= putMVar done
    pure done
  rs <- mapM takeMVar dones
  either E.throwIO pure (sequence_ rs)

-- unit tests -----------------------------------------------------------------

unitTests :: TestTree
unitTests = testGroup "unit"
  [ testCase "put then get roundtrip" $
      withTmpEnv flags $ \env -> do
        writeKV env [("hello", "world")]
        v <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          L.get txn dbi "hello"
        v @?= Just "world"

  , testCase "get on missing key returns Nothing" $
      withTmpEnv flags $ \env -> do
        writeKV env [("a", "1")]
        v <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          L.get txn dbi "absent"
        v @?= Nothing

  , testCase "del returns True only when key existed" $
      withTmpEnv flags $ \env -> do
        writeKV env [("a", "1"), ("b", "2")]
        (existed, repeated, missing) <- L.withWriteTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          e   <- L.del txn dbi "a"
          e2  <- L.del txn dbi "a"
          m   <- L.del txn dbi "never-existed"
          pure (e, e2, m)
        existed  @?= True
        repeated @?= False
        missing  @?= False

  , testCase "write txn aborted on exception" $
      withTmpEnv flags $ \env -> do
        -- attempt that throws after a write
        let attempt = L.withWriteTxn env $ \txn -> do
              dbi <- L.openDbi txn Nothing True
              L.put txn dbi "k" "v"
              E.throwIO (userError "boom")
        r <- E.try attempt :: IO (Either IOError ())
        case r of
          Left _  -> pure ()
          Right _ -> assertFailure "expected the user error"
        -- key must not be visible to a fresh read txn
        v <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing True
          L.get txn dbi "k"
        v @?= Nothing

  , testCase "failed commit leaves env usable" $
      withTmpEnv flags { L.envMapSize = 1024 * 1024 } $ \env -> do
        -- a caught MapFull poisons the txn, so its commit must fail
        r <- E.try $ L.withWriteTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing True
          full <- E.try $ forM_ [0 :: Int ..] $ \i ->
            L.put txn dbi (BSC.pack (show i)) (BS.replicate 512 0)
          case full of
            Left L.LMDBMapFull -> pure ()
            _ -> assertFailure "expected LMDBMapFull"
        case r of
          Left (L.LMDBOther (-30782) _) -> pure () -- MDB_BAD_TXN
          _ -> assertFailure ("expected MDB_BAD_TXN, got " ++ show r)
        forM_ [1 :: Int .. 3] $ \_ -> writeKV env [("k", "v")]
        v <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          L.get txn dbi "k"
        v @?= Just "v"

  , testCase "dbi name is used exactly as given" $
      withTmpEnv flags $ \env -> do
        -- a slice: the bytes after it are not a NUL terminator
        L.withWriteTxn env $ \txn -> do
          _ <- L.openDbi txn (Just (BS.take 3 "foobar")) True
          pure ()
        r <- E.try $ L.withReadTxn env $ \txn ->
          L.openDbi txn (Just "foobar") False
        case r of
          Left L.LMDBNotFound -> pure ()
          _ -> assertFailure "opened a database that was never created"
        L.withReadTxn env $ \txn -> do
          _ <- L.openDbi txn (Just "foo") False
          pure ()

  , testCase "dbi name containing NUL is rejected" $
      withTmpEnv flags $ \env -> do
        r <- E.try $ L.withWriteTxn env $ \txn ->
          L.openDbi txn (Just "foo\0bar") True
        case r of
          Left (L.LMDBOther 22 _) -> pure () -- EINVAL
          _ -> assertFailure "expected EINVAL"

  , testCase "read txns nest" $
      withTmpEnv flags $ \env -> do
        writeKV env [("k", "v")]
        v <- L.withReadTxn env $ \_ -> readKey env "k"
        v @?= Just "v"

  , testCase "concurrent readers see their own snapshots" $
      withTmpEnv flags $ \env -> do
        writeKV env [("k", "old")]
        entered <- newEmptyMVar
        written <- newEmptyMVar
        seen    <- newEmptyMVar
        forkAll
          [ L.withReadTxn env $ \txn -> do
              dbi <- L.openDbi txn Nothing False
              putMVar entered ()
              takeMVar written
              L.get txn dbi "k" >>= putMVar seen
          , do takeMVar entered
               -- a second reader, while the first is live
               old <- readKey env "k"
               old @?= Just "old"
               writeKV env [("k", "new")]
               putMVar written ()
          ]
        stale <- takeMVar seen
        stale @?= Just "old"
        fresh <- readKey env "k"
        fresh @?= Just "new"

  , testCase "concurrent writers serialize" $
      withTmpEnv flags { L.envNoSync = True } $ \env -> do
        let bump = L.withWriteTxn env $ \txn -> do
              dbi <- L.openDbi txn Nothing True
              n <- maybe 0 (maybe 0 fst . BSC.readInt)
                     <$> L.get txn dbi "n"
              yield -- invite another writer in mid-txn
              L.put txn dbi "n" (BSC.pack (show (n + 1)))
        forkAll (replicate 8 (replicateM_ 50 bump))
        n <- readKey env "n"
        n @?= Just "400"

  , testCase "write txns run bound where the RTS allows" $
      withTmpEnv flags $ \env -> do
        bound <- newEmptyMVar
        forkAll
          [ L.withWriteTxn env (\_ -> isCurrentThreadBound)
              >>= putMVar bound ]
        b <- takeMVar bound
        b @?= rtsSupportsBoundThreads

  , testCase "cursor walks keys in ascending order" $
      withTmpEnv flags $ \env -> do
        let kvs = [ (BSC.pack [c], BSC.pack [c])
                  | c <- "abcdefghij" ]
        writeKV env kvs
        seen <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          L.withCursor txn dbi (cursorWalk [])
        seen @?= kvs

  , testCase "cursorSeek lands on first >= key" $
      withTmpEnv flags $ \env -> do
        writeKV env [ ("a","1"), ("c","3"), ("e","5") ]
        r <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          L.withCursor txn dbi $ \cur ->
            L.cursorSeek cur "b"
        r @?= Just ("c", "3")
  ]

-- walk a cursor, accumulating pairs from current position to end
cursorWalk
  :: [(BS.ByteString, BS.ByteString)]
  -> L.Cursor s
  -> IO [(BS.ByteString, BS.ByteString)]
cursorWalk acc cur = do
  step <- L.cursorFirst cur
  go (reverse acc) step
  where
    go ys Nothing      = pure (reverse ys)
    go ys (Just kv)    = do
      next <- L.cursorNext cur
      go (kv : ys) next

-- properties -----------------------------------------------------------------

newtype Key = Key BS.ByteString deriving Show
newtype Val = Val BS.ByteString deriving Show

-- LMDB rejects empty keys; restrict to non-empty bounded strings.
instance Arbitrary Key where
  arbitrary = do
    n <- QC.chooseInt (1, 32)
    Key . BS.pack <$> QC.vectorOf n QC.arbitrary

instance Arbitrary Val where
  arbitrary = do
    n <- QC.chooseInt (0, 64)
    Val . BS.pack <$> QC.vectorOf n QC.arbitrary

propTests :: TestTree
propTests = testGroup "props"
  [ QC.testProperty "put / get roundtrip" $ \(Key k) (Val v) ->
      QC.ioProperty $ withTmpEnv flags $ \env -> do
        writeKV env [(k, v)]
        got <- L.withReadTxn env $ \txn -> do
          dbi <- L.openDbi txn Nothing False
          L.get txn dbi k
        pure (got == Just v)

  , QC.testProperty "cursor enumerates Map.toAscList" $ \kvs0 ->
      let kvs = uniqueKeys [(k, v) | (Key k, Val v) <- kvs0]
      in  QC.ioProperty $ withTmpEnv flags $ \env -> do
            writeKV env kvs
            seen <- L.withReadTxn env $ \txn -> do
              dbi <- L.openDbi txn Nothing False
              L.withCursor txn dbi (cursorWalk [])
            pure (seen == Map.toAscList (Map.fromList kvs))
  ]

-- keep only the last write for each key, matching LMDB's overwrite
-- semantics under MDB_NOOVERWRITE-not-set
uniqueKeys
  :: [(BS.ByteString, BS.ByteString)]
  -> [(BS.ByteString, BS.ByteString)]
uniqueKeys = Map.toList . Map.fromList
