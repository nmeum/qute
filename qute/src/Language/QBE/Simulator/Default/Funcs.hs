-- SPDX-FileCopyrightText: 2025 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

-- | This module provides an [environment model](https://arxiv.org/pdf/1610.00502#page=15)
-- for interacting with the environment in which the software is executed. Qute assumes a
-- POSIX-like environment, thus this module provides /simulated functions/ for such a model
-- (i.e., simulated functions for POSIX-like system calls). Currently, the following
-- simulated functions are provided:
--
-- 1. @qute_exit@ for @exit(2)@
-- 2. @qute_read@ for @read(2)@
-- 3. @qute_write@ for @write(2)@
--
-- At the moment, @qute_read@ and @qute_write@ are limited to interactions with stdin, stdout,
-- and stderr. A more sophisticated environment modell is work-in-progress. The mid-term
-- goal is to support all system calls required by the [simple-cc](https://www.simple-cc.org/)
-- libc (see @[syscall.h](https://git.simple-cc.org/scc/file/src/libc/syscall.h.html)@). A
-- fork of simple-cc with a preliminary Qute integration is available in a
-- [seperate repository](https://git.8pit.net/scc/).
module Language.QBE.Simulator.Default.Funcs (simFuncs) where

import Control.Monad.Error.Class (throwError)
import Control.Monad.IO.Class (MonadIO, liftIO)
import Data.Array (Array, bounds, listArray, (!))
import Data.Bits ((.&.))
import Data.ByteString.Lazy qualified as B
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Word (Word32, Word64)
import Language.QBE.Simulator.ABI.C (charRepr, readArray, writeBuffer)
import Language.QBE.Simulator.ABI.Errno qualified as ERR
import Language.QBE.Simulator.ABI.POSIX qualified as POSIX
import Language.QBE.Simulator.Error (EvalError (FuncArgsMismatch))
import Language.QBE.Simulator.Expression qualified as E
import Language.QBE.Simulator.State (Simulator, toAddress)
import Language.QBE.Types qualified as QBE
import System.Exit (ExitCode (ExitFailure), exitWith)
import System.IO (Handle, stderr, stdin, stdout)

mkErrno :: (E.ValueRepr v) => ERR.Errno -> v
mkErrno err =
  E.fromLit (QBE.Base QBE.Long) $
    -(fromIntegral $ ERR.errno err)

fromByteString :: (E.ValueRepr v) => B.ByteString -> [v]
fromByteString = map (E.fromLit QBE.Byte . fromIntegral) . B.unpack

toByteString :: (E.ValueRepr v) => [v] -> B.ByteString
toByteString = B.pack . map (fromIntegral . E.toWord64)

readArray' :: (Simulator m v, E.ValueRepr v) => v -> QBE.LoadType -> v -> m [v]
readArray' startPtr elemTy size = do
  startAddr <- toAddress startPtr
  readArray startAddr elemTy $ E.toWord64 size

writeBuffer' :: (Simulator m v, E.ValueRepr v) => v -> [v] -> m ()
writeBuffer' startPtr elems = do
  startAddr <- toAddress startPtr
  writeBuffer startAddr elems

------------------------------------------------------------------------

data FileEntry
  = FileEntry
  { fdFlags :: Word32,
    -- TODO: Use a polymoprh representation for `fdHandle` which is
    -- parameterized over a `ValueRepr` to allow an implementation
    -- of custom file-like objects.
    fdHandle :: Handle
  }

isWritable :: FileEntry -> Bool
isWritable FileEntry {fdFlags = flags} =
  flags .&. POSIX.oWRONLY /= 0

isReadable :: FileEntry -> Bool
isReadable FileEntry {fdFlags = flags} =
  flags == POSIX.oRDONLY || flags == POSIX.oRDWR

writeEntry :: (MonadIO m, E.ValueRepr v) => FileEntry -> [v] -> m (Maybe Word64)
writeEntry entry bytes
  | isWritable entry = do
      let bs = toByteString bytes
      liftIO $ B.hPut (fdHandle entry) bs
      pure $ Just (fromIntegral $ B.length bs)
  | otherwise = pure Nothing

readEntry :: (MonadIO m, E.ValueRepr v) => FileEntry -> Int -> m (Maybe [v])
readEntry entry num
  | isReadable entry = do
      bs <- liftIO $ B.hGet (fdHandle entry) num
      pure $ Just (fromByteString bs)
  | otherwise = pure Nothing

------------------------------------------------------------------------

-- TODO: Track open files in the Simulator Env to allow opening files.
openFiles :: Array Int FileEntry
openFiles =
  listArray
    (0, 2)
    [ FileEntry POSIX.oRDONLY stdin,
      FileEntry POSIX.oWRONLY stdout,
      FileEntry POSIX.oWRONLY stderr
    ]

getFile :: Int -> Maybe FileEntry
getFile fd =
  let (_, fdMax) = bounds openFiles
   in if fd > fdMax
        then Nothing
        else Just $ openFiles ! fd

------------------------------------------------------------------------

sysWrite :: (MonadIO m, E.ValueRepr v, Simulator m v) => QBE.GlobalIdent -> [v] -> m (Maybe v)
sysWrite _ [fd, arrayPtr, size] = do
  case getFile (fromIntegral $ E.toWord64 fd) of
    Nothing -> pure $ Just (mkErrno ERR.EBADF)
    Just fe -> do
      bArray <- readArray' arrayPtr charRepr size
      retVal <- writeEntry fe bArray
      pure $ case retVal of
        Nothing -> Just $ mkErrno ERR.EIO
        Just nb -> Just $ E.fromLit (QBE.Base QBE.Word) nb
sysWrite ident _ = throwError $ FuncArgsMismatch ident

sysRead :: (MonadIO m, E.ValueRepr v, Simulator m v) => QBE.GlobalIdent -> [v] -> m (Maybe v)
sysRead _ [fd, bufPtr, bufSize] = do
  case getFile (fromIntegral $ E.toWord64 fd) of
    Nothing -> pure $ Just (mkErrno ERR.EBADF)
    Just fe -> do
      retVal <- readEntry fe (fromIntegral $ E.toWord64 bufSize)
      case retVal of
        Nothing -> pure $ Just (mkErrno ERR.EIO)
        Just nb -> do
          writeBuffer' bufPtr nb
          let nread = fromIntegral (length nb)
           in pure $ Just (E.fromLit (QBE.Base QBE.Word) nread)
sysRead ident _ = throwError $ FuncArgsMismatch ident

sysExit :: (MonadIO m, E.ValueRepr v, Simulator m v) => QBE.GlobalIdent -> [v] -> m (Maybe v)
sysExit _ [status] =
  let code = fromIntegral $ E.toWord64 status
   in liftIO $ exitWith (ExitFailure code)
sysExit ident _ = throwError $ FuncArgsMismatch ident

------------------------------------------------------------------------

-- | Provides an implementation of the aforementioned functions as /simulated functions/.
simFuncs :: (MonadIO m, E.ValueRepr v, Simulator m v) => Map QBE.GlobalIdent ([v] -> m (Maybe v))
simFuncs =
  let mkFunc ident func = (ident, func ident)
   in Map.fromList
        [ mkFunc (QBE.GlobalIdent "qute_exit") sysExit,
          mkFunc (QBE.GlobalIdent "qute_read") sysRead,
          mkFunc (QBE.GlobalIdent "qute_write") sysWrite
        ]
