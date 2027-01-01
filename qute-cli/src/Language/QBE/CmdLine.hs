-- SPDX-FileCopyrightText: 2024 University of Bremen
-- SPDX-FileCopyrightText: 2025-2027 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: MIT AND GPL-3.0-only

module Language.QBE.CmdLine
  ( BasicArgs (..),
    basicArgs,
    loadProg,
  )
where

import Control.Exception (throwIO)
import Data.Archive (isArchive, qbeArchive)
import Data.List (find, singleton)
import Language.QBE (ExecError (EUnknownEntry), Program, globalFuncs, qbeProg)
import Language.QBE.Linker (link)
import Language.QBE.Simulator.Memory qualified as MEM
import Language.QBE.Types qualified as QBE
import Options.Applicative qualified as OPT
import Text.Parsec.String (parseFromFile)

-- | t'BasicArgs' can be combined/extended with additional parsers using
-- the '<*>' applicative operator provided by "Options.Applicative".
data BasicArgs = BasicArgs
  { -- | Start address of the general-purpose memory.
    optMemStart :: MEM.Address,
    -- | Size of the memory in bytes.
    optMemSize :: MEM.Size,
    -- | Do not zero-initialize the memory.
    optMemUndef :: Bool,
    -- | Path to an .ar archive to preload.
    optQBEArchive :: Maybe FilePath,
    -- | Path to the QBE input file.
    optQBEFile :: FilePath
  }

-- | "Options.Applicative" parser for t'BasicArgs'.
basicArgs :: OPT.Parser BasicArgs
basicArgs =
  BasicArgs
    <$> OPT.option
      OPT.auto
      ( OPT.long "memory-start"
          <> OPT.short 'm'
          <> OPT.value 0x10000
      )
    <*> OPT.option
      OPT.auto
      ( OPT.long "memory-size"
          <> OPT.short 's'
          <> OPT.value (1024 * 1024) -- 1 MB RAM
          <> OPT.help "Size of the memory region"
      )
    <*> OPT.switch
      ( OPT.long "memory-uninitialized"
          <> OPT.help "Do not zero-initialize the memory"
      )
    <*> OPT.optional
      ( OPT.strOption
          ( OPT.long "preload"
              <> OPT.short 'p'
              <> OPT.metavar "FILE"
              <> OPT.help "Preload the given .ar archive consisting of QBE files"
          )
      )
    <*> OPT.argument OPT.str (OPT.metavar "FILE")

------------------------------------------------------------------------

-- | Name of the entry function.
entryFunc :: QBE.GlobalIdent
entryFunc = QBE.GlobalIdent "main"

getProgs :: FilePath -> IO [Program]
getProgs filePath = do
  isAr <- isArchive filePath
  if isAr
    then qbeArchive filePath
    else singleton <$> parseFromFile' qbeProg filePath
  where
    -- TODO: Move this elsewhere.
    parseFromFile' fp p = do
      mr <- parseFromFile fp p
      case mr of
        Right r -> pure r
        Left err -> throwIO err

-- | Load the program specified in 'BasicArgs'. Returns the
-- loaded 'Program' and the entry function. The program can
-- either be a single QBE file or an archive of QBE files.
loadProg :: BasicArgs -> IO (Program, QBE.FuncDef)
loadProg opts = do
  progs <- getProgs $ optQBEFile opts
  withPreload <-
    case optQBEArchive opts of
      Nothing -> pure progs
      Just ar -> (progs ++) <$> qbeArchive ar

  let linked = link withPreload
      gfuncs = globalFuncs linked
      mainFn = find (\f -> QBE.fName f == entryFunc) gfuncs
   in case mainFn of
        Nothing -> throwIO $ EUnknownEntry entryFunc
        Just fn -> pure (linked, fn)
