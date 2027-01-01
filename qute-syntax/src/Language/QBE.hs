-- SPDX-FileCopyrightText: 2025 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

-- | This module provides top-level definitions for representing programs
-- written in the [QBE](https://c9x.me/compile/) intermediate representation.
module Language.QBE
  ( -- * Parsing
    Program,
    Definition (..),
    qbeProg,

    -- * Introspection
    localDefs,
    typeDefs,
    globalFuncs,
    findEntry,

    -- * Utility Functions
    ExecError (..),
    Language.QBE.parse,
    parseAndFind,
    blkList,
  )
where

import Control.Monad.Catch (Exception, MonadThrow, throwM)
import Data.List (find)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromJust, mapMaybe)
import Language.QBE.Parser (dataDef, fileDef, funcDef, skipInitComments, typeDef)
import Language.QBE.Types qualified as QBE
import Text.ParserCombinators.Parsec
  ( ParseError,
    Parser,
    SourceName,
    choice,
    eof,
    many,
    parse,
    try,
  )

-- | A QBE program consists of a sequence of definitions. Four types of objects
-- can be defined: aggregate types, data, functions, and debugging information.
--
-- See also: The corresponding section of the [QBE specification](https://c9x.me/compile/doc/il-v1.2.html#Definitions).
data Definition
  = -- | Definition of data (e.g. a string).
    DefData QBE.DataDef
  | -- | Definition of an aggregate data type.
    DefType QBE.TypeDef
  | -- | Definition of a function.
    DefFunc QBE.FuncDef
  | -- | Definition of a debug file.
    DefFile String
  deriving (Eq, Show)

parseDef :: Parser Definition
parseDef =
  choice
    [ DefType <$> typeDef,
      -- Need to try funcDef as both funcDef and
      -- dataDef start with a linkage definition.
      --
      -- TODO: Try parsing linkage then funcDef <|> dataDef.
      DefData <$> try dataDef,
      DefFunc <$> funcDef,
      DefFile <$> fileDef
    ]

-- | A parsed QBE program, represented as a list of 'Definition' values.
type Program = [Definition]

-- | Parse a QBE 'Program'.
qbeProg :: Parser Program
qbeProg = skipInitComments *> many parseDef <* eof

-- | Wrapper to parse a QBE program using 'Text.ParserCombinators.Parsec.parse'.
parse :: SourceName -> String -> Either ParseError Program
parse = Text.ParserCombinators.Parsec.parse qbeProg

-- | Utility function to obtain all functions defined in a QBE 'Program'.
globalFuncs :: Program -> [QBE.FuncDef]
globalFuncs = mapMaybe globalFuncs'
  where
    globalFuncs' :: Definition -> Maybe QBE.FuncDef
    globalFuncs' (DefFunc f) = Just f
    globalFuncs' _ = Nothing

-- | Returns all non-exported data and function definitions of a 'Program'.
localDefs :: Program -> [QBE.GlobalIdent]
localDefs = mapMaybe go
  where
    isGlobal :: [QBE.Linkage] -> Bool
    isGlobal = elem QBE.LExport

    go :: Definition -> Maybe QBE.GlobalIdent
    go (DefData dd)
      | isGlobal (QBE.linkage dd) = Nothing
      | otherwise = Just (QBE.name dd)
    go (DefFunc fd)
      | isGlobal (QBE.fLinkage fd) = Nothing
      | otherwise = Just (QBE.fName fd)
    go _ = Nothing

-- | Returns all defined types of a 'Program'.
typeDefs :: Program -> [QBE.UserIdent]
typeDefs = mapMaybe go
  where
    go :: Definition -> Maybe QBE.UserIdent
    go (DefType ty) = Just $ QBE.aggName ty
    go _ = Nothing

------------------------------------------------------------------------

blkList' :: Map QBE.BlockIdent QBE.Block -> QBE.FuncDef -> QBE.Block -> Map QBE.BlockIdent QBE.Block
blkList' visited func blk
  | QBE.label blk `Map.member` visited = visited
  | otherwise =
      case QBE.term blk of
        QBE.Jump nxt ->
          let nxtBlk = getBlock nxt
           in blkList' (markVisit blk) func nxtBlk
        QBE.Jnz _ ifT ifF ->
          let ifTBlk = getBlock ifT
              ifFBlk = getBlock ifF
           in blkList'
                (blkList' (markVisit blk) func ifTBlk)
                func
                ifFBlk
        _ -> markVisit blk
  where
    markVisit :: QBE.Block -> Map QBE.BlockIdent QBE.Block
    markVisit b = Map.insert (QBE.label b) b visited

    getBlock :: QBE.BlockIdent -> QBE.Block
    getBlock = fromJust . (`Map.lookup` QBE.fBlock func)

-- | List of all 'QBE.Block' reachable from the 'QBE.fEntry' of the 'QBE.FuncDef'.
-- The 'QBE.fEntry' is guaranteed to be the first element of the returned list.
blkList :: QBE.FuncDef -> [QBE.Block]
blkList func =
  let entry = QBE.fEntry func
   in entry : Map.elems (blkList' Map.empty func entry)

------------------------------------------------------------------------

-- | Custom 'Exception' used for error handling in 'parseAndFind'.
data ExecError
  = -- | The input is not a valid QBE program.
    ESyntaxError ParseError
  | -- | The given entry function is not defined in the QBE program.
    EUnknownEntry QBE.GlobalIdent
  deriving (Show)

instance Exception ExecError

-- | Utility function for finding an entry function in a 'Program'. Performs
-- error handling via 'ExecError' within a 'MonadThrow' context.
findEntry :: (MonadThrow m) => QBE.GlobalIdent -> Program -> m QBE.FuncDef
findEntry ident prog = do
  let funcs = globalFuncs prog
  case find (\f -> QBE.fName f == ident) funcs of
    Just fn -> pure fn
    Nothing -> throwM $ EUnknownEntry ident

-- | Utility function for the common task of parsing an input as a QBE
-- 'Program' and, within that program, finding the entry function. If the
-- function doesn't exist or a the input is invalid a 'ExecError' exception
-- is thrown.
parseAndFind ::
  (MonadThrow m) =>
  QBE.GlobalIdent ->
  String ->
  m (Program, QBE.FuncDef)
parseAndFind entryIdent input = do
  prog <- case Language.QBE.parse "" input of -- TODO: file name
    Right rt -> pure rt
    Left err -> throwM $ ESyntaxError err

  func <- findEntry entryIdent prog
  pure (prog, func)
