-- SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

module Util where

import Control.Exception (throwIO)
import Data.Archive (Object, parseObjs, qbeArchive)
import Language.QBE (Program)
import System.FilePath ((</>))
import Text.Parsec.ByteString (parseFromFile)

readArchive :: FilePath -> IO [Object]
readArchive fileName = do
  ar <- parseFromFile parseObjs $ "test" </> "testdata" </> fileName
  case ar of
    Right objs -> pure objs
    Left err -> throwIO err

parseArchive :: FilePath -> IO [Program]
parseArchive fileName =
  qbeArchive ("test" </> "testdata" </> fileName)
