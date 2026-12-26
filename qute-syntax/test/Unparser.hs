-- SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

module Unparser (mkUnparser) where

import Language.QBE (qbeProg)
import Language.QBE.PrettyPrinter ()
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit
import Text.Parsec.String (parseFromFile)
import Text.ParserCombinators.Parsec (parse)
import Text.PrettyPrint.HughesPJClass (Pretty (pPrint))

reParse :: FilePath -> IO ()
reParse fp = do
  prog <- parseFromFile qbeProg fp
  doc <-
    -- TODO: Unparse the whole program, not just the FuncDef's.
    case prog of
      Right p -> pure $ concatMap (show . pPrint) p
      Left err -> fail (show err)

  let prog' = parse qbeProg "" doc
  prog' @?= prog

mkTest :: String -> TestTree
mkTest testName = do
  let fp = "test" </> "golden" </> (testName ++ ".qbe")
  testCase testName $
    reParse fp

------------------------------------------------------------------------

mkUnparser :: TestTree
mkUnparser =
  testGroup
    "Tests for the QBE PrettyPrinter"
    [ mkTest "jump-around",
      mkTest "func-with-params-and-linkage",
      mkTest "myadd",
      mkTest "loop-forever",
      mkTest "call-function-with-return-value",
      mkTest "minimal-store-instr",
      mkTest "alloc-store-and-load",
      mkTest "factorial",
      mkTest "ftrunc",
      mkTest "blit",
      mkTest "dbgloc",
      mkTest "floating-minimal",
      mkTest "strlit",
      mkTest "data",
      mkTest "empty-definitions",
      mkTest "type"
    ]
