-- SPDX-FileCopyrightText: 2027 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

module Load (loadTests) where

import Data.Word (Word8)
import Language.QBE.CmdLine (BasicArgs (..), loadProg)
import Language.QBE.Simulator (execFunc)
import Language.QBE.Simulator.Default.Expression qualified as D
import Language.QBE.Simulator.Default.State (Env, mkEnv, run)
import Test.Tasty
import Test.Tasty.HUnit

loadTests :: TestTree
loadTests =
  testGroup
    "loadProg"
    [ testCase "linked archive" $ do
        let args =
              BasicArgs
                { optMemStart = 64,
                  optMemSize = 128,
                  optMemUndef = True,
                  optQBEArchive = Nothing,
                  optQBEFile = "test/testdata/loadProg/main.ar"
                }
        (prog, func) <- loadProg args

        env <- mkEnv prog 0 128 False :: IO (Env D.RegVal Word8)
        res <- run env (execFunc func ([] :: [D.RegVal]))

        res @?= Just (D.VWord 42)
    ]
