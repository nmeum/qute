-- SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

module Linker (linkerTests) where

import Control.Exception (throwIO)
import Data.List (find)
import Data.Maybe (mapMaybe)
import Language.QBE
  ( Definition (DefData, DefType),
    ExecError (EUnknownEntry),
    Program,
    globalFuncs,
    localDefs,
    qbeProg,
    typeDefs,
  )
import Language.QBE.Linker (link)
import Language.QBE.Types qualified as QBE
import System.FilePath ((</>))
import Test.Tasty
import Test.Tasty.HUnit
import Text.Parsec.String (parseFromFile)
import Util (parseArchive)

parseFile :: FilePath -> IO Program
parseFile fileName = do
  let fp = "test" </> "testdata" </> "linker" </> fileName
  result <- parseFromFile qbeProg fp
  case result of
    Right prog -> pure prog
    Left err -> throwIO err

findData :: Program -> [QBE.DataDef]
findData = mapMaybe getData
  where
    getData :: Definition -> Maybe QBE.DataDef
    getData (DefData dataDef) = Just dataDef
    getData _ = Nothing

findFunc :: Program -> String -> IO QBE.FuncDef
findFunc prog name = do
  let funcs = globalFuncs prog
      entryIdent = QBE.GlobalIdent name
  case find (\f -> QBE.fName f == entryIdent) funcs of
    Just x -> pure x
    Nothing -> throwIO $ EUnknownEntry entryIdent

findType :: Program -> String -> IO QBE.TypeDef
findType prog name = do
  let toFind = QBE.UserIdent name
  case find (isType toFind) prog of
    Just (DefType ty) -> pure ty
    _ -> fail $ "unknown type '" ++ show toFind ++ "'"
  where
    isType toFind (DefType ty) = QBE.aggName ty == toFind
    isType _ _ = False

------------------------------------------------------------------------

linkerTests :: TestTree
linkerTests =
  testGroup
    "Test the QBE Linker"
    [ testCase "Link file with same data definition" $
        do
          prog <- parseFile "data-definition-and-call.qbe"
          let linked = link [prog, prog]

          map QBE.name (findData linked)
            @?= [QBE.GlobalIdent ".L116", QBE.GlobalIdent ".L116.QG1"]

          func <- findFunc (reverse linked) "__assert"
          let block = QBE.fEntry func
              funcVal = QBE.VConst (QBE.Const $ QBE.Global (QBE.GlobalIdent "error"))
              funcArg =
                QBE.ArgReg
                  (QBE.ABase QBE.Long)
                  (QBE.VConst (QBE.Const $ QBE.Global (QBE.GlobalIdent ".L116.QG1")))
          QBE.stmt block @?= [QBE.Call Nothing funcVal [funcArg]],
      testCase "Link files with helper function" $
        do
          progs <- parseArchive "linker/same-helper-function.ar"
          let linked = link progs

          localDefs linked
            @?= [QBE.GlobalIdent "myhelper", QBE.GlobalIdent "myhelper.QG1"]

          func <- findFunc linked "myfunc2"
          let block = QBE.fEntry func
              funcVal = QBE.VConst (QBE.Extern $ QBE.GlobalIdent "callback")
              funcArg =
                QBE.ArgReg
                  (QBE.ABase QBE.Long)
                  (QBE.VConst (QBE.Extern $ QBE.GlobalIdent "myhelper.QG1"))
          QBE.stmt block @?= [QBE.Call Nothing funcVal [funcArg]],
      testCase "Data reference within a data definition" $
        do
          prog <- parseFile "data-reference-in-data-definition.qbe"
          let linked = link [prog, prog]

          -- TODO: actually check the data mamber
          localDefs linked
            @?= [ QBE.GlobalIdent "somedata",
                  QBE.GlobalIdent "moredata",
                  QBE.GlobalIdent "somedata.QG1",
                  QBE.GlobalIdent "moredata.QG1"
                ],
      testCase "Link files with conflicting type definition" $
        do
          progs <- parseArchive "linker/same-type-in-function-return.ar"
          let linked = link progs

          typeDefs linked
            @?= [QBE.UserIdent "retTy", QBE.UserIdent "retTy.QU1"]

          func <- findFunc linked "idivmax"
          QBE.fAbity func @?= Just (QBE.AUserDef $ QBE.UserIdent "retTy.QU1"),
      testCase "Type definition with fields" $
        do
          prog <- parseFile "type-definition-with-fields.ar"
          let linked = link [prog, prog]

          typeDefs linked
            @?= [ QBE.UserIdent "type.39",
                  QBE.UserIdent "type.38",
                  QBE.UserIdent "something",
                  QBE.UserIdent "type.39.QU1",
                  QBE.UserIdent "type.38.QU1",
                  QBE.UserIdent "something.QU1"
                ]

          ty1 <- findType linked "something.QU1"
          ty1
            @?= QBE.TypeDef
              (QBE.UserIdent "something.QU1")
              Nothing
              (QBE.AUnion [[(QBE.SUserDef $ QBE.UserIdent "type.38.QU1", Just 1)]])

          ty2 <- findType linked "type.38.QU1"
          ty2
            @?= QBE.TypeDef
              (QBE.UserIdent "type.38.QU1")
              (Just 8)
              ( QBE.ARegular
                  [ (QBE.SExtType $ QBE.Base QBE.Long, Just 1),
                    (QBE.SUserDef $ QBE.UserIdent "type.39.QU1", Just 1)
                  ]
              )
    ]
