-- SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

module Archive (archiveTests) where

import Data.Archive (Object (..))
import Test.Tasty
import Test.Tasty.HUnit
import Util (readArchive)

archiveTests :: TestTree
archiveTests =
  testGroup
    "Test the parser for the ar(5) format"
    [ testCase "single file" $
        do
          objs <- readArchive "archive/single-file.ar"
          objs
            @?= [ Object
                    { oName = "hello.txt/",
                      oTime = 0,
                      oUser = 0,
                      oGroup = 0,
                      oMode = 0o644,
                      oSize = length "hello, world!\n",
                      oData = "hello, world!\n"
                    }
                ],
      testCase "single file with padding" $
        do
          objs <- readArchive "archive/single-file-with-padding.ar"
          case objs of
            [obj] -> oData obj @?= "12\n" -- padding removed
            _ -> assertFailure "unexpected object amount",
      testCase "multiple files" $
        do
          objs <- readArchive "archive/two-files-first-with-padding.ar"
          objs
            @?= [ Object
                    { oName = "world.txt/",
                      oTime = 0,
                      oUser = 0,
                      oGroup = 0,
                      oMode = 0o644,
                      oSize = length "world!\n",
                      oData = "world!\n"
                    },
                  Object
                    { oName = "hello.txt/",
                      oTime = 0,
                      oUser = 1000,
                      oGroup = 1005,
                      oMode = 0o644,
                      oSize = length "hello\n",
                      oData = "hello\n"
                    }
                ],
      testCase "file name with space" $
        do
          objs <- readArchive "archive/file-name-containing-space.ar"
          case objs of
            -- See https://man.freebsd.org/cgi/man.cgi?query=ar&sektion=5
            [obj] -> do
              oName obj @?= "A B"
              oData obj @?= "C D"
            _ -> assertFailure "unexpected object amount",
      testCase "archive with binary files" $
        do
          objs <- readArchive "archive/archive-with-binary-ktest-files.ar"
          map oName objs
            @?= [ "test000001.ktest",
                  "test000002.ktest",
                  "test000003.ktest",
                  "test000004.ktest",
                  "test000005.ktest",
                  "test000006.ktest",
                  "test000007.ktest",
                  "test000008.ktest",
                  "test000009.ktest",
                  "test000010.ktest",
                  "test000011.ktest",
                  "test000012.ktest",
                  "test000013.ktest",
                  "test000014.ktest",
                  "test000015.ktest"
                ]
    ]
