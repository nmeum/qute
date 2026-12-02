-- SPDX-FileCopyrightText: 2025 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

module Main (main) where

import Control.Monad ((>=>))
import Control.Monad.Error.Class (MonadError, throwError)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.State (gets)
import Data.Binary (decode)
import Data.ByteString.Lazy qualified as BL
import Data.ByteString.Lazy.Char8 qualified as BLC
import Data.KTest (KTest (ktObjs), KTestObj (objBytes, objName))
import Data.List (find)
import Data.Map (Map)
import Data.Map qualified as Map
import Data.Maybe (fromMaybe)
import Data.Word (Word64, Word8)
import Language.QBE (Program)
import Language.QBE.CmdLine qualified as CMD
import Language.QBE.Simulator (execFunc)
import Language.QBE.Simulator.ABI.C (readString)
import Language.QBE.Simulator.Default.Expression qualified as DE
import Language.QBE.Simulator.Default.State (Env (envMem), SimState, mkEnv, run)
import Language.QBE.Simulator.Error (EvalError (FuncArgsMismatch, TypingError))
import Language.QBE.Simulator.Expression qualified as E
import Language.QBE.Simulator.Memory qualified as MEM
import Language.QBE.Simulator.State
  ( registerFunc,
    toAddress,
  )
import Language.QBE.Types qualified as QBE
import Options.Applicative qualified as OPT
import System.Exit (ExitCode (ExitFailure, ExitSuccess), exitWith)

data Opts = Opts
  { optBase :: CMD.BasicArgs,
    optTests :: [FilePath]
  }

optsParser :: OPT.Parser Opts
optsParser =
  Opts
    <$> CMD.basicArgs
    <*> OPT.many (OPT.argument OPT.str (OPT.metavar "KTEST"))

------------------------------------------------------------------------

-- XXX: Keep this in sync with Language.QBE.Simulator.Concolic.State. Don't
-- want to introduce a dependency on qute-symex, thus we copy this code here.

makeSymbolicIdent :: QBE.GlobalIdent
makeSymbolicIdent = QBE.GlobalIdent "qute_make_symbolic"

symbolicByteName :: String -> Int -> String
symbolicByteName name index = name ++ "_e" ++ show index

------------------------------------------------------------------------

-- More efficient representation of a 'KTest' file.
type TestInputs = Map String [Word8]

execFile :: CMD.BasicArgs -> Program -> QBE.FuncDef -> SimState DE.RegVal Word8 a -> IO Int
execFile opts prog func preamble = do
  env <- mkEnv prog (CMD.optMemStart opts) (CMD.optMemSize opts) (not (CMD.optMemUndef opts))
  res <- run (env :: Env DE.RegVal Word8) (preamble >> execFunc func [])
  case res >>= fromWord of
    Just x -> pure $ fromIntegral x
    Nothing ->
      -- The main function emitted by the Hare compiler does not
      -- return an int. Therefore, we do not emit an error here.
      pure 0
  where
    fromWord :: DE.RegVal -> Maybe Word64
    fromWord v
      | E.getType v == QBE.Base QBE.Word = Just $ E.toWord64 v
      | otherwise = Nothing

execTest :: CMD.BasicArgs -> Program -> QBE.FuncDef -> TestInputs -> IO Int
execTest opts prog func test = execFile opts prog func preamble
  where
    preamble :: SimState DE.RegVal Word8 ()
    preamble = registerFunc makeSymbolicIdent makeSymbolic

    getTest :: (MonadError EvalError m) => Int -> String -> m [Word8]
    getTest elSiz name =
      case Map.lookup name test of
        Just vl ->
          if length vl == elSiz
            then pure vl
            else throwError TypingError
        Nothing -> throwError TypingError

    makeSymbolic :: [DE.RegVal] -> SimState DE.RegVal Word8 (Maybe DE.RegVal)
    makeSymbolic [arrayPtr, numElem, elemSize, namePtr] = do
      let eSize = E.toWord64 elemSize
          eSize' = fromIntegral eSize
          nElem = fromIntegral $ E.toWord64 numElem

      vName <- E.toString <$> (toAddress namePtr >>= readString)
      bytes <- mapM (getTest eSize' . symbolicByteName vName) [1 .. nElem]

      mem <- gets envMem
      arrayAddr <- toAddress arrayPtr
      let store (n, b) = MEM.storeBytes mem (arrayAddr + (n * eSize)) b
       in liftIO $ mapM_ store (zip [0 ..] bytes) >> pure Nothing
    makeSymbolic _ = throwError $ FuncArgsMismatch makeSymbolicIdent

execProg :: Opts -> Program -> QBE.FuncDef -> IO Int
execProg Opts {optBase = base, optTests = []} prog func =
  execFile base prog func (pure ())
execProg Opts {optBase = base, optTests = tests} prog func = do
  exitCodes <- mapM (readTest >=> execTest base prog func) tests
  pure $ fromMaybe 0 (find (/= 0) exitCodes)
  where
    readTest :: FilePath -> IO TestInputs
    readTest fp = do
      ktest <- decode <$> BL.readFile fp
      pure
        $ Map.fromList
        $ map (\o -> (BLC.unpack $ objName o, BL.unpack $ objBytes o)) (ktObjs ktest)

exec :: Opts -> IO Int
exec opts = do
  (prog, func) <- CMD.loadProg $ optBase opts
  execProg opts prog func

main :: IO ()
main = do
  retVal <- OPT.execParser cmd >>= exec
  exitWith $
    if retVal == 0
      then ExitSuccess
      else ExitFailure retVal
  where
    cmd :: OPT.ParserInfo Opts
    cmd =
      OPT.info
        (optsParser OPT.<**> OPT.helper)
        ( OPT.fullDesc
            <> OPT.progDesc "Concrete execution of programs in the QBE intermediate language"
        )
