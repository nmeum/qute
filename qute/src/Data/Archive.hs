-- SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only

-- | This module provides a parser for the @ar(5)@ file format. The
-- implementation provided here is modeled after OpenBSD's
-- [@ar(5)@](https://man.openbsd.org/ar.5) man page. The format has never been
-- standartized thus, incompatibilities between different @ar(5)@ formats. See
-- the HISTORY section in the aforementioned OpenBSD man page for more
-- information. Most implementations are suffciently compatible when not using
-- file names with spaces in them.
--
-- See also <https://marc.info/?t=179121127700004&r=1&w=2>.
module Data.Archive
  ( Object (..),
    parseObjs,
    qbeArchive,
    isArchive,
  )
where

import Control.Applicative ((<|>))
import Control.Exception (throwIO)
import Control.Monad (replicateM, void)
import Data.ByteString qualified as BS
import Data.ByteString.Char8 qualified as BC
import Data.Maybe (catMaybes)
import Language.QBE (Program, qbeProg)
import Numeric (readOct)
import System.IO (IOMode (ReadMode), withFile)
import Text.Parsec.ByteString (Parser, parseFromFile)
import Text.ParserCombinators.Parsec
  ( anyChar,
    char,
    count,
    digit,
    eof,
    many,
    noneOf,
    octDigit,
    optionMaybe,
    parse,
    skipMany,
    string,
  )

-- | Represents a single entry of an archive file.
data Object
  = Object
  { -- | Name of the object (i.e., the file name).
    oName :: String,
    -- | The file's last modification time in seconds since epoch.
    oTime :: Int,
    -- | The UID of the file owner.
    oUser :: Int,
    -- | The GID of the group owner.
    oGroup :: Int,
    -- | The file mode.
    oMode :: Int,
    -- | The size of the file in bytes.
    oSize :: Int,
    -- | Content of the file.
    oData :: String
  }
  deriving (Show, Eq)

magicString :: String
magicString = "!<arch>\n"

parseMagic :: Parser ()
parseMagic = void $ string magicString

headerTrailer :: Parser ()
headerTrailer = void $ string "`\n"

lexme :: Parser a -> Parser a
lexme p = p <* skipMany (char ' ')

upTo :: Int -> Parser a -> Parser [a]
upTo n p
  | n <= 0 = return []
  | otherwise = catMaybes <$> replicateM n (optionMaybe p)

------------------------------------------------------------------------

-- From OpenBSD's ar(5):
--
-- > Only the name field has any provision for overflow. If any file name
-- > is more than 16 characters in length or contains an embedded space,
-- > the string "#1/" followed by the ASCII length of the name is written
-- > in the name field.
--
objName :: Parser (Either Int String)
objName =
  Left <$> (string "#1/" >> read <$> upTo 13 digit)
    <|> Right <$> upTo 16 (noneOf " ")

objTime :: Parser Int
objTime = read <$> upTo 12 digit

objUser :: Parser Int
objUser = read <$> upTo 6 digit

objGroup :: Parser Int
objGroup = objUser

objMode :: Parser Int
objMode = getOct . readOct <$> upTo 8 octDigit
  where
    getOct [(num, "")] = num
    getOct _ = error "unreachable"

objSize :: Parser Int
objSize = read <$> upTo 10 digit

------------------------------------------------------------------------

-- From OpenBSD's ar(5):
--
-- > Objects in the archive are always an even number of bytes long; files
-- > which are an odd number of bytes long are padded with a newline (‘\n’)
-- > character, although the size in the header does not reflect this.
--
skipPadding :: Int -> Parser ()
skipPadding size
  | odd size = void (char '\n')
  | otherwise = pure ()

object :: Parser Object
object = do
  name <- lexme objName
  time <- lexme objTime
  oUid <- lexme objUser
  oGid <- lexme objGroup
  mode <- lexme objMode
  size <- lexme objSize

  headerTrailer
  (name', size') <-
    -- Overflow handling for name, see the 'objName' comment above.
    case name of
      Left ns ->
        if ns > size
          then fail "name length exceeds object length"
          else (,size - ns) <$> count ns anyChar
      Right n -> pure (n, size)

  body <- count size' anyChar <* skipPadding size'
  pure $
    Object
      { oName = trimNull name',
        oTime = time,
        oUser = oUid,
        oGroup = oGid,
        oMode = mode,
        oSize = size,
        oData = body
      }
  where
    -- LLVM's ar(1) adds nullbytes to strings with --target=bsd.
    --
    -- See <https://marc.info/?t=179121127700004&r=1&w=2>
    trimNull = takeWhile (not . (==) '\NUL')

------------------------------------------------------------------------

-- | Parser for a BSD archive file.
parseObjs :: Parser [Object]
parseObjs = (parseMagic >> many object) <* eof

-- | Convience function for parsing an archive from a file in an 'IO' monad.
qbeArchive :: FilePath -> IO [Program]
qbeArchive fp = do
  ar <- parseFromFile parseObjs fp
  objs <- case ar of
    Right x -> pure x
    Left err -> throwIO err
  mapM (\o -> parseFile (oName o) (oData o)) objs
  where
    parseFile name body =
      case parse qbeProg name body of
        Right x -> pure x
        Left err -> throwIO err

-- | Check whether the given file constitutes an archive file.
isArchive :: FilePath -> IO Bool
isArchive fp = withFile fp ReadMode checkHeader
  where
    checkHeader handle = do
      bytes <- BS.hGet handle (length magicString)
      pure $ bytes == BC.pack magicString
