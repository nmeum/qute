-- SPDX-FileCopyrightText: 2026 Sören Tempel <soeren+git@soeren-tempel.net>
--
-- SPDX-License-Identifier: GPL-3.0-only
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Pretty printer for the QBE intermediate language, implemented using
-- 'Pretty' instances for the types of 'Language.QBE.Types'. This module
-- only exports 'Pretty' instances.
module Language.QBE.PrettyPrinter () where

import Data.Map qualified as Map
import Data.Maybe (catMaybes)
import Data.Word (Word64)
import Language.QBE (Definition (DefData, DefFile, DefFunc, DefType), blkList)
import Language.QBE.Types qualified as QBE
import Text.PrettyPrint
import Text.PrettyPrint.HughesPJClass (Pretty (pPrint, pPrintList))
import Prelude hiding ((<>))

number :: Word64 -> Doc
number = integer . toInteger

-- TODO: Ensure that this always emits a strtod(3) compatible notation.
floating :: (RealFloat a, Show a) => a -> Doc
floating x
  | isNaN x = text "nan"
  | isInfinite x = text (if x > 0 then "inf" else "-inf")
  | otherwise = text (show x)

-- TODO: Proper custom implementation aligned with QBE parser, supporting escaping etc.
qbeStr :: String -> Doc
qbeStr str = doubleQuotes (text str)

commaHSep :: [Doc] -> Doc
commaHSep = hsep . punctuate comma

commaVSep :: [Doc] -> Doc
commaVSep = vcat . punctuate comma

instrDoc :: Doc -> [Doc] -> Doc
instrDoc name args = name <+> commaHSep args

instr' :: (Pretty a) => Doc -> [a] -> Doc
instr' name args = instrDoc name (map pPrint args)

instr :: (Pretty a) => String -> [a] -> Doc
instr name = instr' (text name)

cmpInstr :: (Pretty a1, Pretty a2) => a1 -> a2 -> QBE.Value -> QBE.Value -> Doc
cmpInstr ty op lhs rhs = instr' (char 'c' <> pPrint op <> pPrint ty) [lhs, rhs]

assign :: (Pretty a) => QBE.LocalIdent -> a -> Doc -> Doc
assign ident ty value =
  pPrint ident
    <+> equals
    <> pPrint ty
    <+> value

alignment :: Maybe Word64 -> Doc
alignment = maybe empty ((text "align" <+>) . number)

------------------------------------------------------------------------

instance Pretty QBE.UserIdent where
  pPrint (QBE.UserIdent s) = char ':' <> text s

instance Pretty QBE.LocalIdent where
  pPrint (QBE.LocalIdent s) = char '%' <> text s

instance Pretty QBE.BlockIdent where
  pPrint (QBE.BlockIdent s) = char '@' <> text s

instance Pretty QBE.GlobalIdent where
  pPrint (QBE.GlobalIdent s) = char '$' <> text s

------------------------------------------------------------------------

instance Pretty QBE.BaseType where
  pPrint QBE.Word = char 'w'
  pPrint QBE.Long = char 'l'
  pPrint QBE.Single = char 's'
  pPrint QBE.Double = char 'd'

instance Pretty QBE.ExtType where
  pPrint (QBE.Base ty) = pPrint ty
  pPrint QBE.Byte = char 'b'
  pPrint QBE.HalfWord = char 'h'

instance Pretty QBE.SubWordType where
  pPrint QBE.SignedByte = text "sb"
  pPrint QBE.UnsignedByte = text "ub"
  pPrint QBE.SignedHalf = text "sh"
  pPrint QBE.UnsignedHalf = text "uh"

instance Pretty QBE.SubType where
  pPrint (QBE.SExtType ty) = pPrint ty
  pPrint (QBE.SUserDef ident) = pPrint ident

instance Pretty QBE.LoadType where
  pPrint (QBE.LSubWord ty) = pPrint ty
  pPrint (QBE.LBase ty) = pPrint ty

instance Pretty QBE.Abity where
  pPrint (QBE.ABase ty) = pPrint ty
  pPrint (QBE.ASubWordType ty) = pPrint ty
  pPrint (QBE.AUserDef ident) = pPrint ident

------------------------------------------------------------------------

instance Pretty QBE.Const where
  pPrint (QBE.Number n) = number n
  pPrint (QBE.SFP f) = text "s_" <> floating f
  pPrint (QBE.DFP d) = text "d_" <> floating d
  pPrint (QBE.Global ident) = pPrint ident

instance Pretty QBE.DynConst where
  pPrint (QBE.Const c) = pPrint c
  pPrint (QBE.Thread ident) = text "thread" <+> pPrint ident
  pPrint (QBE.Common ident) = text "common" <+> pPrint ident
  pPrint (QBE.Extern ident) = text "extern" <+> pPrint ident
  pPrint (QBE.ExternThread ident) = text "extern thread" <+> pPrint ident

instance Pretty QBE.Value where
  pPrint (QBE.VConst c) = pPrint c
  pPrint (QBE.VLocal ident) = pPrint ident

------------------------------------------------------------------------

instance Pretty QBE.AllocSize where
  pPrint QBE.AllocWord = char '4'
  pPrint QBE.AllocLong = char '8'
  pPrint QBE.AllocLongLong = text "16"

instance Pretty QBE.ExtArg where
  pPrint QBE.ExtSingle = text "s"
  pPrint (QBE.ExtSubWord ty) = pPrint ty
  pPrint QBE.ExtSignedWord = text "sw"
  pPrint QBE.ExtUnsignedWord = text "uw"

instance Pretty QBE.FloatArg where
  pPrint QBE.FDouble = char 'd'
  pPrint QBE.FSingle = char 's'

instance Pretty QBE.IntArg where
  pPrint QBE.IWord = char 'w'
  pPrint QBE.ILong = char 'l'

instance Pretty QBE.IntCmpOp where
  pPrint QBE.IEq = text "eq"
  pPrint QBE.INe = text "ne"
  pPrint QBE.ISle = text "sle"
  pPrint QBE.ISlt = text "slt"
  pPrint QBE.ISge = text "sge"
  pPrint QBE.ISgt = text "sgt"
  pPrint QBE.IUle = text "ule"
  pPrint QBE.IUlt = text "ult"
  pPrint QBE.IUge = text "uge"
  pPrint QBE.IUgt = text "ugt"

instance Pretty QBE.FloatCmpOp where
  pPrint QBE.FEq = text "eq"
  pPrint QBE.FNe = text "ne"
  pPrint QBE.FLe = text "le"
  pPrint QBE.FLt = text "lt"
  pPrint QBE.FGe = text "ge"
  pPrint QBE.FGt = text "gt"
  pPrint QBE.FOrd = text "o"
  pPrint QBE.FUnord = text "uo"

instance Pretty QBE.Instr where
  pPrint (QBE.Add a b) = instr "add" [a, b]
  pPrint (QBE.Sub a b) = instr "sub" [a, b]
  pPrint (QBE.Div a b) = instr "div" [a, b]
  pPrint (QBE.Mul a b) = instr "mul" [a, b]
  pPrint (QBE.Neg a) = instr "neg" [a]
  pPrint (QBE.URem a b) = instr "urem" [a, b]
  pPrint (QBE.Rem a b) = instr "rem" [a, b]
  pPrint (QBE.UDiv a b) = instr "udiv" [a, b]
  pPrint (QBE.Or a b) = instr "or" [a, b]
  pPrint (QBE.Xor a b) = instr "xor" [a, b]
  pPrint (QBE.And a b) = instr "and" [a, b]
  pPrint (QBE.Sar a b) = instr "sar" [a, b]
  pPrint (QBE.Shr a b) = instr "shr" [a, b]
  pPrint (QBE.Shl a b) = instr "shl" [a, b]
  pPrint (QBE.Alloc size v) = instr' (text "alloc" <> pPrint size) [v]
  pPrint (QBE.Load ty v) = instr' (text "load" <> pPrint ty) [v]
  pPrint (QBE.CompareInt ty op lhs rhs) = cmpInstr ty op lhs rhs
  pPrint (QBE.CompareFloat ty op lhs rhs) = cmpInstr ty op lhs rhs
  pPrint (QBE.Ext ty v) = instr' (text "ext" <> pPrint ty) [v]
  pPrint (QBE.FloatToInt ty signed v) =
    -- stosi, stoui, dtosi, dtoui, …
    let inst = pPrint ty <> text "to" <> signChar signed <> char 'i'
     in instr' inst [v]
  pPrint (QBE.IntToFloat ty signed v) =
    -- swtof, uwtof, sltof, ultof, …
    let inst = signChar signed <> pPrint ty <> text "tof"
     in instr' inst [v]
  pPrint (QBE.TruncDouble v) = instr "truncd" [v]
  pPrint (QBE.Cast v) = instr "cast" [v]
  pPrint (QBE.Copy v) = instr "copy" [v]
  pPrint (QBE.VAArg v) = instr "vaarg" [v]

signChar :: Bool -> Doc
signChar True = char 's'
signChar False = char 'u'

instance Pretty QBE.VolatileInstr where
  pPrint (QBE.Store ty v addr) = instr' (text "store" <> pPrint ty) [v, addr]
  pPrint (QBE.VAStart v) = instr "vastart" [v]
  pPrint (QBE.Blit src dst n) = instrDoc (text "blit") [pPrint src, pPrint dst, number n]
  pPrint (QBE.DBGLoc file line col) =
    let args = [Just file, Just line, col]
     in instrDoc (text "dbgloc") $ map number (catMaybes args)

instance Pretty QBE.Statement where
  pPrint (QBE.Assign ident ty inst) = assign ident ty (pPrint inst)
  pPrint (QBE.Call mayRet func args) =
    let funcArgs = commaHSep $ map pPrint args
        funcCall = text "call" <+> pPrint func <> parens funcArgs
     in maybe id (uncurry assign) mayRet funcCall
  pPrint (QBE.Volatile inst) = pPrint inst

------------------------------------------------------------------------

instance Pretty QBE.Phi where
  pPrint (QBE.Phi ident ty labels) =
    let inst = text "phi" <+> commaHSep (map arg $ Map.toList labels)
     in assign ident ty inst
    where
      arg :: (QBE.BlockIdent, QBE.Value) -> Doc
      arg (l, v) = pPrint l <+> pPrint v

instance Pretty QBE.JumpInstr where
  pPrint (QBE.Jump l) = text "jmp" <+> pPrint l
  pPrint (QBE.Jnz v l1 l2) = text "jnz" <+> commaHSep [pPrint v, pPrint l1, pPrint l2]
  pPrint (QBE.Return v) = text "ret" <+> maybe empty pPrint v
  pPrint QBE.Halt = text "hlt"

instance Pretty QBE.Block where
  pPrint (QBE.Block l phis stmts jmp) =
    pPrint l $+$ nest 4 instrs
    where
      phiInstrs = vcat (map pPrint phis)
      regInstrs = vcat (map pPrint stmts)
      jmpInstr = pPrint jmp

      instrs = phiInstrs $+$ regInstrs $+$ jmpInstr

------------------------------------------------------------------------

fields :: [QBE.Field] -> Doc
fields = braces . commaHSep . map field
  where
    field (ty, count) = pPrint ty <+> maybe empty number count

instance Pretty QBE.AggType where
  pPrint (QBE.ARegular f) = fields f
  pPrint (QBE.AUnion variants) = braces $ hsep (map fields variants)
  pPrint (QBE.AOpaque size) = braces (number size)

instance Pretty QBE.TypeDef where
  pPrint (QBE.TypeDef ident align ty) =
    text "type"
      <+> pPrint ident
      <+> equals
      <+> alignment align
      <+> pPrint ty

------------------------------------------------------------------------

instance Pretty QBE.Linkage where
  pPrint QBE.LExport = text "export"
  pPrint QBE.LCommon = text "common"
  pPrint QBE.LThread = text "thread"
  pPrint (QBE.LSection secName flags) =
    text "section" <+> qbeStr secName <+> maybe empty qbeStr flags

instance Pretty QBE.DataObj where
  pPrint (QBE.OItem ty items) = pPrint ty <+> hsep (map pPrint items)
  pPrint (QBE.OZeroFill size) = char 'z' <+> number size

instance Pretty QBE.DataItem where
  pPrint (QBE.DSymOff ident off) = pPrint ident <+> char '+' <+> number off
  pPrint (QBE.DString str) = qbeStr str
  pPrint (QBE.DConst c) = pPrint c

instance Pretty QBE.DataDef where
  pPrint (QBE.DataDef link ident align objects) =
    vcat
      [ linkage <+> dataDecl <+> equals <+> alignment align <+> lbrace,
        nest 4 (commaVSep $ map pPrint objects),
        rbrace
      ]
    where
      linkage = hsep (map pPrint link)
      dataDecl = text "data" <+> pPrint ident

------------------------------------------------------------------------

instance Pretty QBE.FuncParam where
  pPrint (QBE.Regular ty ident) = pPrint ty <+> pPrint ident
  pPrint (QBE.Env ident) = text "env" <+> pPrint ident
  pPrint QBE.Variadic = text "..."

instance Pretty QBE.FuncArg where
  pPrint (QBE.ArgReg ty v) = pPrint ty <+> pPrint v
  pPrint (QBE.ArgEnv v) = text "env" <+> pPrint v
  pPrint QBE.ArgVar = text "..."

instance Pretty QBE.FuncDef where
  pPrint func =
    vcat
      [ linkage <+> funcDecl <+> lbrace,
        funcBody,
        rbrace
      ]
    where
      linkage = hsep (map pPrint $ QBE.fLinkage func)

      funcBody = vcat (map pPrint $ blkList func)
      funcDecl =
        text "function"
          <+> maybe empty pPrint (QBE.fAbity func)
          <+> (pPrint (QBE.fName func) <> parens params)

      params = commaHSep (map pPrint $ QBE.fParams func)

------------------------------------------------------------------------

instance Pretty Definition where
  pPrint (DefData d) = pPrint d
  pPrint (DefType t) = pPrint t
  pPrint (DefFunc f) = pPrint f
  pPrint (DefFile f) = text "dbgfile" <+> qbeStr f

  pPrintList _ = vcat . map pPrint
