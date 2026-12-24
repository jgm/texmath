{-# LANGUAGE GeneralizedNewtypeDeriving, ViewPatterns, GADTs, OverloadedStrings #-}
{-
Copyright (C) 2023 John MacFarlane <jgm@berkeley.edu>

This program is free software; you can redistribute it and/or modify
it under the terms of the GNU General Public License as published by
the Free Software Foundation; either version 2 of the License, or
(at your option) any later version.

This program is distributed in the hope that it will be useful,
but WITHOUT ANY WARRANTY; without even the implied warranty of
MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
GNU General Public License for more details.

You should have received a copy of the GNU General Public License
along with this program; if not, write to the Free Software
Foundation, Inc., 59 Temple Place, Suite 330, Boston, MA  02111-1307  USA

-}

module Text.TeXMath.Writers.Typst (writeTypst) where

import Data.List (transpose)
import qualified Data.Map as M
import qualified Data.Text as T
import Text.TeXMath.Types
import qualified Text.TeXMath.Shared as S
import qualified Typst.Symbols as TS
import Data.Text (Text)
import Data.Char (isDigit, isAlpha, isAscii)
import Data.Maybe (fromMaybe)
import Numeric (showFFloat)

-- import Debug.Trace
-- tr' x = trace (show x) x

-- | Transforms an expression tree to equivalent Typst
writeTypst :: DisplayType -> [Exp] -> Text
writeTypst dt exprs =
  writeExps $ map (S.everywhereExp (S.handleDownup dt)) exprs

writeExps :: [Exp] -> Text
writeExps = T.concat . go . map writeExp  -- concat once: linear time
 where
   go (a : b : es)
    | Just (bstart, _) <- T.uncons b
    , Just (_, aend) <- T.unsnoc a
    , bstart == '\'' -- avoid space before a prime #239
      || bstart == '|' || aend == '|'
      || bstart == '\\' || isStandaloneEscape a -- #291, #286
     = a : go (b:es)
   go (a : as)
     = a : if null as
              then []
              else " " : go as
   go [] = []

   -- A compound expression may start with an escape but end in an identifier.
   -- Only a standalone escape suppresses the following space (#291).
   isStandaloneEscape t =
     case T.uncons t of
       Just ('\\', rest) -> T.length rest == 1
       _ -> False

inParens :: Text -> Text
inParens s = "(" <> s <> ")"

inQuotes :: Text -> Text
inQuotes s = "\"" <> escInQuotes s <> "\""

esc :: Text -> Text
esc t =
  if T.any needsEscape t
     then T.concatMap escapeChar t
     else t
  where
    escapeChar c
      | needsEscape c = "\\" <> T.singleton c
      | otherwise = T.singleton c
    needsEscape '[' = True
    needsEscape ']' = True
    needsEscape '|' = True
    needsEscape '#' = True
    needsEscape '$' = True
    needsEscape '(' = True
    needsEscape ')' = True
    needsEscape '_' = True
    needsEscape '^' = True
    needsEscape '"' = True
    needsEscape '/' = True
    needsEscape '\\' = True
    needsEscape ',' = True -- #242
    needsEscape ';' = True -- #275
    needsEscape '&' = True -- alignment point
    needsEscape _ = False

-- | Escape a lone bracket, so that Typst does not try to match it with
-- another bracket.
escBracket :: Text -> Text
escBracket c
  | c `elem` ["(", ")", "[", "]", "{", "}"] = "\\" <> c
  | otherwise = c

escInQuotes :: Text -> Text
escInQuotes t =
  if T.any needsEscape t
    then T.concatMap escapeChar t
    else t
  where
    escapeChar c
      | needsEscape c = "\\" <> T.singleton c
      | otherwise = T.singleton c
    needsEscape c = c == '\\' || c == '"'

writeExpS :: Exp -> Text
writeExpS e =
  case writeExp e of
    "" -> "()"
    t | Just (c,_) <- T.uncons t
      , c >= '\8988' && c <= '\8991'
      -> "\\" <> t -- see #245
    t | T.all (\c -> isDigit c || c == '.') t -> t
      | T.all (\c -> isAlpha c || c == '.') t -> t
      | otherwise -> "(" <> t <> ")"

writeExpB :: Exp -> Text
writeExpB e =
  case writeExp e of
    "" -> "zws"
    t -> t

-- | Write a base with an optional subscript and superscript.
-- A base that wouldn't otherwise be a single unit (e.g. a+b, or
-- x^2) uses attach(), since parentheses would be displayed;
-- a fraction uses the frac() form rather than a / b.
writeScripted :: Exp -> Maybe Exp -> Maybe Exp -> Text
writeScripted b msub msup =
  case b of
    EFraction ft e1 e2 | ft /= NoLineFrac ->
      "frac(" <> writeExp e1 <> ", " <> writeExp e2 <> ")" <> scripts
    EGrouped (_:_:_) -> attach
    ESub{} -> attach
    ESuper{} -> attach
    ESubsup{} -> attach
    _ -> writeExpB b <> scripts
 where
  scripts = writeScripts msub msup
  attach = "attach(" <> writeExp b <> arg "b" msub <> arg "t" msup <> ")"
  -- empty scripts are omitted
  arg name me = case writeExp <$> me of
                  Just t | not (T.null t) -> ", " <> name <> ": " <> t
                  _ -> mempty

-- | Subscript and/or superscript, to follow a base.
writeScripts :: Maybe Exp -> Maybe Exp -> Text
writeScripts msub msup =
  case (msub, msup) of
    (Just e1, Just e2)
      | Just ps <- S.toPrimes e2 -> ps <> "_" <> writeExpS e1
      | otherwise -> "_" <> writeExpS e1 <> "^" <> writeExpS e2
    (Just e1, Nothing) -> "_" <> writeExpS e1
    (Nothing, Just e2)
      | Just ps <- S.toPrimes e2 -> ps
      | otherwise -> "^" <> writeExpS e2
    (Nothing, Nothing) -> mempty

-- | Write a base with something under and/or over it. Unless the
-- placement may vary (convertible) or Typst already puts limits
-- above/below the base (large operators, lim, max, ...), wrap the
-- base in limits(), which also keeps a base like a+b together.
writeUnderOver :: Bool -> Exp -> Maybe Exp -> Maybe Exp -> Text
writeUnderOver convertible b munder mover =
  case (nonEmpty munder, nonEmpty mover) of
    (Nothing, Nothing) -> writeExp b
    (munder', mover')
      | convertible || hasLimits b -> writeScripted b munder' mover'
      | otherwise -> "limits" <> inParens (writeExp b)
                       <> writeScripts munder' mover'
  where
    nonEmpty (Just e) | not (T.null (writeExp e)) = Just e
    nonEmpty _ = Nothing
    -- Typst already places attachments of large operators and
    -- relations above and below
    hasLimits (ESymbol Op _) = True
    hasLimits (ESymbol Rel _) = True
    hasLimits (EMathOperator s) =
      s `elem` ["det", "gcd", "lcm", "inf", "lim", "liminf", "limsup",
                "max", "min", "Pr", "sup"]
    hasLimits _ = False

writeExp :: Exp -> Text
writeExp (ENumber s) = esc s  -- e.g. 1,5 must not split arguments
writeExp (ESymbol _t s)
  | T.all isAscii s = esc s  -- use '+' not 'plus'
  | s == "\x2212" = "-" -- use '-' not 'minus'
  | s == "\8242" = "'" -- use ' for prime, see #239
  | s == "\8243" = "''"
  | s == "\8244" = "'''"
  | s == "\8279" = "''''"
  | otherwise = fromMaybe (esc s) $ M.lookup s typstSymbolMap
writeExp (EIdentifier s) =
  if T.length s == 1
     then writeExp (ESymbol Ord s)
     else inQuotes s
writeExp (EMathOperator s)
  | s `elem` ["arccos", "arcsin", "arctan", "arg", "cos", "cosh",
              "cot", "ctg", "coth", "csc", "deg", "det", "dim", "exp",
              "gcd", "hom", "mod", "inf", "ker", "lg", "lim", "ln",
              "log", "max", "min", "Pr", "sec", "sin", "sinh", "sup",
              "tan", "tg", "tanh", "liminf", "limsup"]
    = s
  | otherwise = inQuotes s
writeExp (EGrouped es) = writeExps es
writeExp (EFraction NoLineFrac e1 e2) =
  "mat(delim: #none, " <> mkArray [[[e1]], [[e2]]] <> ")"
writeExp (EFraction _fractype e1 e2)
  | simple e1 && simple e2 = writeExp e1 <> " / " <> writeExp e2
  | otherwise = "frac(" <> writeExp e1 <> ", " <> writeExp e2 <> ")"
  where
    -- a / b is only safe for simple operands: a / b / c is read as
    -- (a / b) / c, and parentheses around an operand are dropped
    simple EGrouped{} = False
    simple EFraction{} = False
    simple EDelimited{} = False
    simple _ = True
writeExp (ESub b e1) = writeScripted b (Just e1) Nothing
writeExp (ESuper b e1) = writeScripted b Nothing (Just e1)
writeExp (ESubsup b e1 e2) = writeScripted b (Just e1) (Just e2)
writeExp (EOver _ (EOver _ b (ESymbol TOver "\9182")) e1) =
  "overbrace(" <> writeExp b <> ", " <> writeExp e1 <> ")"
writeExp (EOver _ (EOver _ b (ESymbol TOver "\9140")) e1) =
  "overbracket(" <> writeExp b <> ", " <> writeExp e1 <> ")"
writeExp (EOver _convertible b (ESymbol Accent ac))
  = case getAccentCommand ac of
     Just accCommand -> accCommand <> inParens (writeExp b)
     Nothing -> "accent" <> inParens (writeExp b <> ", " <> esc ac)
writeExp (EOver convertible b e1) =
  case e1 of
    ESymbol TOver "\9182" -> "overbrace" <> inParens (writeExp b)
    ESymbol TOver "\9140" -> "overbracket" <> inParens (writeExp b)
    ESymbol TOver "\175" -> "overline" <> inParens (writeExp b)
    _ -> writeUnderOver convertible b Nothing (Just e1)
writeExp (EUnder _ (EUnder _ b (ESymbol TUnder "\9183")) e1) =
  "underbrace(" <> writeExp b <> ", " <> writeExp e1 <> ")"
writeExp (EUnder _ (EUnder _ b (ESymbol TUnder "\9141")) e1) =
  "underbracket(" <> writeExp b <> ", " <> writeExp e1 <> ")"
writeExp (EUnder convertible b e1) =
  case e1 of
    ESymbol TUnder "_" -> "underline(" <> writeExp b <> ")"
    ESymbol TUnder "\817" -> "underline(" <> writeExp b <> ")"
    ESymbol TUnder "\9183" -> "underbrace(" <> writeExp b <> ")"
    ESymbol TUnder "\9141" -> "underbracket(" <> writeExp b <> ")"
    -- typst stretches the combining arrows and puts them below the base
    ESymbol TUnder "\8592" -> "accent(" <> writeExp b <> ", \8430)"
    ESymbol TUnder "\8594" -> "accent(" <> writeExp b <> ", \8431)"
    ESymbol TUnder "\8596" -> "accent(" <> writeExp b <> ", \845)"
    _ -> writeUnderOver convertible b (Just e1) Nothing
writeExp (EUnderover convertible b e1 e2) =
  case (e1, e2) of
    (_, ESymbol Accent _) -> writeExp (EUnder convertible (EOver False b e2) e1)
    (_, ESymbol TOver _) -> writeExp (EUnder convertible (EOver False b e2) e1)
    (ESymbol TUnder _, _) -> writeExp (EOver convertible (EUnder False b e1) e2)
    _ -> writeUnderOver convertible b (Just e1) (Just e2)
writeExp (ESqrt e) = "sqrt(" <> writeExp e <> ")"
writeExp (ERoot i e) = "root(" <> writeExp i <> ", " <> writeExp e <> ")"
writeExp (ESpace width) =
  case (floor (width * 18) :: Int) of
    0 -> "zws"
    3 -> "thin"
    4 -> "med"
    5 -> "thick"
    18 -> "quad"
    _ -> "#h(" <> T.pack (removePointZero $ showFFloat (Just 3)
                          (fromRational width :: Double) $ "") <> "em)"
writeExp (EText ttype s) =
  case ttype of
       TextNormal -> "upright" <> inParens (inQuotes s)
       TextItalic -> "italic" <> inParens (inQuotes s)
       TextBold   -> "bold" <> inParens (inQuotes s)
       TextBoldItalic -> "bold" <> inParens ("italic" <> inParens (inQuotes s))
       TextMonospace -> "mono" <> inParens (inQuotes s)
       TextSansSerif -> "sans" <> inParens (inQuotes s)
       TextDoubleStruck -> "bb" <> inParens (inQuotes s)
       TextScript -> "cal" <> inParens (inQuotes s)
       TextFraktur -> "frak" <> inParens (inQuotes s)
       TextSansSerifBold -> "bold" <> inParens ("sans" <> inParens (inQuotes s))
       TextSansSerifBoldItalic -> "bold" <>
         inParens ("italic" <> inParens ("sans" <> inParens (inQuotes s)))
       TextBoldScript -> "bold" <> inParens ("cal" <> inParens (inQuotes s))
       TextBoldFraktur -> "bold" <> inParens ("frak" <> inParens (inQuotes s))
       TextSansSerifItalic -> "italic" <>
          inParens ("sans" <> inParens (inQuotes s))
writeExp (EStyled ttype es) =
  let contents = writeExps es
  in case ttype of
       TextNormal -> "upright" <> inParens contents
       TextItalic -> "italic" <> inParens contents
       TextBold   -> "bold" <> inParens contents
       TextBoldItalic -> "bold" <> inParens ("italic" <> inParens contents)
       TextMonospace -> "mono" <> inParens contents
       TextSansSerif -> "sans" <> inParens contents
       TextDoubleStruck -> "bb" <> inParens contents
       TextScript -> "cal" <> inParens contents
       TextFraktur -> "frak" <> inParens contents
       TextSansSerifBold -> "bold" <> inParens ("sans" <> inParens contents)
       TextSansSerifBoldItalic -> "bold" <>
         inParens ("italic" <> inParens ("sans" <> inParens contents))
       TextBoldScript -> "bold" <> inParens ("cal" <> inParens contents)
       TextBoldFraktur -> "bold" <> inParens ("frak" <> inParens contents)
       TextSansSerifItalic -> "italic" <> inParens ("sans" <> inParens contents)
writeExp (EBoxed e) = "#box(stroke: black, inset: 3pt, [$ " <> writeExp e <> " $])"
writeExp (ECancel ForwardSlash e) = "cancel(" <> writeExp e <> ")"
writeExp (ECancel BackSlash e) = "cancel(" <> writeExp e <> ", inverted: #true)"
writeExp (ECancel XSlash e) = "cancel(" <> writeExp e <> ", cross: #true)"
writeExp (EPhantom e) = "#hide[$" <> writeExp e <> "$]"
-- A scaled symbol (from \big, \Bigg etc.) is stretched vertically, as in TeX.
-- Scaling it in both directions would make it wider and its strokes heavier.
writeExp (EScaled size e@(ESymbol _ s))
  | not (T.null s) =
  "stretch" <> inParens (escBracket (writeExp e) <> ", size: #" <>
                         tshow (floor (100 * size) :: Int) <> "%")
writeExp (EScaled size e) =
  "#scale(x: " <> tshow (floor (100 * size) :: Int) <>
          "%, y: " <> tshow (floor (100 * size) :: Int) <>
          "%)[$" <> writeExp e <> "$]"
writeExp (EDelimited "(" ")" [ Right (EFraction NoLineFrac x y) ]) =
  "binom(" <> writeExp x <> ", " <> writeExp y <> ")"
writeExp (EDelimited "(" ")" [Right (EArray _aligns rows)])
  | all (\row -> length row == 1) rows = -- vector
  "vec(" <> mkArray (transpose rows) <> ")"
writeExp (EDelimited "(" ")" [Right (EArray _aligns [[xs],[ys]])]) =
  "binom(" <> writeExps xs <> ", " <> writeExps ys <> ")"
writeExp (EDelimited "(" ")" [Right (EArray _aligns rows)]) =
  "mat(delim: \"(\", " <> mkArray rows <> ")"
writeExp (EDelimited "[" "]" [Right (EArray _aligns rows)]) =
  "mat(delim: \"[\", " <> mkArray rows <> ")"
writeExp (EDelimited "{" "}" [Right (EArray _aligns rows)]) =
  "mat(delim: \"{\", " <> mkArray rows <> ")"
writeExp (EDelimited "|" "|" [Right (EArray _aligns rows)]) =
  "mat(delim: \"|\", " <> mkArray rows <> ")"
writeExp (EDelimited "||" "||" [Right (EArray _aligns rows)]) =
  "mat(delim: \"\x2016\", " <> mkArray rows <> ")"
writeExp (EDelimited "\x2016" "\x2016" [Right (EArray _aligns rows)]) =
  "mat(delim: \"\x2016\", " <> mkArray rows <> ")"
writeExp (EDelimited "\x2223" "\x2223" [Right (EArray _aligns rows)]) =
  "mat(delim: \"|\", " <> mkArray rows <> ")"
writeExp (EDelimited "\x2225" "\x2225" [Right (EArray _aligns rows)]) =
  "mat(delim: \"\x2016\", " <> mkArray rows <> ")"
writeExp (EDelimited op "" [Right (EArray (AlignLeft : xs) rows)])
  | all (== AlignLeft) xs =
  "cases" <> inParens("delim: " <> inQuotes op <> mconcat (map toCase rows))
   where toCase = (", " <>) . T.intercalate " & " . map writeExps
writeExp (EDelimited open close es)
  -- lr(...) cannot stretch a delimiter across the rows of an array, so a
  -- one-sided delimiter around an array is left as it was.
  | isDelim open && isDelim close
  , not ((T.null open || T.null close) && any isArray es) =
      if T.null open && T.null close
         then body
         else if matchedPair open close &&  -- see #233
                 not (any (\x -> x == Left open || x == Left close) es)
                 then renderOpen open <> body <> renderClose close
                 -- Within lr(...), a bracket that is not matched by its
                 -- partner must be escaped: otherwise Typst pairs it with
                 -- lr's own parentheses, or reports an unclosed delimiter.
                 -- An empty side (\left. or \right.) is simply omitted, and
                 -- lr stretches the remaining delimiter to fit.
                 else "lr" <> inParens (renderOpen (escBracket open) <> body
                                          <> renderClose (escBracket close))
  | otherwise = esc open <> body <> esc close
  where fromDelimited (Left e)  = "mid(" <> renderSymbol e <> ")"
        fromDelimited (Right e) = writeExp e
        isDelim c = c `elem` ["","(",")","[","]","{","}","|","||","\x2016"]
        isArray (Right EArray{}) = True
        isArray _ = False
        renderOpen e =
          if T.all isAscii e
             then e
             else renderSymbol e <> " "
        renderClose e =
          if T.all isAscii e
             then e
             else " " <> renderSymbol e
        renderSymbol e = fromMaybe (esc e) (M.lookup e typstSymbolMap)
        matchedPair "(" ")" = True
        matchedPair "[" "]" = True
        matchedPair "{" "}" = True
        matchedPair _ _ = False
        body = T.unwords (map fromDelimited es)
writeExp (EArray _aligns rows)
  = T.intercalate "\\\n" $ map mkRow rows
     where mkRow = T.intercalate " & " . map writeExps

mkArray :: [[[Exp]]] -> Text
mkArray rows =
  T.intercalate "; " $ map mkRow rows
 where
   mkRow = T.intercalate ", " . mkCells . map mkCell
   mkCells cs =
     case cs of
       ("":rest) -> "#none" : rest
       _ -> cs
   mkCell = writeExps

tshow :: Show a => a -> Text
tshow = T.pack . show

typstSymbolMap :: M.Map Text Text
typstSymbolMap = M.fromList $
  ("\776", "dot.double") -- see #231
  : [(s,name) | TS.Sym { TS.symName = name
                       , TS.symText = s
                       , TS.symDeprecation = Nothing
                       } <- TS.typstSymbols]

getAccentCommand :: Text -> Maybe Text
getAccentCommand ac = do
  case ac of
    "`" -> Just "grave"
    "\180" -> Just "acute"
    "^" -> Just "hat"
    "~" -> Just "tilde"
    "." -> Just "dot"
    "\168" -> Just "diaer"
    "\175" -> Just "macron"
    "\711" -> Just "caron"
    "\728" -> Just "breve"
    "\733" -> Just "acute.double"
    "\768" -> Just "grave"
    "\769" -> Just "acute"
    "\770" -> Just "hat"
    "\771" -> Just "tilde"
    "\772" -> Just "macron"
    "\773" -> Just "overline"
    "\774" -> Just "breve"
    "\775" -> Just "dot"
    "\776" -> Just "dot.double"
    "\777" -> Just "harpoon"
    "\778" -> Just "circle"
    "\779" -> Just "acute.double"
    "\780" -> Just "caron"
    "\781" -> Just "overline"
    "\x2218" -> Just "circle"
    "\x2192" -> Just "arrow"
    "\x2190" -> Just "arrow.l"
    "\8254" -> Just "macron"
    "\8400" -> Just "harpoon.lt"
    "\8401" -> Just "harpoon"
    "\8406" -> Just "arrow.l"
    "\8407" -> Just "arrow"
    "\8417" -> Just "arrow.l.r"
    _ -> Nothing


removePointZero :: String -> String
removePointZero s =
  let (as,bs) = break (=='.') s
  in case bs of
       '.':xs | all (=='0') xs -> as
       _ -> s
