{-# LANGUAGE OverloadedStrings #-}
{- |
   Module      : Text.TeXMath.Readers.XML
   License     : GNU GPL, version 2 or above

Parses XML with fast-xml and returns the result as a "Text.XML.Light"
element, the type the MathML and OMML readers work on.

The tree is the one "Text.XML.Light" would build for the same
well-formed input: names carry their namespace URI, unprefixed
attributes have none, namespace declarations are kept as attributes,
comments and processing instructions are dropped, and adjacent text
is merged. An element's line number is that of its start tag.
-}
module Text.TeXMath.Readers.XML (parseXMLElement) where

import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as BC
import qualified Data.ByteString.Unsafe as BU
import Foreign.Ptr (minusPtr)
import System.IO.Unsafe (unsafeDupablePerformIO)
import qualified Data.Map as M
import Data.Maybe (fromMaybe)
import qualified Data.Text as T
import Data.Text.Encoding (decodeUtf8, encodeUtf8)
import qualified Text.XML.Fast as X
import Text.TeXMath.Readers.MathML.EntityMap (entityList)
import qualified Text.XML.Light as XL

-- | Parse a document and return its root element. The MathML entities
-- (such as @&alpha;@) are available without a DTD.
parseXMLElement :: T.Text -> Either T.Text XL.Element
parseXMLElement t =
  case X.parseWith opts src of
    Left e -> Left (T.pack (X.renderError e))
    Right doc -> Right (element src ([], Nothing) (X.docRoot doc))
  where
    src = encodeUtf8 (dropXmlDecl t)
    opts = X.defaultParseOptions { X.optExtraEntities = extraEntities }

extraEntities :: M.Map B.ByteString X.EntityText
extraEntities = M.fromList
  [ (encodeUtf8 k, X.entityText v) | (k, v) <- M.toList entityList ]

-- The text is already decoded, so the XML declaration, which may name
-- another encoding, is dropped before parsing the UTF-8 bytes. The line
-- break after it stays, so line numbers do not change.
dropXmlDecl :: T.Text -> T.Text
dropXmlDecl t0 =
  let t = fromMaybe t0 (T.stripPrefix "\xFEFF" t0)
  in case T.stripPrefix "<?xml" t of
       Just rest
         | Just (c, _) <- T.uncons rest
         , c == ' ' || c == '\t' || c == '\n' || c == '\r'
         , (_, after) <- T.breakOn "?>" rest
         , not (T.null after)
         -> T.drop 2 after
       _ -> t0

-- Prefix to URI bindings in scope, and the default namespace.
type NSInfo = ([(String, String)], Maybe String)

element :: B.ByteString -> NSInfo -> X.Element -> XL.Element
element src ns (X.Element n as cs) =
  XL.Element { XL.elName = annotName ns' (qname n)
             , XL.elAttribs = map (annotAttr ns') attrs
             , XL.elContent = content src ns' cs
             , XL.elLine = lineOf src n }
  where
    attrs = [XL.Attr (qname k) (str v) | X.Attribute k v <- as]
    ns' = foldr addNS ns attrs

content :: B.ByteString -> NSInfo -> [X.Node] -> [XL.Content]
content src ns = merge . concatMap node
  where
    node (X.NodeElement e) = [XL.Elem (element src ns e)]
    node (X.NodeText t) = [XL.Text (XL.CData XL.CDataText (str t) Nothing)]
    node (X.NodeCData t) =
      [XL.Text (XL.CData XL.CDataVerbatim (str t) Nothing)]
    node _ = []
    -- text on both sides of a dropped comment becomes one piece
    merge (XL.Text a : XL.Text b : rest)
      | XL.cdVerbatim a == XL.cdVerbatim b =
          merge (XL.Text a { XL.cdData = XL.cdData a ++ XL.cdData b } : rest)
    merge (x : rest) = x : merge rest
    merge [] = []

-- | The line of an element, from its name. fast-xml returns names as
-- slices of the input, so the name's position in the input buffer is
-- the position of the start tag. Computed only when the line is used.
lineOf :: B.ByteString -> B.ByteString -> Maybe XL.Line
lineOf src n
  | off >= 0 && off <= B.length src =
      Just (fromIntegral (1 + B.count 10 (B.take off src)))
  | otherwise = Nothing
  where
    off = unsafeDupablePerformIO $
      BU.unsafeUseAsCString src $ \p0 ->
        BU.unsafeUseAsCString n $ \p1 -> pure (p1 `minusPtr` p0)

qname :: B.ByteString -> XL.QName
qname n = case BC.elemIndex ':' n of
  Just i -> XL.QName (str (B.drop (i + 1) n)) Nothing (Just (str (B.take i n)))
  Nothing -> XL.QName (str n) Nothing Nothing

str :: B.ByteString -> String
str = T.unpack . decodeUtf8

annotName :: NSInfo -> XL.QName -> XL.QName
annotName (namespaces, defNs) n =
  n { XL.qURI = maybe defNs (`lookup` namespaces) (XL.qPrefix n) }

-- The default namespace does not apply to unprefixed attributes.
annotAttr :: NSInfo -> XL.Attr -> XL.Attr
annotAttr ns a@(XL.Attr k _) = case XL.qPrefix k of
  Nothing -> a
  Just _ -> a { XL.attrKey = annotName ns k }

addNS :: XL.Attr -> NSInfo -> NSInfo
addNS (XL.Attr key val) (ns, def) = case (XL.qPrefix key, XL.qName key) of
  (Nothing, "xmlns") -> (ns, if null val then Nothing else Just val)
  (Just "xmlns", k) -> ((k, val) : ns, def)
  _ -> (ns, def)
