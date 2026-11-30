{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# LANGUAGE NoOverloadedStrings #-}
{-# OPTIONS_GHC -O2 #-}

-- | JavaScript pretty printer — renders a parsed AST back to source text.
--
-- Produces semantically equivalent JavaScript output from an AST, preserving
-- comments and whitespace annotations. Uses 'Blaze.ByteString.Builder' for
-- efficient incremental output with zero-copy 'ByteString' rendering.
--
-- ==== Rendering Targets
--
--   * 'renderToString' — most convenient, returns 'String'
--   * 'renderToText' — returns lazy 'Text', avoids String allocation overhead
--   * 'renderJS' — returns 'Builder' for composition with other blaze-builder output
--
-- ==== Whitespace and Formatting
--
-- The printer preserves the whitespace and comment annotations stored in
-- 'JSAnnot' nodes throughout the AST. This means a round-trip
-- @parse . renderToString@ produces output that is semantically identical
-- and whitespace-equivalent to the original source (modulo minification).
--
-- ==== Usage
--
-- @
-- import Language.JavaScript.Parser (parse)
-- import Language.JavaScript.Pretty.Printer (renderToString)
--
-- roundTrip :: String -> String
-- roundTrip src = case parse src "input.js" of
--   Right ast -> renderToString ast
--   Left err  -> err
-- @
--
-- @since 0.6.0.0
module Language.JavaScript.Pretty.Printer
  ( -- * Printing
    renderJS,
    renderToString,
    renderToText,
  )
where

import Blaze.ByteString.Builder (Builder, fromByteString, toLazyByteString)
import Data.ByteString (ByteString)
import qualified Data.ByteString.Char8 as BS8
import Data.Char (intToDigit)
#if ! MIN_VERSION_base(4,13,0)
import Data.Monoid (mempty)
import Data.Semigroup ((<>))
#endif

import qualified Blaze.ByteString.Builder.Char.Utf8 as BS
import Data.List (foldl')
import Data.Text.Lazy (Text)
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as LT
import Language.JavaScript.Parser.AST
import Language.JavaScript.Parser.SrcLocation
import Language.JavaScript.Parser.Token
import Numeric (showHex, showIntAtBase)

-- ---------------------------------------------------------------------

data PosAccum = PosAccum (Int, Int) Builder

-- ---------------------------------------------------------------------
-- Pretty printer stuff via blaze-builder

str :: String -> Builder
str = BS.fromString

-- | Render a Double as compact JavaScript source text.
-- Whole numbers render without decimal point for exact round-trip on integers.
renderDouble :: Double -> String
renderDouble d
  | d == fromIntegral n && abs d < 1e15 = show n
  | otherwise = show d
  where
    n = round d :: Integer

-- | Render an Integer as hexadecimal with @0x@ prefix.
renderHex :: Integer -> String
renderHex n = "0x" <> showHex n ""

-- | Render an Integer as binary with @0b@ prefix.
renderBinary :: Integer -> String
renderBinary n = "0b" <> showIntAtBase 2 intToDigit n ""

-- | Render an Integer as octal with @0o@ prefix.
renderOctal :: Integer -> String
renderOctal n = "0o" <> showIntAtBase 8 intToDigit n ""

-- | Render a BigInt value as decimal digits followed by @n@.
renderBigInt :: Integer -> String
renderBigInt n = show n <> "n"

-- ---------------------------------------------------------------------

-- | Render a JavaScript AST to a 'Builder'.
--
-- This is the lowest-level rendering function, returning a blaze-builder
-- 'Builder' for composition with other blaze-builder output or for
-- custom serialization. Use 'renderToString' or 'renderToText' for
-- convenience.
renderJS :: JSAST -> Builder
renderJS node = bb
  where
    PosAccum _ bb = PosAccum (1, 1) mempty |> node

-- | Render a JavaScript AST to a 'String'.
--
-- This is the most convenient rendering function. For better performance
-- in production code, prefer 'renderToText' to avoid the intermediate
-- String allocation.
renderToString :: JSAST -> String
renderToString js = TL.unpack (LT.decodeUtf8 (toLazyByteString (renderJS js)))

-- | Render a JavaScript AST to lazy 'Text'.
--
-- More efficient than 'renderToString' as it avoids the intermediate
-- String allocation. Uses UTF-8 decoding of the builder output.
renderToText :: JSAST -> Text
renderToText = LT.decodeUtf8 . toLazyByteString . renderJS

-- | Typeclass for rendering AST nodes to JavaScript source.
--
-- Each AST node type implements this class to define how it is serialized
-- back to JavaScript text. The rendering uses a left-fold accumulator
-- pattern via '(|>)' for efficient incremental output.
class RenderJS a where
  -- | Render an AST node, accumulating output into the 'PosAccum'.
  (|>) :: PosAccum -> a -> PosAccum

instance RenderJS JSAST where
  (|>) pacc (JSAstProgram xs a) = pacc |> xs |> a
  (|>) pacc (JSAstModule xs a) = pacc |> xs |> a
  (|>) pacc (JSAstStatement s a) = pacc |> s |> a
  (|>) pacc (JSAstExpression e a) = pacc |> e |> a
  (|>) pacc (JSAstLiteral x a) = pacc |> x |> a

instance RenderJS JSExpression where
  -- Terminals
  (|>) pacc (JSIdentifier annot s) = pacc |> annot |> s
  (|>) pacc (JSDecimal annot d) = pacc |> annot |> renderDouble d
  (|>) pacc (JSLiteral annot l) = pacc |> annot |> l
  (|>) pacc (JSHexInteger annot n) = pacc |> annot |> renderHex n
  (|>) pacc (JSBinaryInteger annot n) = pacc |> annot |> renderBinary n
  (|>) pacc (JSOctal annot n) = pacc |> annot |> renderOctal n
  (|>) pacc (JSStringLiteral annot s) = pacc |> annot |> s
  (|>) pacc (JSRegEx annot s) = pacc |> annot |> s
  -- Non-Terminals
  (|>) pacc (JSArrayLiteral als xs ars) = pacc |> als |> "[" |> xs |> ars |> "]"
  (|>) pacc (JSArrowExpression xs a x) = pacc |> xs |> a |> "=>" |> x
  (|>) pacc (JSAssignExpression lhs op rhs) = pacc |> lhs |> op |> rhs
  (|>) pacc (JSAwaitExpression a e) = pacc |> a |> "await" |> e
  (|>) pacc (JSCallExpression ex lb xs rb) = pacc |> ex |> lb |> "(" |> xs |> rb |> ")"
  (|>) pacc (JSCallExpressionDot ex os xs) = pacc |> ex |> os |> "." |> xs
  (|>) pacc (JSCallExpressionSquare ex als xs ars) = pacc |> ex |> als |> "[" |> xs |> ars |> "]"
  (|>) pacc (JSClassExpression annot n h lb xs rb) = pacc |> annot |> "class" |> n |> h |> lb |> "{" |> xs |> rb |> "}"
  (|>) pacc (JSCommaExpression le c re) = pacc |> le |> c |> "," |> re
  (|>) pacc (JSExpressionBinary lhs op rhs) = pacc |> lhs |> op |> rhs
  (|>) pacc (JSExpressionParen alp e arp) = pacc |> alp |> "(" |> e |> arp |> ")"
  (|>) pacc (JSExpressionPostfix xs op) = pacc |> xs |> op
  (|>) pacc (JSExpressionTernary cond h v1 c v2) = pacc |> cond |> h |> "?" |> v1 |> c |> ":" |> v2
  (|>) pacc (JSFunctionExpression annot n lb x2s rb x3) = pacc |> annot |> "function" |> n |> lb |> "(" |> x2s |> rb |> ")" |> x3
  (|>) pacc (JSAsyncFunctionExpression async function n lb x2s rb x3) = pacc |> async |> "async" |> function |> "function" |> n |> lb |> "(" |> x2s |> rb |> ")" |> x3
  (|>) pacc (JSAsyncArrowExpression async ps arrow body) = pacc |> async |> "async" |> ps |> arrow |> "=>" |> body
  (|>) pacc (JSAsyncGeneratorExpression async function star n lb x2s rb x3) = pacc |> async |> "async" |> function |> "function" |> star |> "*" |> n |> lb |> "(" |> x2s |> rb |> ")" |> x3
  (|>) pacc (JSGeneratorExpression annot s n lb x2s rb x3) = pacc |> annot |> "function" |> s |> "*" |> n |> lb |> "(" |> x2s |> rb |> ")" |> x3
  (|>) pacc (JSMemberDot xs dot n) = pacc |> xs |> dot |> "." |> n
  (|>) pacc (JSMemberPrivateDot xs dot hash name) = pacc |> xs |> dot |> "." |> hash |> "#" |> name
  (|>) pacc (JSMemberExpression e lb a rb) = pacc |> e |> lb |> "(" |> a |> rb |> ")"
  (|>) pacc (JSMemberNew a e lb xs rb) = pacc |> a |> "new" |> e |> lb |> "(" |> xs |> rb |> ")"
  (|>) pacc (JSMemberSquare xs als e ars) = pacc |> xs |> als |> "[" |> e |> ars |> "]"
  (|>) pacc (JSNewExpression n e) = pacc |> n |> "new" |> e
  (|>) pacc (JSObjectLiteral alb xs arb) = pacc |> alb |> "{" |> xs |> arb |> "}"
  (|>) pacc (JSTemplateLiteral t a h ps) = pacc |> t |> a |> h |> ps
  (|>) pacc (JSUnaryExpression op x) = pacc |> op |> x
  (|>) pacc (JSVarInitExpression x1 x2) = pacc |> x1 |> x2
  (|>) pacc (JSYieldExpression y x) = pacc |> y |> "yield" |> x
  (|>) pacc (JSYieldFromExpression y s x) = pacc |> y |> "yield" |> s |> "*" |> x
  (|>) pacc (JSImportMeta i d) = pacc |> i |> "import" |> d |> ".meta"
  (|>) pacc (JSImportCall i lb expr rb) = pacc |> i |> "import" |> lb |> "(" |> expr |> rb |> ")"
  (|>) pacc (JSPrivateIdentifier a name) = pacc |> a |> "#" |> name
  (|>) pacc (JSSpreadExpression a e) = pacc |> a |> "..." |> e
  (|>) pacc (JSBigIntLiteral annot n) = pacc |> annot |> renderBigInt n
  (|>) pacc (JSOptionalMemberDot e a p) = pacc |> e |> a |> "?." |> p
  (|>) pacc (JSOptionalMemberSquare e a1 p a2) = pacc |> e |> a1 |> "?.[" |> p |> a2 |> "]"
  (|>) pacc (JSOptionalCallExpression e a1 args a2) = pacc |> e |> a1 |> "?.(" |> args |> a2 |> ")"

instance RenderJS JSArrowParameterList where
  (|>) pacc (JSUnparenthesizedArrowParameter p) = pacc |> p
  (|>) pacc (JSParenthesizedArrowParameterList lb ps rb) = pacc |> lb |> "(" |> ps |> rb |> ")"

instance RenderJS JSConciseBody where
  (|>) pacc (JSConciseFunctionBody block) = pacc |> block
  (|>) pacc (JSConciseExpressionBody expr) = pacc |> expr

-- -----------------------------------------------------------------------------
-- Need an instance of RenderJS for every component of every JSExpression or JSAnnot
-- constuctor.
-- -----------------------------------------------------------------------------

instance RenderJS JSAnnot where
  (|>) pacc (JSAnnot p cs) = pacc |> cs |> p
  (|>) pacc JSNoAnnot = pacc
  (|>) pacc JSAnnotSpace = pacc |> " "

instance RenderJS String where
  (|>) (PosAccum (r, c) bb) s = PosAccum (r', c') (bb <> str s)
    where
      (r', c') = foldl' (\(row, col) ch -> go (row, col) ch) (r, c) s

      go (rx, _) '\n' = (rx + 1, 1)
      go (rx, cx) '\t' = (rx, cx + 8)
      go (rx, cx) _ = (rx, cx + 1)

-- | Zero-copy rendering of ByteString values directly into the Builder.
--
-- This is the primary performance benefit of the ByteString AST migration:
-- 'fromByteString' performs a zero-copy insertion into the output buffer,
-- avoiding the per-character encoding that 'fromString' requires.
instance RenderJS ByteString where
  (|>) (PosAccum (r, c) bb) bs = PosAccum (r', c') (bb <> fromByteString bs)
    where
      (r', c') = BS8.foldl' (\(row, col) ch -> go (row, col) ch) (r, c) bs

      go (rx, _) '\n' = (rx + 1, 1)
      go (rx, cx) '\t' = (rx, cx + 8)
      go (rx, cx) _ = (rx, cx + 1)

instance RenderJS TokenPosn where
  (|>) (PosAccum (lcur, ccur) bb) (TokenPn _ ltgt ctgt) = PosAccum (lnew, cnew) (bb <> bb')
    where
      (bbline, ccur') = if lcur < ltgt then (str (replicate (ltgt - lcur) '\n'), 1) else (mempty, ccur)
      bbcol = if ccur' < ctgt then str (replicate (ctgt - ccur') ' ') else mempty
      bb' = bbline <> bbcol
      lnew = max lcur ltgt
      cnew = max ccur' ctgt

instance RenderJS [CommentAnnotation] where
  (|>) = foldl' (|>)

instance RenderJS CommentAnnotation where
  (|>) pacc NoComment = pacc
  (|>) pacc (CommentA p s) = pacc |> p |> s
  (|>) pacc (WhiteSpace p s) = pacc |> p |> s
  (|>) pacc (JSDocA _ _) = pacc

instance RenderJS [JSExpression] where
  (|>) = foldl' (|>)

instance RenderJS JSBinOp where
  (|>) pacc (JSBinOpAnd annot) = pacc |> annot |> "&&"
  (|>) pacc (JSBinOpBitAnd annot) = pacc |> annot |> "&"
  (|>) pacc (JSBinOpBitOr annot) = pacc |> annot |> "|"
  (|>) pacc (JSBinOpBitXor annot) = pacc |> annot |> "^"
  (|>) pacc (JSBinOpDivide annot) = pacc |> annot |> "/"
  (|>) pacc (JSBinOpEq annot) = pacc |> annot |> "=="
  (|>) pacc (JSBinOpExponentiation annot) = pacc |> annot |> "**"
  (|>) pacc (JSBinOpGe annot) = pacc |> annot |> ">="
  (|>) pacc (JSBinOpGt annot) = pacc |> annot |> ">"
  (|>) pacc (JSBinOpIn annot) = pacc |> annot |> "in"
  (|>) pacc (JSBinOpInstanceOf annot) = pacc |> annot |> "instanceof"
  (|>) pacc (JSBinOpLe annot) = pacc |> annot |> "<="
  (|>) pacc (JSBinOpLsh annot) = pacc |> annot |> "<<"
  (|>) pacc (JSBinOpLt annot) = pacc |> annot |> "<"
  (|>) pacc (JSBinOpMinus annot) = pacc |> annot |> "-"
  (|>) pacc (JSBinOpMod annot) = pacc |> annot |> "%"
  (|>) pacc (JSBinOpNeq annot) = pacc |> annot |> "!="
  (|>) pacc (JSBinOpOf annot) = pacc |> annot |> "of"
  (|>) pacc (JSBinOpOr annot) = pacc |> annot |> "||"
  (|>) pacc (JSBinOpPlus annot) = pacc |> annot |> "+"
  (|>) pacc (JSBinOpRsh annot) = pacc |> annot |> ">>"
  (|>) pacc (JSBinOpStrictEq annot) = pacc |> annot |> "==="
  (|>) pacc (JSBinOpStrictNeq annot) = pacc |> annot |> "!=="
  (|>) pacc (JSBinOpTimes annot) = pacc |> annot |> "*"
  (|>) pacc (JSBinOpUrsh annot) = pacc |> annot |> ">>>"
  (|>) pacc (JSBinOpNullishCoalescing annot) = pacc |> annot |> "??"

instance RenderJS JSUnaryOp where
  (|>) pacc (JSUnaryOpDecr annot) = pacc |> annot |> "--"
  (|>) pacc (JSUnaryOpDelete annot) = pacc |> annot |> "delete"
  (|>) pacc (JSUnaryOpIncr annot) = pacc |> annot |> "++"
  (|>) pacc (JSUnaryOpMinus annot) = pacc |> annot |> "-"
  (|>) pacc (JSUnaryOpNot annot) = pacc |> annot |> "!"
  (|>) pacc (JSUnaryOpPlus annot) = pacc |> annot |> "+"
  (|>) pacc (JSUnaryOpTilde annot) = pacc |> annot |> "~"
  (|>) pacc (JSUnaryOpTypeof annot) = pacc |> annot |> "typeof"
  (|>) pacc (JSUnaryOpVoid annot) = pacc |> annot |> "void"

instance RenderJS JSAssignOp where
  (|>) pacc (JSAssign annot) = pacc |> annot |> "="
  (|>) pacc (JSTimesAssign annot) = pacc |> annot |> "*="
  (|>) pacc (JSDivideAssign annot) = pacc |> annot |> "/="
  (|>) pacc (JSModAssign annot) = pacc |> annot |> "%="
  (|>) pacc (JSPlusAssign annot) = pacc |> annot |> "+="
  (|>) pacc (JSMinusAssign annot) = pacc |> annot |> "-="
  (|>) pacc (JSLshAssign annot) = pacc |> annot |> "<<="
  (|>) pacc (JSRshAssign annot) = pacc |> annot |> ">>="
  (|>) pacc (JSUrshAssign annot) = pacc |> annot |> ">>>="
  (|>) pacc (JSBwAndAssign annot) = pacc |> annot |> "&="
  (|>) pacc (JSBwXorAssign annot) = pacc |> annot |> "^="
  (|>) pacc (JSBwOrAssign annot) = pacc |> annot |> "|="
  (|>) pacc (JSLogicalAndAssign annot) = pacc |> annot |> "&&="
  (|>) pacc (JSLogicalOrAssign annot) = pacc |> annot |> "||="
  (|>) pacc (JSNullishAssign annot) = pacc |> annot |> "??="
  (|>) pacc (JSExponentiationAssign annot) = pacc |> annot |> "**="

instance RenderJS JSSemi where
  (|>) pacc (JSSemi annot) = pacc |> annot |> ";"
  (|>) pacc JSSemiAuto = pacc

instance RenderJS JSTryCatch where
  (|>) pacc (JSCatch anc alb x1 arb x3) = pacc |> anc |> "catch" |> alb |> "(" |> x1 |> arb |> ")" |> x3
  (|>) pacc (JSCatchIf anc alb x1 aif ex arb x3) = pacc |> anc |> "catch" |> alb |> "(" |> x1 |> aif |> "if" |> ex |> arb |> ")" |> x3
  (|>) pacc (JSCatchNoParam anc x3) = pacc |> anc |> "catch" |> x3

instance RenderJS [JSTryCatch] where
  (|>) = foldl' (|>)

instance RenderJS JSTryFinally where
  (|>) pacc (JSFinally annot x) = pacc |> annot |> "finally" |> x
  (|>) pacc JSNoFinally = pacc

instance RenderJS JSSwitchParts where
  (|>) pacc (JSCase annot x1 c x2s) = pacc |> annot |> "case" |> x1 |> c |> ":" |> x2s
  (|>) pacc (JSDefault annot c xs) = pacc |> annot |> "default" |> c |> ":" |> xs

instance RenderJS [JSSwitchParts] where
  (|>) = foldl' (|>)

instance RenderJS JSStatement where
  (|>) pacc (JSStatementBlock alb blk arb s) = pacc |> alb |> "{" |> blk |> arb |> "}" |> s
  (|>) pacc (JSBreak annot mi s) = pacc |> annot |> "break" |> mi |> s
  (|>) pacc (JSClass annot n h lb xs rb s) = pacc |> annot |> "class" |> n |> h |> lb |> "{" |> xs |> rb |> "}" |> s
  (|>) pacc (JSContinue annot mi s) = pacc |> annot |> "continue" |> mi |> s
  (|>) pacc (JSConstant annot xs s) = pacc |> annot |> "const" |> xs |> s
  (|>) pacc (JSDoWhile ad x1 aw alb x2 arb x3) = pacc |> ad |> "do" |> x1 |> aw |> "while" |> alb |> "(" |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSEmptyStatement a) = pacc |> a |> ";"
  (|>) pacc (JSFor af alb x1s s1 x2s s2 x3s arb x4) = pacc |> af |> "for" |> alb |> "(" |> x1s |> s1 |> ";" |> x2s |> s2 |> ";" |> x3s |> arb |> ")" |> x4
  (|>) pacc (JSForIn af alb x1s i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> x1s |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForVar af alb v x1s s1 x2s s2 x3s arb x4) = pacc |> af |> "for" |> alb |> "(" |> v |> "var" |> x1s |> s1 |> ";" |> x2s |> s2 |> ";" |> x3s |> arb |> ")" |> x4
  (|>) pacc (JSForVarIn af alb v x1 i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> v |> "var" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForLet af alb v x1s s1 x2s s2 x3s arb x4) = pacc |> af |> "for" |> alb |> "(" |> v |> "let" |> x1s |> s1 |> ";" |> x2s |> s2 |> ";" |> x3s |> arb |> ")" |> x4
  (|>) pacc (JSForLetIn af alb v x1 i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> v |> "let" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForLetOf af alb v x1 i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> v |> "let" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForConst af alb v x1s s1 x2s s2 x3s arb x4) = pacc |> af |> "for" |> alb |> "(" |> v |> "const" |> x1s |> s1 |> ";" |> x2s |> s2 |> ";" |> x3s |> arb |> ")" |> x4
  (|>) pacc (JSForConstIn af alb v x1 i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> v |> "const" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForConstOf af alb v x1 i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> v |> "const" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForOf af alb x1s i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> x1s |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForVarOf af alb v x1 i x2 arb x3) = pacc |> af |> "for" |> alb |> "(" |> v |> "var" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSAsyncFunction aa af n alb x2s arb x3 s) = pacc |> aa |> "async" |> af |> "function" |> n |> alb |> "(" |> x2s |> arb |> ")" |> x3 |> s
  (|>) pacc (JSFunction af n alb x2s arb x3 s) = pacc |> af |> "function" |> n |> alb |> "(" |> x2s |> arb |> ")" |> x3 |> s
  (|>) pacc (JSGenerator af as n alb x2s arb x3 s) = pacc |> af |> "function" |> as |> "*" |> n |> alb |> "(" |> x2s |> arb |> ")" |> x3 |> s
  (|>) pacc (JSIf annot alb x1 arb x2s) = pacc |> annot |> "if" |> alb |> "(" |> x1 |> arb |> ")" |> x2s
  (|>) pacc (JSIfElse annot alb x1 arb x2s ea x3s) = pacc |> annot |> "if" |> alb |> "(" |> x1 |> arb |> ")" |> x2s |> ea |> "else" |> x3s
  (|>) pacc (JSLabelled l c v) = pacc |> l |> c |> ":" |> v
  (|>) pacc (JSLet annot xs s) = pacc |> annot |> "let" |> xs |> s
  (|>) pacc (JSExpressionStatement l s) = pacc |> l |> s
  (|>) pacc (JSAssignStatement lhs op rhs s) = pacc |> lhs |> op |> rhs |> s
  (|>) pacc (JSMethodCall e lp a rp s) = pacc |> e |> lp |> "(" |> a |> rp |> ")" |> s
  (|>) pacc (JSReturn annot me s) = pacc |> annot |> "return" |> me |> s
  (|>) pacc (JSSwitch annot alp x arp alb x2 arb s) = pacc |> annot |> "switch" |> alp |> "(" |> x |> arp |> ")" |> alb |> "{" |> x2 |> arb |> "}" |> s
  (|>) pacc (JSThrow annot x s) = pacc |> annot |> "throw" |> x |> s
  (|>) pacc (JSTry annot tb tcs tf) = pacc |> annot |> "try" |> tb |> tcs |> tf
  (|>) pacc (JSVariable annot xs s) = pacc |> annot |> "var" |> xs |> s
  (|>) pacc (JSWhile annot alp x1 arp x2) = pacc |> annot |> "while" |> alp |> "(" |> x1 |> arp |> ")" |> x2
  (|>) pacc (JSWith annot alp x1 arp x s) = pacc |> annot |> "with" |> alp |> "(" |> x1 |> arp |> ")" |> x |> s
  (|>) pacc (JSDebugger annot s) = pacc |> annot |> "debugger" |> s
  (|>) pacc (JSAsyncGenerator aa af as n alb x2s arb x3 s) = pacc |> aa |> "async" |> af |> "function" |> as |> "*" |> n |> alb |> "(" |> x2s |> arb |> ")" |> x3 |> s
  (|>) pacc (JSForAwaitOf af aw alb x1 i x2 arb x3) = pacc |> af |> "for" |> aw |> "await" |> alb |> "(" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForAwaitVarOf af aw alb v x1 i x2 arb x3) = pacc |> af |> "for" |> aw |> "await" |> alb |> "(" |> v |> "var" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForAwaitLetOf af aw alb v x1 i x2 arb x3) = pacc |> af |> "for" |> aw |> "await" |> alb |> "(" |> v |> "let" |> x1 |> i |> x2 |> arb |> ")" |> x3
  (|>) pacc (JSForAwaitConstOf af aw alb v x1 i x2 arb x3) = pacc |> af |> "for" |> aw |> "await" |> alb |> "(" |> v |> "const" |> x1 |> i |> x2 |> arb |> ")" |> x3

instance RenderJS [JSStatement] where
  (|>) = foldl' (|>)

instance RenderJS [JSModuleItem] where
  (|>) = foldl' (|>)

instance RenderJS JSModuleItem where
  (|>) pacc (JSModuleImportDeclaration annot decl) = pacc |> annot |> "import" |> decl
  (|>) pacc (JSModuleExportDeclaration annot decl) = pacc |> annot |> "export" |> decl
  (|>) pacc (JSModuleStatementListItem s) = pacc |> s

instance RenderJS JSBlock where
  (|>) pacc (JSBlock alb stmts arb) = pacc |> alb |> "{" |> stmts |> arb |> "}"

instance RenderJS JSObjectProperty where
  (|>) pacc (JSPropertyNameandValue n c vs) = pacc |> n |> c |> ":" |> vs
  (|>) pacc (JSPropertyIdentRef a s) = pacc |> a |> s
  (|>) pacc (JSPropertyIdentInit a s ea e) = pacc |> a |> s |> ea |> "=" |> e
  (|>) pacc (JSObjectMethod m) = pacc |> m
  (|>) pacc (JSObjectSpread a expr) = pacc |> a |> "..." |> expr

instance RenderJS JSMethodDefinition where
  (|>) pacc (JSMethodDefinition n alp ps arp b) = pacc |> n |> alp |> "(" |> ps |> arp |> ")" |> b
  (|>) pacc (JSGeneratorMethodDefinition s n alp ps arp b) = pacc |> s |> "*" |> n |> alp |> "(" |> ps |> arp |> ")" |> b
  (|>) pacc (JSAsyncMethodDefinition s n alp ps arp b) = pacc |> s |> "async" |> bareSeparator n |> n |> alp |> "(" |> ps |> arp |> ")" |> b
  (|>) pacc (JSPropertyAccessor s n alp ps arp b) = pacc |> s |> n |> alp |> "(" |> ps |> arp |> ")" |> b

instance RenderJS JSPropertyName where
  (|>) pacc (JSPropertyIdent a s) = pacc |> a |> s
  (|>) pacc (JSPropertyString a s) = pacc |> a |> s
  (|>) pacc (JSPropertyNumber a s) = pacc |> a |> s
  (|>) pacc (JSPropertyComputed lb x rb) = pacc |> lb |> "[" |> x |> rb |> "]"

-- | The space a synthesised property name needs after a keyword
-- (@async m@). A parsed name carries its own source whitespace in its
-- annotation, so adding one there would double it (@async  m@).
bareSeparator :: JSPropertyName -> String
bareSeparator n = case propertyNameAnnot n of
  JSNoAnnot -> " "
  _ -> ""
  where
    propertyNameAnnot (JSPropertyIdent a _) = a
    propertyNameAnnot (JSPropertyString a _) = a
    propertyNameAnnot (JSPropertyNumber a _) = a
    propertyNameAnnot (JSPropertyComputed a _ _) = a

instance RenderJS JSAccessor where
  (|>) pacc (JSAccessorGet annot) = pacc |> annot |> "get"
  (|>) pacc (JSAccessorSet annot) = pacc |> annot |> "set"

instance RenderJS JSArrayElement where
  (|>) pacc (JSArrayElement e) = pacc |> e
  (|>) pacc (JSArrayComma a) = pacc |> a |> ","

instance RenderJS [JSArrayElement] where
  (|>) = foldl' (|>)

instance RenderJS JSImportDeclaration where
  (|>) pacc (JSImportDeclaration imp from attrs annot) = pacc |> imp |> from |> attrs |> annot
  (|>) pacc (JSImportDeclarationBare annot m attrs s) = pacc |> annot |> m |> attrs |> s

instance RenderJS JSImportClause where
  (|>) pacc (JSImportClauseDefault x) = pacc |> x
  (|>) pacc (JSImportClauseNameSpace x) = pacc |> x
  (|>) pacc (JSImportClauseNamed x) = pacc |> x
  (|>) pacc (JSImportClauseDefaultNameSpace x1 annot x2) = pacc |> x1 |> annot |> "," |> x2
  (|>) pacc (JSImportClauseDefaultNamed x1 annot x2) = pacc |> x1 |> annot |> "," |> x2

instance RenderJS JSFromClause where
  (|>) pacc (JSFromClause from annot m) = pacc |> from |> "from" |> annot |> m

instance RenderJS JSImportNameSpace where
  (|>) pacc (JSImportNameSpace star annot x) = pacc |> star |> annot |> "as" |> x

instance RenderJS JSImportsNamed where
  (|>) pacc (JSImportsNamed lb xs rb) = pacc |> lb |> "{" |> xs |> rb |> "}"

instance RenderJS JSImportSpecifier where
  (|>) pacc (JSImportSpecifier x1) = pacc |> x1
  (|>) pacc (JSImportSpecifierAs x1 annot x2) = pacc |> x1 |> annot |> "as" |> x2

instance RenderJS (Maybe JSImportAttributes) where
  (|>) pacc Nothing = pacc
  (|>) pacc (Just attrs) = pacc |> " with " |> attrs

instance RenderJS JSImportAttributes where
  (|>) pacc (JSImportAttributes lb attrs rb) = pacc |> lb |> "{" |> attrs |> rb |> "}"

instance RenderJS JSImportAttribute where
  (|>) pacc (JSImportAttribute key colon value) = pacc |> key |> colon |> ":" |> value

instance RenderJS JSExportDeclaration where
  (|>) pacc (JSExportAllFrom star from semi) = pacc |> star |> from |> semi
  (|>) pacc (JSExportAllAsFrom star as ident from semi) = pacc |> star |> as |> "as" |> ident |> from |> semi
  (|>) pacc (JSExport x1 s) = pacc |> x1 |> s
  (|>) pacc (JSExportDefault ann stmt s) = pacc |> ann |> "default" |> " " |> stmt |> s
  (|>) pacc (JSExportLocals xs semi) = pacc |> xs |> semi
  (|>) pacc (JSExportFrom xs from semi) = pacc |> xs |> from |> semi

instance RenderJS JSExportClause where
  (|>) pacc (JSExportClause alb JSLNil arb) = pacc |> alb |> "{" |> arb |> "}"
  (|>) pacc (JSExportClause alb s arb) = pacc |> alb |> "{" |> s |> arb |> "}"

instance RenderJS JSExportSpecifier where
  (|>) pacc (JSExportSpecifier i) = pacc |> i
  (|>) pacc (JSExportSpecifierAs x1 annot x2) = pacc |> x1 |> annot |> "as" |> x2

instance RenderJS a => RenderJS (JSCommaList a) where
  (|>) pacc (JSLCons pl a i) = pacc |> pl |> a |> "," |> i
  (|>) pacc (JSLOne i) = pacc |> i
  (|>) pacc JSLNil = pacc

instance RenderJS a => RenderJS (JSCommaTrailingList a) where
  (|>) pacc (JSCTLComma xs a) = pacc |> xs |> a |> ","
  (|>) pacc (JSCTLNone xs) = pacc |> xs

instance RenderJS JSIdent where
  (|>) pacc (JSIdentName a s) = pacc |> a |> s
  (|>) pacc JSIdentNone = pacc

instance RenderJS (Maybe JSExpression) where
  (|>) pacc (Just e) = pacc |> e
  (|>) pacc Nothing = pacc

instance RenderJS JSVarInitializer where
  (|>) pacc (JSVarInit a x) = pacc |> a |> "=" |> x
  (|>) pacc JSVarInitNone = pacc

instance RenderJS [JSTemplatePart] where
  (|>) = foldl' (|>)

instance RenderJS JSTemplatePart where
  (|>) pacc (JSTemplatePart e a s) = pacc |> e |> a |> s

instance RenderJS JSClassHeritage where
  (|>) pacc (JSExtends a e) = pacc |> a |> "extends" |> e
  (|>) pacc JSExtendsNone = pacc

instance RenderJS [JSClassElement] where
  (|>) = foldl' (|>)

instance RenderJS JSClassElement where
  (|>) pacc (JSClassInstanceMethod m) = pacc |> m
  (|>) pacc (JSClassStaticMethod a m) = pacc |> a |> "static" |> m
  (|>) pacc (JSClassSemi a) = pacc |> a |> ";"
  (|>) pacc (JSPrivateField a name _ Nothing s) = pacc |> a |> "#" |> name |> s
  (|>) pacc (JSPrivateField a name eq (Just initializer) s) = pacc |> a |> "#" |> name |> eq |> "=" |> initializer |> s
  (|>) pacc (JSPrivateMethod a name lp params rp block) = pacc |> a |> "#" |> name |> lp |> params |> rp |> block
  (|>) pacc (JSPrivateAccessor accessor a name lp params rp block) = pacc |> accessor |> a |> "#" |> name |> lp |> params |> rp |> block
  (|>) pacc (JSClassField name _eq Nothing s) = pacc |> name |> s
  (|>) pacc (JSClassField name eq (Just initializer) s) = pacc |> name |> eq |> "=" |> initializer |> s
  (|>) pacc (JSClassStaticField sa name _eq Nothing s) = pacc |> sa |> "static" |> name |> s
  (|>) pacc (JSClassStaticField sa name eq (Just initializer) s) = pacc |> sa |> "static" |> name |> eq |> "=" |> initializer |> s
  (|>) pacc (JSClassStaticBlock sa block) = pacc |> sa |> "static" |> block
  (|>) pacc (JSAsyncGeneratorMethodDefinition async star name lp params rp block) = pacc |> async |> "async" |> star |> "*" |> name |> lp |> "(" |> params |> rp |> ")" |> block

-- EOF
