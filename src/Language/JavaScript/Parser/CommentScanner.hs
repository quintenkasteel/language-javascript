{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}
{-# OPTIONS_GHC -O2 -Wno-type-defaults #-}

-- | Two-pass comment scanner for restoring comments to the AST.
--
-- The flatparse parser discards comments during lexing for performance.
-- This module implements a second pass over the raw source to extract
-- comment and whitespace annotations, which are then reattached to
-- AST nodes by matching byte offsets.
--
-- ==== Design
--
-- The scanner is a simple state machine over the source 'ByteString' that:
--
--   * Tracks byte offset position
--   * Skips string literals, template literals, and regex literals
--     to avoid false comment matches inside them
--   * Captures @\/\/...@ line comments and the hashbang line as 'CommentA'
--   * Captures @\/* ... *\/@ block comments as 'CommentA'
--   * Captures whitespace runs (ASCII and Unicode @WhiteSpace@ \/
--     @LineTerminator@ code points, e.g. NBSP, BOM, LS, PS) as 'WhiteSpace'
--   * Returns @[CommentEntry]@ — byte offset paired with annotation
--
-- ==== Why a second scan rather than capturing trivia in the parser
--
-- The parser is a scannerless, backtracking flatparse parser: whitespace
-- and comments are skipped by 'Language.JavaScript.Parser.Lexer.whitespace'
-- at hundreds of call sites, many of them inside alternatives that are
-- later abandoned. Capturing trivia there would need parser state that is
-- rolled back on backtracking (flatparse offers none) or a rewrite of the
-- parser monad, and would put allocation on the hot path of every parse.
-- Rescanning only the trivia afterwards is cheap (one linear pass) and keeps
-- the parser untouched.
--
-- The one thing a trivia scanner cannot decide locally is whether a @/@
-- starts a regular expression literal or is the division operator. That is
-- why the scanner is /parser-guided/: 'scanCommentsWithTokens' receives the
-- byte offsets at which the parser started a token (the offsets of every
-- 'JSAnnot' in the AST, which the caller collects anyway), and uses them as
-- the source of truth. See 'scanCommentsWithTokens' for the exact rule.
--
-- @since 0.8.0.0
module Language.JavaScript.Parser.CommentScanner
  ( -- * Comment Scanning
    scanComments
  , scanCommentsWithTokens
  , scanCommentsGuided
  , CommentEntry(..)
  ) where

import Data.Bits ((.&.), (.|.), shiftL)
import Data.ByteString (ByteString)
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BS8
import qualified Data.ByteString.Unsafe as BSU
import Data.Char (chr)
import Data.IntSet (IntSet)
import qualified Data.IntSet as IntSet
import Language.JavaScript.Parser.Primitives (isLineTerminator, isWhitespace)
import Language.JavaScript.Parser.SrcLocation (TokenPosn(TokenPn))
import Language.JavaScript.Parser.Token (CommentAnnotation(..))

-- | A scanned comment or whitespace entry with its byte offset.
data CommentEntry = CommentEntry
  { ceOffset :: !Int
  , ceAnnotation :: !CommentAnnotation
  } deriving (Show)

-- | Scan source for comments and whitespace annotations, without parser
-- guidance.
--
-- Regex literals are told apart from division purely by the previous
-- significant token (see 'scanCommentsWithTokens'). Prefer
-- 'scanCommentsWithTokens' whenever the token offsets of a successful parse
-- are available; this variant exists for callers that only have the source.
scanComments :: ByteString -> [CommentEntry]
scanComments = scanSource Nothing

-- | Scan source for comments and whitespace annotations, guided by the byte
-- offsets at which the parser started a token.
--
-- Returns a list of 'CommentEntry' values in source order, each containing a
-- byte offset and the corresponding 'CommentAnnotation'.
--
-- ==== Regex literal or division?
--
-- At a @/@ that does not open a comment the scanner first measures the
-- regex literal that would start there, exactly as the parser's regex lexer
-- does (honouring escapes and @[...]@ classes, never crossing a line
-- terminator, followed by ASCII-letter flags). If there is no such literal
-- the @/@ is division. Otherwise, with token offsets available:
--
--   1. A token starting strictly inside that span proves division: no token
--      can start inside a regex literal, while the right operand of a
--      division always starts a token. (The span is therefore only measured
--      up to the next token, which keeps the scan linear.)
--   2. Otherwise, if the first non-whitespace after the @/@ (or @/=@) does
--      not open a comment, it is a regex: for a division, the right operand
--      would be the token that starts there, inside the span — excluded by 1.
--   3. What is left is a regex whose body is whitespace and is immediately
--      followed by @/@ or @*@ (e.g. @/ /*2@ versus @a / /*c*\/ b@). Read as a
--      division, the span ends inside a comment, where no token can start;
--      read as a regex, the operator after it (@*@, @**@, @/@, @/=@) starts a
--      token right at the end of the span, unless a comment starts there. So
--      a token at the end of the span proves a regex, and no token and no
--      comment there proves a division.
--   4. Only a regex followed by a comment that starts right after it
--      (@if (c) / ///c@ versus @a / ///c@) has identical token offsets in
--      both readings. 'scanCommentsGuided' settles it with the offsets of
--      the regex literals the parser produced; 'scanCommentsWithTokens' falls
--      back to the previous-token heuristic.
--
-- The heuristic (also the whole rule for 'scanComments') is the classic
-- lexer one: after an identifier, a literal, @)@, @]@ or a postfix @++@ \/
-- @--@ a @/@ divides; after an operator, a punctuator, @}@, a keyword such
-- as @return@ \/ @typeof@ \/ @case@ \/ @yield@ or at the start of input it
-- begins a regex. A property name after @.@ is never a keyword.
--
-- Getting this wrong is not cosmetic: a quote inside a regex such as
-- @/^[\"']|[\"']$/g@ taken for a string delimiter would desynchronise the
-- scanner for the rest of the input and every later whitespace and comment
-- annotation would be lost — which re-renders as @varw=v@ \/ @function_f(@.
-- As a second line of defence neither a regex nor a string literal is ever
-- allowed to extend past a line terminator, so even a wrong guess (only
-- possible without token offsets) is confined to one line.
--
-- ==== HTML-like comments
--
-- The parser implements the module goal: Annex B HTML-like comments
-- (@\<!--@, @--\>@) are not comments but operators (@a \<!--b@ is
-- @a < !(--b)@), and the scanner treats them the same way.
scanCommentsWithTokens :: IntSet -> ByteString -> [CommentEntry]
scanCommentsWithTokens tokens = scanSource (Just (Guide tokens Nothing))

-- | Like 'scanCommentsWithTokens', additionally given the start offsets of
-- the regex literals in the parse, which decide the one case token offsets
-- cannot (rule 4). The set is only consulted in that case, so it may be
-- computed lazily: it is almost never forced.
scanCommentsGuided :: IntSet -> IntSet -> ByteString -> [CommentEntry]
scanCommentsGuided tokens regexes = scanSource (Just (Guide tokens (Just regexes)))

-- | What the parser tells the scanner: token start offsets and, optionally,
-- regex literal start offsets.
data Guide = Guide !IntSet (Maybe IntSet)

-- | The scanner proper; 'Nothing' means no parser guidance is available.
scanSource :: Maybe Guide -> ByteString -> [CommentEntry]
scanSource guide bs = handleHashbang
  where
    len = BS.length bs

    -- Handle optional hashbang (#!) at start of file
    handleHashbang
      | matchesAt 0 '#' && matchesAt 1 '!' = scanHashbang 2
      | otherwise = go [] PrevOp 0

    -- Scan hashbang line until a line terminator, treating it as a comment
    scanHashbang !i
      | i >= len = [mkComment 0 i]
      | n > 0 = mkComment 0 (i + n) : go [] PrevOp (i + n)
      | otherwise = scanHashbang (i + 1)
      where
        n = lineTermLenAt bs i

    -- Main loop. @stack@ holds, innermost first, the brace depth of each
    -- enclosing template interpolation (@${ ... }@); it is empty at top level.
    -- @prev@ classifies the previous significant token (for regex detection).
    go stack !prev !i
      | i >= len = []
      | wsLenAt bs i > 0 = scanWhitespace stack prev i i
      | c == '/' = handleSlash stack prev i
      | c == '"' || c == '\'' = go stack PrevValue (skipString c (i + 1))
      | c == '`' = scanTemplate stack (i + 1)
      | c == '{' = go (bumpDepth 1 stack) PrevOp (i + 1)
      | c == '}' = closeBrace stack i
      | c == ')' || c == ']' = go stack PrevValue (i + 1)
      | c == '.' && isDigitAt (i + 1) = go stack PrevValue (skipNumber (i + 1))
      | c == '.' = go stack PrevDot (i + 1)
      | isDigit c = go stack PrevValue (skipNumber (i + 1))
      | isWordStart c = scanWord stack prev i (skipWord (i + 1))
      | (c == '+' || c == '-') && matchesAt (i + 1) c = go stack PrevValue (i + 2)
      | otherwise = go stack PrevOp (i + 1)
      where
        c = charAt i

    -- A @}@ either closes a template interpolation (resuming the template
    -- text) or ends a block / object literal.
    closeBrace stack !i = case stack of
      (1 : outer) -> scanTemplate outer (i + 1)
      _ -> go (bumpDepth (-1) stack) PrevOp (i + 1)

    bumpDepth _ [] = []
    bumpDepth d (n : rest) = (n + d) : rest

    -- Classify an identifier or keyword: a @/@ after @return@, @typeof@ etc.
    -- starts a regex; after any other word (or a property name) it divides.
    scanWord stack !prev !start !end
      | prev /= PrevDot && isRegexKeyword (sliceBS start end) = go stack PrevOp end
      | otherwise = go stack PrevValue end

    -- Scan a contiguous whitespace run (ASCII or multi-byte UTF-8).
    scanWhitespace stack !prev !start !i
      | n > 0 = scanWhitespace stack prev start (i + n)
      | i >= len = [mkWS start i]
      | otherwise = mkWS start i : go stack prev i
      where
        n = wsLenAt bs i

    -- Handle a '/' character: //, /*, a regex literal, or division.
    handleSlash stack !prev !i
      | matchesAt (i + 1) '/' = scanLineComment stack prev i (i + 2)
      | matchesAt (i + 1) '*' = scanBlockComment stack prev i (i + 2)
      | Just end <- regexAt prev i = go stack PrevValue end
      | otherwise = go stack PrevOp (i + 1)

    -- The end of the regex literal opened by the '/' at @i@, or 'Nothing' if
    -- that '/' is division (see 'scanCommentsWithTokens'). The would-be
    -- literal is only measured up to the next token the parser started (rule
    -- 1): a body reaching it proves division, so a division costs no more
    -- than the gap before its right operand. Measuring to the line end
    -- instead made long lines quadratic (@a/[b/[c/[...@, every class open).
    regexAt !prev !i = case guide of
      Nothing
        | heuristic -> regexEnd bs len (i + 1)
        | otherwise -> Nothing
      Just (Guide toks regexes) ->
        let nextToken = maybe len id (IntSet.lookupGT i toks)
        in case regexEnd bs nextToken (i + 1) of
          Just end
            | end > nextToken -> Nothing -- a token starts in the flags
            | not divisionPossible -> Just end
            | IntSet.member end toks -> Just end
            | not (opensCommentAt end) -> Nothing
            | maybe heuristic (IntSet.member i) regexes -> Just end
          _ -> Nothing
      where
        heuristic = prev /= PrevValue
        divisionPossible =
          opensCommentAt (skipWhitespace bs (i + 1))
            || (matchesAt (i + 1) '=' && opensCommentAt (skipWhitespace bs (i + 2)))

    opensCommentAt !j = matchesAt j '/' && (matchesAt (j + 1) '/' || matchesAt (j + 1) '*')

    -- Scan a // line comment up to and including its line terminator.
    scanLineComment stack !prev !start !i
      | i >= len = [mkComment start i]
      | n > 0 = mkComment start (i + n) : go stack prev (i + n)
      | otherwise = scanLineComment stack prev start (i + 1)
      where
        n = lineTermLenAt bs i

    -- Scan a /* block comment */ until closing */.
    scanBlockComment stack !prev !start !i
      | i >= len = [mkComment start i]
      | matchesAt i '*' && matchesAt (i + 1) '/' =
          mkComment start (i + 2) : go stack prev (i + 2)
      | otherwise = scanBlockComment stack prev start (i + 1)

    -- Skip a string literal (the opening quote @q@ already consumed),
    -- honouring escapes and line continuations (@\\@ + LF, CR, CRLF, LS, PS).
    -- An unescaped CR / LF cannot occur in a string: stop there, so that a
    -- quote mistaken for a string delimiter never swallows following lines.
    skipString !q !i
      | i >= len = i
      | c == '\\' = skipString q (i + 1 + max 1 (crlfAwareLen (i + 1)))
      | c == q = i + 1
      | c == '\n' || c == '\r' = i
      | otherwise = skipString q (i + 1)
      where
        c = charAt i
        crlfAwareLen j
          | matchesAt j '\r' && matchesAt (j + 1) '\n' = 2
          | otherwise = lineTermLenAt bs j

    -- Scan the text part of a template literal. Template text cannot contain
    -- comments, but ${...} interpolation expressions can: those are scanned
    -- by the main loop (with a fresh brace depth pushed on the stack), so
    -- strings, regexes, nested templates and comments inside them are all
    -- handled exactly as at top level.
    scanTemplate stack !i
      | i >= len = []
      | matchesAt i '\\' = scanTemplate stack (i + 2)
      | matchesAt i '`' = go stack PrevValue (i + 1)
      | matchesAt i '$' && matchesAt (i + 1) '{' = go (1 : stack) PrevOp (i + 2)
      | otherwise = scanTemplate stack (i + 1)

    -- Skip the rest of a numeric literal (digits, '.', exponent, hex/octal/
    -- binary prefixes, separators, BigInt suffix). Numbers are pure ASCII.
    skipNumber !i
      | i < len && (isAsciiWordChar (charAt i) || charAt i == '.') = skipNumber (i + 1)
      | otherwise = i

    -- Skip the rest of an identifier / keyword. Non-ASCII bytes belong to
    -- the identifier unless they encode a whitespace / line terminator.
    skipWord !i
      | i >= len = i
      | isAsciiWordChar c = skipWord (i + 1)
      | c >= '\128' && wsLenAt bs i == 0 = skipWord (i + 1)
      | otherwise = i
      where
        c = charAt i

    isDigitAt !i = i < len && isDigit (charAt i)

    -- Build a CommentEntry for a comment span.
    mkComment !start !end = CommentEntry start (CommentA (TokenPn start 0 0) (sliceBS start end))

    -- Build a CommentEntry for a whitespace span.
    mkWS !start !end = CommentEntry start (WhiteSpace (TokenPn start 0 0) (sliceBS start end))

    charAt !i = BS8.index bs i

    matchesAt !i c = i < len && charAt i == c

    sliceBS !start !end = BS.take (end - start) (BS.drop start bs)

-- | The previous significant token, for deciding whether a @/@ starts a regex.
data Prev
  = PrevOp
    -- ^ an operator, punctuator, regex-preceding keyword or start of input:
    -- a following @/@ starts a regex literal
  | PrevValue
    -- ^ an identifier, literal, @)@ or @]@: a following @/@ is division
  | PrevDot
    -- ^ a member-access @.@: the next word is a property name, never a keyword
  deriving (Eq)

-- | Keywords after which an expression (hence a regex literal) may start.
isRegexKeyword :: ByteString -> Bool
isRegexKeyword w =
  w `elem`
    [ "return", "typeof", "instanceof", "in", "of", "new", "delete", "void"
    , "throw", "case", "do", "else", "yield", "await", "extends"
    ]

-- | End offset (exclusive) of the regex literal whose opening @/@ precedes
-- offset @i@, or 'Nothing' if none can start there. Mirrors the parser's
-- regex lexer ('Language.JavaScript.Parser.Literals.regexLiteral'): escapes,
-- @[...]@ classes (inside which @/@ does not terminate), no line terminator
-- anywhere in the body, then ASCII-letter flags.
--
-- The body, closing @/@ included, must lie before offset @limit@; the
-- search gives up there.
regexEnd :: ByteString -> Int -> Int -> Maybe Int
regexEnd bs limit = body False
  where
    len = BS.length bs
    body !inClass !i
      | i >= limit || i >= len || lineTermLenAt bs i > 0 = Nothing
      | c == '\\' = if i + 1 >= len || lineTermLenAt bs (i + 1) > 0 then Nothing else body inClass (i + 2)
      | inClass = body (c /= ']') (i + 1)
      | c == '[' = body True (i + 1)
      | c == '/' = Just (flags (i + 1))
      | otherwise = body False (i + 1)
      where
        c = BS8.index bs i
    flags !i
      | i < len && isAsciiLetter (BS8.index bs i) = flags (i + 1)
      | otherwise = i

-- | Offset of the first non-whitespace byte at or after @i@ (comments are not
-- skipped).
skipWhitespace :: ByteString -> Int -> Int
skipWhitespace bs !i
  | n > 0 = skipWhitespace bs (i + n)
  | otherwise = i
  where
    n = wsLenAt bs i

-- | Byte length of the ECMAScript @WhiteSpace@ or @LineTerminator@ code point
-- at offset @i@ (same set as the parser's 'isWhitespace'), or 0 if there is
-- none.
wsLenAt :: ByteString -> Int -> Int
wsLenAt bs !i
  | i >= BS.length bs = 0
  | b < 0x80 = if isWhitespace (chr (fromIntegral b)) then 1 else 0
  | otherwise = case decodeUtf8At bs i of
      Just (c, n) | isWhitespace c -> n
      _ -> 0
  where
    b = BSU.unsafeIndex bs i

-- | Byte length of the line terminator (LF, CR, LS, PS) at offset @i@, or 0.
lineTermLenAt :: ByteString -> Int -> Int
lineTermLenAt bs !i
  | i >= BS.length bs = 0
  | b == 0x0A || b == 0x0D = 1
  | b == 0xE2 = case decodeUtf8At bs i of
      Just (c, n) | isLineTerminator c -> n
      _ -> 0
  | otherwise = 0
  where
    b = BSU.unsafeIndex bs i

-- | Decode the multi-byte UTF-8 sequence starting at offset @i@ into its code
-- point and byte length. 'Nothing' for an ASCII byte or a malformed sequence.
decodeUtf8At :: ByteString -> Int -> Maybe (Char, Int)
decodeUtf8At bs !i
  | b0 .&. 0xE0 == 0xC0 = seqOf 2 (b0 .&. 0x1F)
  | b0 .&. 0xF0 == 0xE0 = seqOf 3 (b0 .&. 0x0F)
  | b0 .&. 0xF8 == 0xF0 = seqOf 4 (b0 .&. 0x07)
  | otherwise = Nothing
  where
    b0 = byte i
    byte j = fromIntegral (BSU.unsafeIndex bs j) :: Int
    seqOf n lead
      | i + n > BS.length bs = Nothing
      | all (\j -> byte j .&. 0xC0 == 0x80) [i + 1 .. i + n - 1] =
          Just (chr (foldl (\acc j -> (acc `shiftL` 6) .|. (byte j .&. 0x3F)) lead [i + 1 .. i + n - 1]), n)
      | otherwise = Nothing

isDigit :: Char -> Bool
isDigit c = c >= '0' && c <= '9'

isAsciiLetter :: Char -> Bool
isAsciiLetter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

-- | Start of an identifier: ASCII letters, @_@, @$@, @\\@ (unicode escape),
-- @#@ (private names) and any non-ASCII byte (UTF-8 encoded identifier
-- characters; whitespace code points are dispatched before this is asked).
isWordStart :: Char -> Bool
isWordStart c = isAsciiLetter c || c == '_' || c == '$' || c == '\\' || c == '#' || c >= '\128'

isAsciiWordChar :: Char -> Bool
isAsciiWordChar c = isAsciiLetter c || isDigit c || c == '_' || c == '$' || c == '\\'
