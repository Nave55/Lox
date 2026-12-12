{-# LANGUAGE OverloadedStrings #-}

module Helpers where

import Types
import Numeric   (showFFloat)
import Data.Char (isDigit)
import Data.List (dropWhileEnd)

import qualified Data.ByteString.Char8 as BS

loxReport :: Int -> BS.ByteString -> BS.ByteString -> BS.ByteString
loxReport line loc msg =
  "[line " <> BS.pack (show line) <> "] Error" <> loc <> ": " <> msg

loxError :: Int -> BS.ByteString -> BS.ByteString
loxError line = loxReport line ""

-- | Error reported at a specific token, jlox style: "at 'foo'" / "at end".
loxErrorAt :: Token -> BS.ByteString -> BS.ByteString
loxErrorAt tok
  | t_type tok == EOF = loxReport (t_line tok) " at end"
  | otherwise         = loxReport (t_line tok) (" at '" <> t_lexeme tok <> "'")

sliceBs :: Int -> Int -> BS.ByteString -> BS.ByteString
sliceBs i j bs = BS.take (j - i) (BS.drop i bs)

bsToDouble :: BS.ByteString -> Maybe Double
bsToDouble bs0 =
  let bs              = BS.strip bs0
      (sign, unsigned) = case BS.uncons bs of
                           Just ('-', r) -> ("-", r)
                           _             -> ("", bs)
      (intPart, rest)  = BS.span isDigit unsigned
      valid =
        not (BS.null intPart) &&
        case BS.uncons rest of
          Nothing        -> True
          Just ('.', fr) -> not (BS.null fr) && BS.all isDigit fr
          _              -> False
  in if valid
       then Just (read (BS.unpack (BS.concat [sign, intPart, rest])))
       else Nothing

formatNum :: Double -> Integer -> BS.ByteString
formatNum n l
  | isNaN n      = "nan"
  | isInfinite n = if n > 0 then "inf" else "-inf"
  | otherwise    = BS.pack (stripDotZero (showFFloat Nothing (round' n l) ""))
  where
    stripDotZero s =
      case break (== '.') s of
        (int, "") ->
          int

        (int, '.':frac) ->
          if all (== '0') frac
            then int
            else int ++ "." ++ dropWhileEnd (== '0') frac

        _ -> s

    round' num sg =
      let f       = 10 ** fromIntegral sg
          rounded :: Integer
          rounded = round (num * f)
      in fromIntegral rounded / f

loxValueShow :: LoxValue -> BS.ByteString
loxValueShow (L_NUMBER n)      = formatNum n 10
loxValueShow (L_STRING s)      = s
loxValueShow (L_BOOL b)        = if b then "true" else "false"
loxValueShow L_NIL             = "nil"
loxValueShow (L_FUN f)         = "<fn " <> t_lexeme (fd_name (lf_decl f)) <> ">"
loxValueShow (L_NATIVE _)      = "<native fn>"
loxValueShow (L_CLASS klass)   = lc_name klass
loxValueShow (L_INSTANCE inst) = lc_name (li_class inst) <> " instance"

literalValue :: Literal -> LoxValue
literalValue (LIT_NUMBER n) = L_NUMBER n
literalValue (LIT_STRING s) = L_STRING s
