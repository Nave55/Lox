{-# LANGUAGE OverloadedStrings #-}
module Builtins (builtIns) where

import Types
import Helpers
import Data.Time.Clock.POSIX      (getPOSIXTime)
import Control.Monad.IO.Class     (liftIO)
import Control.Monad.Trans.Except (throwE)

import qualified Data.ByteString.Char8 as BS

native :: BS.ByteString -> Int -> (Token -> [LoxValue] -> Eval LoxValue) -> (BS.ByteString, LoxNative)
native name arity fn = (name, LoxNative name arity fn)

typeError :: Token -> BS.ByteString -> Eval a
typeError tok msg = throwE (U_ERROR (loxError (t_line tok) msg))

numBinary :: BS.ByteString -> (Double -> Double -> Double) -> (BS.ByteString, LoxNative)
numBinary name op = native name 2 $ \tok args ->
  case args of
    [L_NUMBER a, L_NUMBER b] -> pure (L_NUMBER (op a b))
    _ -> typeError tok (name <> "() expects 2 number arguments.")

builtIns :: [(BS.ByteString, LoxNative)]
builtIns =
  [ native "clock" 0 $ \_ _ ->
      L_NUMBER . realToFrac <$> liftIO getPOSIXTime

  , native "echo" 1 $ \_ args -> do
      liftIO (mapM_ (BS.putStrLn . loxValueShow) args)
      pure L_NIL

  , numBinary "min" min
  , numBinary "max" max

  , native "mod" 2 $ \tok args ->
      case args of
        [L_NUMBER _, L_NUMBER 0] -> typeError tok "mod() by zero."
        [L_NUMBER a, L_NUMBER b] ->
          let ai = round a :: Integer
              bi = round b :: Integer
          in pure (L_NUMBER (fromIntegral (ai `mod` bi)))
        _ -> typeError tok "mod() expects 2 number arguments."

  , native "string" 1 $ \_ args ->
      case args of
        [a] -> pure (L_STRING (loxValueShow a))
        _   -> pure L_NIL

  , native "double" 1 $ \tok args ->
      case args of
        [L_STRING a] -> pure (maybe L_NIL L_NUMBER (bsToDouble a))
        _ -> typeError tok "double() expects 1 string argument."
  ]
