{-# LANGUAGE OverloadedStrings #-}
module Environments
  ( envNew
  , envDefine
  , envGetAt
  , envAssignAt
  , envGetGlobal
  , envAssignGlobal
  ) where

import Types
import Helpers

import Data.IORef
import Control.Monad.IO.Class     (liftIO)
import Control.Monad.Trans.Except (throwE)

import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as SM

-- | A fresh, empty scope nested inside an optional parent.
envNew :: Maybe Env -> IO Env
envNew parent = do
  ref <- newIORef SM.empty
  pure Env { e_values = ref, e_enclosing = parent }

envDefine :: Env -> BS.ByteString -> LoxValue -> IO ()
envDefine env key val = modifyIORef' (e_values env) (SM.insert key val)

-- | Walk exactly @n@ scopes outward. The resolver guarantees the scope exists.
ancestor :: Env -> Int -> Env
ancestor env 0 = env
ancestor env n =
  case e_enclosing env of
    Just parent -> ancestor parent (n - 1)
    Nothing     -> env

undefinedVar :: Token -> Unwind
undefinedVar tok =
  U_ERROR (loxError (t_line tok) ("Undefined variable '" <> t_lexeme tok <> "'."))

-- | Look up a resolved local. @envGetAt env n tok@.
envGetAt :: Env -> Int -> Token -> Eval LoxValue
envGetAt env n tok = do
  vals <- liftIO (readIORef (e_values (ancestor env n)))
  maybe (throwE (undefinedVar tok)) pure (SM.lookup (t_lexeme tok) vals)

envAssignAt :: Env -> Int -> Token -> LoxValue -> Eval ()
envAssignAt env n tok val =
  liftIO (modifyIORef' (e_values (ancestor env n)) (SM.insert (t_lexeme tok) val))

envGetGlobal :: Env -> Token -> Eval LoxValue
envGetGlobal globals = envGetAt globals 0

envAssignGlobal :: Env -> Token -> LoxValue -> Eval ()
envAssignGlobal globals tok val = do
  vals <- liftIO (readIORef (e_values globals))
  if SM.member (t_lexeme tok) vals
    then liftIO (writeIORef (e_values globals) (SM.insert (t_lexeme tok) val vals))
    else throwE (undefinedVar tok)
