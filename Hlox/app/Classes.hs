{-# LANGUAGE OverloadedStrings #-}

module Classes
  ( bindThis
  , instanceNew
  , instanceGet
  , instanceSet
  , findMethod
  ) where

import Types
import Environments
import Helpers

import Data.IORef
import Data.Unique                (newUnique)
import Control.Monad.IO.Class     (liftIO)
import Control.Monad.Trans.Except (throwE)

import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as SM

-- | Wrap the method's closure in a scope that defines "this".
bindThis :: LoxFunction -> LoxInstance -> IO LoxFunction
bindThis fn inst = do
  env <- envNew (Just (lf_closure fn))
  envDefine env "this" (L_INSTANCE inst)
  uid <- newUnique
  pure fn { lf_closure = env, lf_id = uid }

instanceNew :: LoxClass -> IO LoxInstance
instanceNew klass = LoxInstance klass <$> newIORef SM.empty

-- | Fields shadow methods; methods are bound to the instance on access.
instanceGet :: LoxInstance -> Token -> Eval LoxValue
instanceGet inst nameTok = do
  fields <- liftIO (readIORef (li_fields inst))
  case SM.lookup (t_lexeme nameTok) fields of
    Just v  -> pure v
    Nothing ->
      case findMethod (li_class inst) (t_lexeme nameTok) of
        Just fn -> L_FUN <$> liftIO (bindThis fn inst)
        Nothing ->
          throwE $ U_ERROR $ loxError (t_line nameTok)
            ("Undefined property '" <> t_lexeme nameTok <> "'.")

instanceSet :: LoxInstance -> Token -> LoxValue -> Eval ()
instanceSet inst nameTok value =
  liftIO (modifyIORef' (li_fields inst) (SM.insert (t_lexeme nameTok) value))

findMethod :: LoxClass -> BS.ByteString -> Maybe LoxFunction
findMethod klass name =
  case SM.lookup name (lc_methods klass) of
    Just fn -> Just fn
    Nothing -> lc_super klass >>= \super -> findMethod super name
