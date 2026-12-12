{-# LANGUAGE OverloadedStrings #-}
module Interpreter
  ( RunResult (..)
  , interpreterInit
  , interpRun
  ) where

import Types
import Builtins
import Helpers
import Environments
import Classes
import Scanner
import Parser
import Resolver

import Control.Monad              (forM, forM_, unless, when, void, zipWithM_)
import Control.Monad.IO.Class     (liftIO)
import Control.Monad.Trans.Except (runExceptT, throwE, catchE)
import Data.Unique                (newUnique)
import System.IO                  (hFlush, stdout, stderr)
import Data.Maybe                 (fromMaybe)

import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as SM

runtimeError :: Token -> BS.ByteString -> Eval a
runtimeError tok msg = throwE (U_ERROR (loxError (t_line tok) msg))

withEnv :: Interpreter -> Env -> Interpreter
withEnv interp env = interp { i_environment = env }

---------------------------------------------------------------------------------------
--                               Statement Evaluation
---------------------------------------------------------------------------------------

stmtExec :: Interpreter -> Stmt -> Eval ()
stmtExec interp stmt = case stmt of
  S_PRINT expr -> do
    v <- exprEval interp expr
    liftIO (BS.putStrLn (loxValueShow v))

  S_EXPRESSION expr -> void (exprEval interp expr)

  S_VAR name initializer -> do
    v <- maybe (pure L_NIL) (exprEval interp) initializer
    liftIO (envDefine env (t_lexeme name) v)

  S_BLOCK stmts -> do
    blockEnv <- liftIO (envNew (Just env))
    execBlock interp blockEnv stmts

  S_IF cond thenB elseB -> do
    c <- exprEval interp cond
    if exprIsTruthy c
      then stmtExec interp thenB
      else mapM_ (stmtExec interp) elseB

  S_WHILE cond body ->
    let loop = do
          c <- exprEval interp cond
          when (exprIsTruthy c) $ do
            keepGoing <- runLoopBody interp body
            when keepGoing loop
    in loop

  -- The initializer lives in its own scope so `for (var i ...)` doesn't leak `i`.
  S_FOR initializer cond inc body -> do
    forEnv <- liftIO (envNew (Just env))
    let interp' = withEnv interp forEnv
        loop = do
          c <- maybe (pure (L_BOOL True)) (exprEval interp') cond
          when (exprIsTruthy c) $ do
            keepGoing <- runLoopBody interp' body
            when keepGoing $ do
              mapM_ (exprEval interp') inc
              loop
    mapM_ (stmtExec interp') initializer
    loop

  S_BREAK _    -> throwE U_BREAK
  S_CONTINUE _ -> throwE U_CONTINUE

  S_RETURN _ value -> do
    v <- maybe (pure L_NIL) (exprEval interp) value
    throwE (U_RETURN v)

  S_FUNCTION decl -> do
    fn <- liftIO (loxFunctionNew decl env False)
    liftIO (envDefine env (t_lexeme (fd_name decl)) (L_FUN fn))

  S_CLASS name superExpr methods -> do
    mSuper <- forM superExpr $ \se -> do
      v <- exprEval interp se
      case v of
        L_CLASS k -> pure k
        _         -> runtimeError (exprToken name se) "Superclass must be a class."

    liftIO (envDefine env (t_lexeme name) L_NIL)

    -- methods of a subclass close over an extra scope that holds "super"
    methodEnv <- liftIO $ case mSuper of
      Nothing -> pure env
      Just k  -> do
        e <- envNew (Just env)
        envDefine e "super" (L_CLASS k)
        pure e

    methodList <- liftIO $ forM methods $ \m -> do
      let mName = t_lexeme (fd_name m)
      fn <- loxFunctionNew m methodEnv (mName == "init")
      pure (mName, fn)

    uid <- liftIO newUnique
    let klass = LoxClass
          { lc_name    = t_lexeme name
          , lc_super   = mSuper
          , lc_methods = SM.fromList methodList
          , lc_id      = uid
          }
    liftIO (envDefine env (t_lexeme name) (L_CLASS klass))

  where
    env = i_environment interp

    exprToken _        (E_VARIABLE t _) = t
    exprToken fallback _                = fallback

-- | Run one loop iteration. Returns False if the loop should stop (break).
runLoopBody :: Interpreter -> Stmt -> Eval Bool
runLoopBody interp body =
  (stmtExec interp body >> pure True) `catchE` \u ->
    case u of
      U_BREAK    -> pure False
      U_CONTINUE -> pure True
      _          -> throwE u

-- | Execute statements directly in the given environment (no new scope).
execBlock :: Interpreter -> Env -> [Stmt] -> Eval ()
execBlock interp env = mapM_ (stmtExec (withEnv interp env))

-------------------------------------------------------------------------------------------
--                                 Expression Evaluation
-------------------------------------------------------------------------------------------

exprEval :: Interpreter -> Expr -> Eval LoxValue
exprEval interp expr = case expr of
  E_LITERAL lit -> pure (literalValue lit)
  E_BOOL b      -> pure (L_BOOL b)
  E_NIL         -> pure L_NIL
  E_GROUPING e  -> exprEval interp e

  E_UNARY op e -> exprEval interp e >>= exprUnary op

  E_BINARY l op r -> do
    lv <- exprEval interp l
    rv <- exprEval interp r
    exprBinary lv op rv

  E_LOGICAL l op r -> do
    lv <- exprEval interp l
    case t_type op of
      OR  | exprIsTruthy lv       -> pure lv
      AND | not (exprIsTruthy lv) -> pure lv
      _                           -> exprEval interp r

  E_VARIABLE tok depth -> lookUpVariable interp tok depth
  E_THIS tok depth     -> lookUpVariable interp tok depth

  E_ASSIGN tok valueExpr depth -> do
    v <- exprEval interp valueExpr
    case depth of
      Just n  -> envAssignAt env n tok v
      Nothing -> envAssignGlobal (i_globals interp) tok v
    pure v

  E_CALL calleeExpr paren argExprs -> do
    callee <- exprEval interp calleeExpr
    args   <- mapM (exprEval interp) argExprs
    callValue interp callee paren args

  E_GET objectExpr nameTok -> do
    obj <- exprEval interp objectExpr
    case obj of
      L_INSTANCE inst -> instanceGet inst nameTok
      _               -> runtimeError nameTok "Only instances have properties."

  E_SET objectExpr nameTok compound valueExpr -> do
    obj <- exprEval interp objectExpr
    case obj of
      L_INSTANCE inst -> do
        rhs <- exprEval interp valueExpr
        v <- case compound of
          Nothing -> pure rhs
          Just op -> do
            current <- instanceGet inst nameTok
            exprBinary current op rhs
        instanceSet inst nameTok v
        pure v
      _ -> runtimeError nameTok "Only instances have fields."

  -- The resolver puts "super" at `n` and "this" one scope inside it.
  E_SUPER superTok methodTok depth -> do
    let n = fromMaybe 0 depth
    superVal <- envGetAt env n superTok
    thisVal  <- envGetAt env (n - 1) superTok { t_lexeme = "this" }
    case (superVal, thisVal) of
      (L_CLASS klass, L_INSTANCE inst) ->
        case findMethod klass (t_lexeme methodTok) of
          Just fn -> L_FUN <$> liftIO (bindThis fn inst)
          Nothing -> runtimeError methodTok
                       ("Undefined property '" <> t_lexeme methodTok <> "'.")
      _ -> runtimeError superTok "Invalid 'super' expression."

  where
    env = i_environment interp

lookUpVariable :: Interpreter -> Token -> Depth -> Eval LoxValue
lookUpVariable interp tok (Just n) = envGetAt (i_environment interp) n tok
lookUpVariable interp tok Nothing  = envGetGlobal (i_globals interp) tok

exprIsTruthy :: LoxValue -> Bool
exprIsTruthy L_NIL      = False
exprIsTruthy (L_BOOL b) = b
exprIsTruthy _          = True

exprUnary :: Token -> LoxValue -> Eval LoxValue
exprUnary op lit =
  case (t_type op, lit) of
    (MINUS, L_NUMBER n) -> pure (L_NUMBER (negate n))
    (MINUS, _)          -> runtimeError op "Operand must be a number."
    (BANG, _)           -> pure (L_BOOL (not (exprIsTruthy lit)))
    _                   -> runtimeError op ("Unknown unary operator " <> t_lexeme op)

exprBinary :: LoxValue -> Token -> LoxValue -> Eval LoxValue
exprBinary left op right =
  case (t_type op, left, right) of
    (EQUAL_EQUAL, _, _) -> pure (L_BOOL (left == right))
    (BANG_EQUAL,  _, _) -> pure (L_BOOL (left /= right))

    (tt, L_NUMBER l, L_NUMBER r) ->
      case tt of
        MINUS         -> num (l - r)
        PLUS          -> num (l + r)
        SLASH         -> num (l / r)
        STAR          -> num (l * r)
        GREATER       -> bool (l > r)
        GREATER_EQUAL -> bool (l >= r)
        LESS          -> bool (l < r)
        LESS_EQUAL    -> bool (l <= r)
        _             -> invalid

    (PLUS, L_STRING l, L_STRING r) -> pure (L_STRING (l <> r))

    _ -> invalid
  where
    num  = pure . L_NUMBER
    bool = pure . L_BOOL
    invalid =
      runtimeError op
        ( "Invalid binary operation ("
        <> loxValueShow left <> " " <> t_lexeme op <> " " <> loxValueShow right
        <> ")." )

-------------------------------------------------------------------------------------------
--                                      Calls
-------------------------------------------------------------------------------------------

callValue :: Interpreter -> LoxValue -> Token -> [LoxValue] -> Eval LoxValue
callValue interp callee paren args =
  case callee of
    L_NATIVE n -> do
      checkArity (ln_arity n)
      ln_fn n paren args

    L_FUN fn -> do
      checkArity (length (fd_params (lf_decl fn)))
      callFunction interp fn args

    L_CLASS klass -> do
      inst <- liftIO (instanceNew klass)
      case findMethod klass "init" of
        Just initFn -> do
          checkArity (length (fd_params (lf_decl initFn)))
          bound <- liftIO (bindThis initFn inst)
          void (callFunction interp bound args)
        Nothing -> checkArity 0
      pure (L_INSTANCE inst)

    _ -> runtimeError paren "Can only call functions and classes."
  where
    argc = length args
    checkArity arity =
      unless (arity == argc) $
        runtimeError paren
          ( "Expected " <> BS.pack (show arity)
          <> " arguments but got " <> BS.pack (show argc) <> "." )

callFunction :: Interpreter -> LoxFunction -> [LoxValue] -> Eval LoxValue
callFunction interp fn args = do
  let decl = lf_decl fn
  callEnv <- liftIO (envNew (Just (lf_closure fn)))
  liftIO (zipWithM_ (envDefine callEnv . t_lexeme) (fd_params decl) args)

  result <- (execBlock interp callEnv (fd_body decl) >> pure L_NIL) `catchE` \u ->
    case u of
      U_RETURN v -> pure v
      _          -> throwE u

  -- initializers always return `this`, even on a bare `return;`
  if lf_initializer fn
    then envGetAt (lf_closure fn) 0 (fd_name decl) { t_lexeme = "this" }
    else pure result

loxFunctionNew :: FunDecl -> Env -> Bool -> IO LoxFunction
loxFunctionNew decl closure isInit = do
  uid <- newUnique
  pure LoxFunction
    { lf_decl        = decl
    , lf_closure     = closure
    , lf_initializer = isInit
    , lf_id          = uid
    }

-------------------------------------------------------------------------------------------
--                                   Interpreter
-------------------------------------------------------------------------------------------

data RunResult = RUN_OK | RUN_STATIC_ERROR | RUN_RUNTIME_ERROR
  deriving (Eq, Show)

interpreterInit :: IO Interpreter
interpreterInit = do
  globals <- envNew Nothing
  forM_ builtIns $ \(name, fn) -> envDefine globals name (L_NATIVE fn)
  pure Interpreter { i_globals = globals, i_environment = globals }

-- | Scan, parse and resolve the whole source; run it only if all three succeed.
--   Globals live in IORefs, so state persists across calls (used by the REPL).
interpRun :: Interpreter -> BS.ByteString -> IO RunResult
interpRun interp source = do
  let scanned = scannerRun (scannerInit source 1)
  case s_errors scanned of
    errs@(_:_) -> reportErrors errs >> pure RUN_STATIC_ERROR
    [] ->
      case parseProgram (s_tokens scanned) >>= resolveProgram of
        Left errs   -> reportErrors errs >> pure RUN_STATIC_ERROR
        Right stmts -> do
          r <- runExceptT (mapM_ (stmtExec interp) stmts)
          case r of
            Right ()        -> pure RUN_OK
            Left (U_ERROR e) -> reportErrors [e] >> pure RUN_RUNTIME_ERROR
            -- unreachable: the resolver rejects stray return/break/continue
            Left _          -> reportErrors ["Internal error: control flow escaped."]
                                 >> pure RUN_RUNTIME_ERROR

reportErrors :: [BS.ByteString] -> IO ()
reportErrors errs = do
  hFlush stdout
  mapM_ (BS.hPutStrLn stderr) errs
