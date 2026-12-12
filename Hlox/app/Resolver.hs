{-# LANGUAGE OverloadedStrings #-}

module Resolver (resolveProgram) where

import Types
import Helpers

import Control.Monad                    (forM, forM_, when)
import Control.Monad.Trans.State.Strict
import Data.List                        (elemIndex)
import Data.Functor                     (($>))

import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as SM

data FunType   = FT_NONE | FT_FUNCTION | FT_METHOD | FT_INITIALIZER deriving (Eq)
data ClassType = CT_NONE | CT_CLASS | CT_SUBCLASS                  deriving (Eq)

data RState = RState
  { rs_scopes    :: [SM.Map BS.ByteString Bool]   -- innermost first; Bool = "defined"
  , rs_function  :: FunType
  , rs_class     :: ClassType
  , rs_loopDepth :: Int
  , rs_errors    :: [BS.ByteString]
  }

type R a = State RState a

resolveProgram :: [Stmt] -> Either [BS.ByteString] [Stmt]
resolveProgram stmts =
  let (out, st) = runState (mapM resolveStmt stmts) (RState [] FT_NONE CT_NONE 0 [])
  in case rs_errors st of
       []   -> Right out
       errs -> Left (reverse errs)

---------------------------------------------------------------------------------------
--                                      Helpers
---------------------------------------------------------------------------------------

report :: Token -> BS.ByteString -> R ()
report tok msg = modify' $ \s -> s { rs_errors = loxErrorAt tok msg : rs_errors s }

beginScope :: R ()
beginScope = modify' $ \s -> s { rs_scopes = SM.empty : rs_scopes s }

endScope :: R ()
endScope = modify' $ \s -> s { rs_scopes = drop 1 (rs_scopes s) }

scoped :: R a -> R a
scoped body = beginScope *> body <* endScope

-- | Run an action with some state fields temporarily replaced.
locally :: (RState -> RState) -> R a -> R a
locally f body = do
  saved <- get
  modify' f
  r <- body
  modify' $ \s -> s { rs_function  = rs_function saved
                    , rs_class     = rs_class saved
                    , rs_loopDepth = rs_loopDepth saved }
  pure r

declare :: Token -> R ()
declare tok = do
  scopes <- gets rs_scopes
  case scopes of
    []            -> pure ()   -- globals may be redeclared
    (top : rest)  -> do
      when (SM.member (t_lexeme tok) top) $
        report tok "Already a variable with this name in this scope."
      modify' $ \s -> s { rs_scopes = SM.insert (t_lexeme tok) False top : rest }

define :: Token -> R ()
define tok = defineName (t_lexeme tok)

defineName :: BS.ByteString -> R ()
defineName name = modify' $ \s ->
  case rs_scopes s of
    []          -> s
    (top : rest) -> s { rs_scopes = SM.insert name True top : rest }

-- | Distance to the innermost scope declaring this name; Nothing = global.
resolveLocal :: BS.ByteString -> R Depth
resolveLocal name = do
  scopes <- gets rs_scopes
  pure (elemIndex True (map (SM.member name) scopes))

---------------------------------------------------------------------------------------
--                                     Statements
---------------------------------------------------------------------------------------

resolveStmt :: Stmt -> R Stmt
resolveStmt stmt = case stmt of
  S_BLOCK stmts -> S_BLOCK <$> scoped (mapM resolveStmt stmts)

  S_VAR name initializer -> do
    declare name
    initializer' <- traverse resolveExpr initializer
    define name
    pure (S_VAR name initializer')

  S_FUNCTION decl -> do
    declare (fd_name decl)
    define (fd_name decl)          -- defined before the body: allows recursion
    S_FUNCTION <$> resolveFunction FT_FUNCTION decl

  S_CLASS name superclass methods -> do
    declare name
    define name

    superclass' <- forM superclass $ \sup -> do
      case sup of
        E_VARIABLE supTok _
          | t_lexeme supTok == t_lexeme name ->
              report supTok "A class can't inherit from itself."
        _ -> pure ()
      resolveExpr sup

    let classType = maybe CT_CLASS (const CT_SUBCLASS) superclass
        withSuper body = case superclass of
          Nothing -> body
          Just _  -> scoped (defineName "super" *> body)

    methods' <- locally (\s -> s { rs_class = classType }) $
      withSuper $ scoped $ do
        defineName "this"
        forM methods $ \m ->
          let ft = if t_lexeme (fd_name m) == "init" then FT_INITIALIZER else FT_METHOD
          in resolveFunction ft m

    pure (S_CLASS name superclass' methods')

  S_EXPRESSION e -> S_EXPRESSION <$> resolveExpr e
  S_PRINT e      -> S_PRINT <$> resolveExpr e

  S_IF cond tb eb ->
    S_IF <$> resolveExpr cond <*> resolveStmt tb <*> traverse resolveStmt eb

  S_RETURN keyword value -> do
    ft <- gets rs_function
    when (ft == FT_NONE) $ report keyword "Can't return from top-level code."
    case value of
      Just _ | ft == FT_INITIALIZER ->
        report keyword "Can't return a value from an initializer."
      _ -> pure ()
    S_RETURN keyword <$> traverse resolveExpr value

  S_WHILE cond body -> do
    cond' <- resolveExpr cond
    body' <- inLoop (resolveStmt body)
    pure (S_WHILE cond' body')

  -- The interpreter gives a for-loop its own scope for the initializer, so the
  -- loop variable doesn't leak. Mirror that here.
  S_FOR initializer cond inc body -> scoped $ do
    initializer' <- traverse resolveStmt initializer
    cond'        <- traverse resolveExpr cond
    inc'         <- traverse resolveExpr inc
    body'        <- inLoop (resolveStmt body)
    pure (S_FOR initializer' cond' inc' body')

  S_BREAK tok    -> checkLoop tok "break" $> stmt
  S_CONTINUE tok -> checkLoop tok "continue" $> stmt

  where
    inLoop body = do
      modify' $ \s -> s { rs_loopDepth = rs_loopDepth s + 1 }
      r <- body
      modify' $ \s -> s { rs_loopDepth = rs_loopDepth s - 1 }
      pure r

    checkLoop tok what = do
      depth <- gets rs_loopDepth
      when (depth == 0) $ report tok ("Can't use '" <> what <> "' outside of a loop.")

resolveFunction :: FunType -> FunDecl -> R FunDecl
resolveFunction ft (FunDecl name params body) =
  -- a function body starts a fresh loop context: `break` can't escape it
  locally (\s -> s { rs_function = ft, rs_loopDepth = 0 }) $ scoped $ do
    forM_ params $ \p -> declare p *> define p
    FunDecl name params <$> mapM resolveStmt body

---------------------------------------------------------------------------------------
--                                    Expressions
---------------------------------------------------------------------------------------

resolveExpr :: Expr -> R Expr
resolveExpr expr = case expr of
  E_VARIABLE tok _ -> do
    scopes <- gets rs_scopes
    case scopes of
      (top : _) | SM.lookup (t_lexeme tok) top == Just False ->
        report tok "Can't read local variable in its own initializer."
      _ -> pure ()
    E_VARIABLE tok <$> resolveLocal (t_lexeme tok)

  E_ASSIGN tok value _ -> do
    value' <- resolveExpr value
    E_ASSIGN tok value' <$> resolveLocal (t_lexeme tok)

  E_BINARY l op r  -> E_BINARY  <$> resolveExpr l <*> pure op <*> resolveExpr r
  E_LOGICAL l op r -> E_LOGICAL <$> resolveExpr l <*> pure op <*> resolveExpr r
  E_UNARY op e     -> E_UNARY op <$> resolveExpr e
  E_GROUPING e     -> E_GROUPING <$> resolveExpr e
  E_CALL callee paren args ->
    E_CALL <$> resolveExpr callee <*> pure paren <*> mapM resolveExpr args
  E_GET obj name -> E_GET <$> resolveExpr obj <*> pure name
  E_SET obj name op value ->
    E_SET <$> resolveExpr obj <*> pure name <*> pure op <*> resolveExpr value

  E_THIS tok _ -> do
    ct <- gets rs_class
    when (ct == CT_NONE) $ report tok "Can't use 'this' outside of a class."
    E_THIS tok <$> resolveLocal "this"

  E_SUPER tok method _ -> do
    ct <- gets rs_class
    case ct of
      CT_NONE  -> report tok "Can't use 'super' outside of a class."
      CT_CLASS -> report tok "Can't use 'super' in a class with no superclass."
      _        -> pure ()
    E_SUPER tok method <$> resolveLocal "super"

  E_LITERAL _ -> pure expr
  E_BOOL _    -> pure expr
  E_NIL       -> pure expr
