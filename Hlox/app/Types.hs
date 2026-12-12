module Types where

import Data.IORef                 (IORef)
import Data.Unique                (Unique)
import Control.Monad.Trans.Except (ExceptT)

import qualified Data.ByteString.Char8 as BS
import qualified Data.Map.Strict       as SM

data TokenType
  = -- Single-character tokens
    LEFT_PAREN | RIGHT_PAREN | LEFT_BRACE | RIGHT_BRACE
  | COMMA      | DOT         | MINUS      | PLUS
  | SEMICOLON  | SLASH       | STAR

  -- Double-character tokens
  | BANG       | BANG_EQUAL    | EQUAL | EQUAL_EQUAL
  | GREATER    | GREATER_EQUAL | LESS  | LESS_EQUAL
  | PLUS_EQUAL | MINUS_EQUAL

  -- Literals
  | IDENTIFIER | STRING | NUMBER

  -- keywords
  | IF     | ELSE     | FOR     | WHILE
  | BREAK  | CONTINUE | RETURN
  | AND    | OR       | TRUE    | FALSE
  | VAR    | FUN      | CLASS
  | THIS   | SUPER
  | NIL
  | PRINT

  | EOF
  deriving (Show, Eq)

---------------------------------------------------------------------------------------
--                                   Values
---------------------------------------------------------------------------------------

data LoxValue
  = L_NUMBER   Double
  | L_STRING   BS.ByteString
  | L_BOOL     Bool
  | L_NIL
  | L_NATIVE   LoxNative
  | L_FUN      LoxFunction
  | L_CLASS    LoxClass
  | L_INSTANCE LoxInstance

-- Lox equality: primitives by value, everything else by identity.
instance Eq LoxValue where
  L_NIL        == L_NIL        = True
  L_BOOL a     == L_BOOL b     = a == b
  L_STRING a   == L_STRING b   = a == b
  L_NUMBER a   == L_NUMBER b   = a == b          -- IEEE semantics, like jlox (NaN /= NaN)
  L_NATIVE a   == L_NATIVE b   = ln_name a == ln_name b
  L_FUN a      == L_FUN b      = lf_id a == lf_id b
  L_CLASS a    == L_CLASS b    = lc_id a == lc_id b
  L_INSTANCE a == L_INSTANCE b = li_fields a == li_fields b   -- IORef identity
  _            == _            = False

-- | Native (Haskell-implemented) function.
data LoxNative = LoxNative
  { ln_name  :: BS.ByteString
  , ln_arity :: Int
  , ln_fn    :: Token -> [LoxValue] -> Eval LoxValue
  }

-- | User-defined function or method. The closure is a live, mutable
--   environment, so functions see later changes to captured variables.
data LoxFunction = LoxFunction
  { lf_decl        :: FunDecl
  , lf_closure     :: Env
  , lf_initializer :: Bool
  , lf_id          :: Unique
  }

data LoxClass = LoxClass
  { lc_name    :: BS.ByteString
  , lc_super   :: Maybe LoxClass
  , lc_methods :: SM.Map BS.ByteString LoxFunction
  , lc_id      :: Unique
  }

-- | Instances are shared by reference: every alias sees the same fields.
data LoxInstance = LoxInstance
  { li_class  :: LoxClass
  , li_fields :: IORef (SM.Map BS.ByteString LoxValue)
  }

---------------------------------------------------------------------------------------
--                                  Environments
---------------------------------------------------------------------------------------

data Env = Env
  { e_values    :: IORef (SM.Map BS.ByteString LoxValue)
  , e_enclosing :: Maybe Env
  }

---------------------------------------------------------------------------------------
--                                   Tokens / AST
---------------------------------------------------------------------------------------

data Token = Token
  { t_type     :: TokenType
  , t_lexeme   :: BS.ByteString
  , t_literal  :: Maybe Literal
  , t_line     :: Int
  }
  deriving (Show)

-- | Literal values that can appear in source code.
data Literal = LIT_NUMBER Double | LIT_STRING BS.ByteString
  deriving (Show, Eq)

data Loc = Loc
  { l_start :: Int
  , l_curr  :: Int
  , l_line  :: Int
  }
  deriving (Show)

data Scanner = Scanner
  { s_source :: BS.ByteString
  , s_tokens :: [Token]
  , s_loc    :: Loc
  , s_errors :: [BS.ByteString]
  }
  deriving (Show)

-- | Number of scopes between a variable use and its declaration, filled in by
--   the resolver. 'Nothing' means "global".
type Depth = Maybe Int

data Expr
  = E_ASSIGN   Token Expr Depth                 -- name value
  | E_BINARY   Expr Token Expr                  -- left operator right
  | E_LITERAL  Literal                          -- number / string
  | E_BOOL     Bool
  | E_NIL
  | E_LOGICAL  Expr Token Expr                  -- left operator right
  | E_UNARY    Token Expr                       -- operator right
  | E_CALL     Expr Token [Expr]                -- callee paren args
  | E_GET      Expr Token                       -- object name
  | E_SET      Expr Token (Maybe Token) Expr    -- object name compound-op value
  | E_SUPER    Token Token Depth                -- keyword method
  | E_THIS     Token Depth                      -- keyword
  | E_GROUPING Expr                             -- expression
  | E_VARIABLE Token Depth                      -- name
  deriving (Show)

data FunDecl = FunDecl
  { fd_name   :: Token
  , fd_params :: [Token]
  , fd_body   :: [Stmt]
  }
  deriving (Show)

data Stmt
  = S_BLOCK      [Stmt]                                       -- statements
  | S_CLASS      Token (Maybe Expr) [FunDecl]                 -- name, superclass, methods
  | S_EXPRESSION Expr                                         -- expression
  | S_FUNCTION   FunDecl
  | S_IF         Expr Stmt (Maybe Stmt)                       -- condition thenBranch elseBranch
  | S_PRINT      Expr                                         -- expression
  | S_RETURN     Token (Maybe Expr)                           -- keyword value
  | S_VAR        Token (Maybe Expr)                           -- name initializer
  | S_WHILE      Expr Stmt                                    -- condition body
  | S_FOR        (Maybe Stmt) (Maybe Expr) (Maybe Expr) Stmt  -- init cond inc body
  | S_BREAK      Token
  | S_CONTINUE   Token
  deriving (Show)

data Parser = Parser
  { p_tokens :: [Token]   -- remaining tokens
  , p_prev   :: Token
  , p_curr   :: Token
  }
  deriving (Show)

---------------------------------------------------------------------------------------
--                                   Evaluation
---------------------------------------------------------------------------------------

data Unwind
  = U_ERROR    BS.ByteString
  | U_RETURN   LoxValue
  | U_BREAK
  | U_CONTINUE

type Eval a = ExceptT Unwind IO a

data Interpreter = Interpreter
  { i_globals     :: Env
  , i_environment :: Env
  }
