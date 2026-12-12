{-# LANGUAGE OverloadedStrings #-}
module Parser
  ( parseProgram
  ) where

import Types
import Helpers

import qualified Data.ByteString.Char8 as BS

type PResult a = Either BS.ByteString (a, Parser)

createParser :: [Token] -> Parser
createParser [] = error "createParser requires a non empty list"
createParser (x:xs) =
  let dummy = Token EOF "" Nothing (t_line x)
  in Parser xs dummy x

parserPeek :: Parser -> Token
parserPeek = p_curr

parserPrevious :: Parser -> Token
parserPrevious = p_prev

parserIsAtEnd :: Parser -> Bool
parserIsAtEnd p = t_type (parserPeek p) == EOF

-- | Advancing past EOF is a no-op, so error recovery can never run off the end.
parserAdvance :: Parser -> Parser
parserAdvance p@(Parser [] _ _)       = p
parserAdvance (Parser (t:ts) _ cur)   = Parser ts cur t

parserCheck :: Parser -> TokenType -> Bool
parserCheck parser tt = not (parserIsAtEnd parser) && (t_type (parserPeek parser) == tt)

parserMatch :: [TokenType] -> Parser -> (Bool, Parser)
parserMatch [] p = (False, p)
parserMatch (t:ts) p
  | parserCheck p t = (True, parserAdvance p)
  | otherwise       = parserMatch ts p

parserConsume :: TokenType -> BS.ByteString -> Parser -> Either BS.ByteString (Parser, Token)
parserConsume tt msg p
  | parserCheck p tt =
      let p1 = parserAdvance p
      in Right (p1, parserPrevious p1)
  | otherwise = Left (loxErrorAt (parserPeek p) msg)

errorAtCurrent :: Parser -> BS.ByteString -> Either BS.ByteString a
errorAtCurrent p msg = Left (loxErrorAt (parserPeek p) msg)

-- | Skip tokens until a likely statement boundary.
synchronize :: Parser -> Parser
synchronize = go . parserAdvance
  where
    go parser
      | parserIsAtEnd parser                            = parser
      | t_type (parserPrevious parser) == SEMICOLON     = parser
      | t_type (parserPeek parser) `elem` syncStarters  = parser
      | otherwise                                       = go (parserAdvance parser)

    syncStarters = [ CLASS, FUN, VAR, FOR, IF, WHILE, PRINT, RETURN ]

parseProgram :: [Token] -> Either [BS.ByteString] [Stmt]
parseProgram tokens = go (createParser tokens) [] []
  where
    go p stmts errs
      | parserIsAtEnd p =
          if null errs then Right (reverse stmts) else Left (reverse errs)
      | otherwise =
          case stmtDeclaration p of
            Left err        -> go (synchronize p) stmts (err : errs)
            Right (stmt, p1) -> go p1 (stmt : stmts) errs

-- | Left-associative binary operator chain.
binaryChain :: [TokenType] -> (Parser -> PResult Expr) -> (Expr -> Token -> Expr -> Expr)
            -> Parser -> PResult Expr
binaryChain ops operand mk p0 = do
  (left, p1) <- operand p0
  loop left p1
  where
    loop left p =
      case parserMatch ops p of
        (True, p1) -> do
          let op = parserPrevious p1
          (right, p2) <- operand p1
          loop (mk left op right) p2
        (False, _) -> Right (left, p)

--------------------------------------------------------------------------------------
--                               Expression parsing
--------------------------------------------------------------------------------------

parseExpression :: Parser -> PResult Expr
parseExpression = parseAssignment

parseAssignment :: Parser -> PResult Expr
parseAssignment p0 = do
  (expr, p1) <- parseOr p0
  let (matched, p2) = parserMatch [EQUAL, PLUS_EQUAL, MINUS_EQUAL] p1

  if not matched
    then Right (expr, p1)
    else do
      let opTok = parserPrevious p2
          -- `a += b` is `a = a + b`; reuse the operator token with a new type
          compound =
            case t_type opTok of
              PLUS_EQUAL  -> Just opTok { t_type = PLUS }
              MINUS_EQUAL -> Just opTok { t_type = MINUS }
              _           -> Nothing

      (value, p3) <- parseAssignment p2

      case expr of
        E_VARIABLE tok _ ->
          let rhs = maybe value (\op -> E_BINARY expr op value) compound
          in Right (E_ASSIGN tok rhs Nothing, p3)

        -- the object expression is evaluated once, even for `+=`
        E_GET obj nameTok -> Right (E_SET obj nameTok compound value, p3)

        _ -> Left (loxErrorAt opTok "Invalid assignment target.")

parseOr :: Parser -> PResult Expr
parseOr = binaryChain [OR] parseAnd E_LOGICAL

parseAnd :: Parser -> PResult Expr
parseAnd = binaryChain [AND] parseEquality E_LOGICAL

parseEquality :: Parser -> PResult Expr
parseEquality = binaryChain [BANG_EQUAL, EQUAL_EQUAL] parseComparison E_BINARY

parseComparison :: Parser -> PResult Expr
parseComparison = binaryChain [GREATER, GREATER_EQUAL, LESS, LESS_EQUAL] parseTerm E_BINARY

parseTerm :: Parser -> PResult Expr
parseTerm = binaryChain [MINUS, PLUS] parseFactor E_BINARY

parseFactor :: Parser -> PResult Expr
parseFactor = binaryChain [SLASH, STAR] parseUnary E_BINARY

parseUnary :: Parser -> PResult Expr
parseUnary p0 =
  case parserMatch [BANG, MINUS] p0 of
    (True, p1) -> do
      let operator = parserPrevious p1
      (rightExpr, p2) <- parseUnary p1
      Right (E_UNARY operator rightExpr, p2)
    (False, _) -> parseCall p0

parseCall :: Parser -> PResult Expr
parseCall p0 = do
  (expr0, p1) <- parsePrimary p0
  loop expr0 p1
  where
    loop expr pIn
      | (True, pAfterParen) <- parserMatch [LEFT_PAREN] pIn = do
          (exprCall, pAfterCall) <- finishCall expr pAfterParen
          loop exprCall pAfterCall

      | (True, pAfterDot) <- parserMatch [DOT] pIn = do
          (pAfterName, nameTok) <-
            parserConsume IDENTIFIER "Expect property name after '.'." pAfterDot
          loop (E_GET expr nameTok) pAfterName

      | otherwise = Right (expr, pIn)

    finishCall callee pIn = do
      (args, pArgs) <-
        if parserCheck pIn RIGHT_PAREN
          then Right ([], pIn)
          else argLoop pIn []
      (pClose, parenTok) <- parserConsume RIGHT_PAREN "Expect ')' after arguments." pArgs
      Right (E_CALL callee parenTok args, pClose)

    argLoop pIn acc
      | length acc >= 255 = errorAtCurrent pIn "Can't have more than 255 arguments."
      | otherwise = do
          (expr, pExpr) <- parseExpression pIn
          case parserMatch [COMMA] pExpr of
            (True, pComma) -> argLoop pComma (expr : acc)
            (False, _)     -> Right (reverse (expr : acc), pExpr)

parsePrimary :: Parser -> PResult Expr
parsePrimary p0
  | (True, p1) <- parserMatch [FALSE] p0 = Right (E_BOOL False, p1)
  | (True, p1) <- parserMatch [TRUE]  p0 = Right (E_BOOL True, p1)
  | (True, p1) <- parserMatch [NIL]   p0 = Right (E_NIL, p1)

  | (True, p1) <- parserMatch [NUMBER, STRING] p0
  , Just lit <- t_literal (parserPrevious p1)
      = Right (E_LITERAL lit, p1)

  | (True, p1) <- parserMatch [SUPER] p0 = do
      let superTok = parserPrevious p1
      (p2, _)         <- parserConsume DOT "Expect '.' after 'super'." p1
      (p3, methodTok) <- parserConsume IDENTIFIER "Expect superclass method name." p2
      Right (E_SUPER superTok methodTok Nothing, p3)

  | (True, p1) <- parserMatch [THIS] p0       = Right (E_THIS (parserPrevious p1) Nothing, p1)
  | (True, p1) <- parserMatch [IDENTIFIER] p0 = Right (E_VARIABLE (parserPrevious p1) Nothing, p1)

  | (True, p1) <- parserMatch [LEFT_PAREN] p0 = do
      (expr, p2) <- parseExpression p1
      (p3, _)    <- parserConsume RIGHT_PAREN "Expect ')' after expression." p2
      Right (E_GROUPING expr, p3)

  | otherwise = errorAtCurrent p0 "Expect expression."

---------------------------------------------------------------------------------------
--                                 Statement Parsing
---------------------------------------------------------------------------------------

stmtDeclaration :: Parser -> PResult Stmt
stmtDeclaration p0
  | (True, p1) <- parserMatch [CLASS] p0 = stmtClassDeclaration p1
  | (True, p1) <- parserMatch [FUN]   p0 = do
      (decl, p2) <- funDecl p1 "function"
      Right (S_FUNCTION decl, p2)
  | (True, p1) <- parserMatch [VAR]   p0 = stmtVarDeclaration p1
  | otherwise                            = statement p0

statement :: Parser -> PResult Stmt
statement p0
  | (True, p1) <- parserMatch [FOR] p0      = stmtFor p1
  | (True, p1) <- parserMatch [IF] p0       = stmtIf p1
  | (True, p1) <- parserMatch [PRINT] p0    = stmtPrint p1
  | (True, p1) <- parserMatch [RETURN] p0   = stmtReturn p1
  | (True, p1) <- parserMatch [WHILE] p0    = stmtWhile p1
  | (True, p1) <- parserMatch [BREAK] p0    = stmtJump S_BREAK "break" p1
  | (True, p1) <- parserMatch [CONTINUE] p0 = stmtJump S_CONTINUE "continue" p1
  | (True, p1) <- parserMatch [LEFT_BRACE] p0 = do
      (stmts, p2) <- stmtBlock p1
      Right (S_BLOCK stmts, p2)
  | otherwise = stmtExpression p0

stmtPrint :: Parser -> PResult Stmt
stmtPrint p0 = do
  (expr, p1) <- parseExpression p0
  (p2, _)    <- parserConsume SEMICOLON "Expect ';' after value." p1
  Right (S_PRINT expr, p2)

stmtExpression :: Parser -> PResult Stmt
stmtExpression p0 = do
  (expr, p1) <- parseExpression p0
  (p2, _)    <- parserConsume SEMICOLON "Expect ';' after expression." p1
  Right (S_EXPRESSION expr, p2)

-- | Statements up to and including the closing '}'.
stmtBlock :: Parser -> PResult [Stmt]
stmtBlock p0 = loop p0 []
  where
    loop p acc
      | not (parserCheck p RIGHT_BRACE) && not (parserIsAtEnd p) = do
          (stmt, p1) <- stmtDeclaration p
          loop p1 (stmt : acc)
      | otherwise = do
          (p2, _) <- parserConsume RIGHT_BRACE "Expect '}' after block." p
          Right (reverse acc, p2)

-- | Loop bodies in this dialect must be blocks.
loopBody :: BS.ByteString -> Parser -> PResult Stmt
loopBody what p0 =
  case parserMatch [LEFT_BRACE] p0 of
    (True, p1) -> do
      (stmts, p2) <- stmtBlock p1
      Right (S_BLOCK stmts, p2)
    (False, _) -> errorAtCurrent p0 ("Expect '{' after " <> what <> ".")

stmtIf :: Parser -> PResult Stmt
stmtIf p0 = do
  (p1, _)    <- parserConsume LEFT_PAREN "Expect '(' after 'if'." p0
  (cond, p2) <- parseExpression p1
  (p3, _)    <- parserConsume RIGHT_PAREN "Expect ')' after if condition." p2
  (tb, p4)   <- statement p3

  case parserMatch [ELSE] p4 of
    (True, p5) -> do
      (eb, p6) <- statement p5
      Right (S_IF cond tb (Just eb), p6)
    (False, _) -> Right (S_IF cond tb Nothing, p4)

stmtWhile :: Parser -> PResult Stmt
stmtWhile p0 = do
  (p1, _)    <- parserConsume LEFT_PAREN "Expect '(' after 'while'." p0
  (cond, p2) <- parseExpression p1
  (p3, _)    <- parserConsume RIGHT_PAREN "Expect ')' after condition." p2
  (body, p4) <- loopBody "while condition" p3
  Right (S_WHILE cond body, p4)

stmtFor :: Parser -> PResult Stmt
stmtFor p0 = do
  (p1, _) <- parserConsume LEFT_PAREN "Expect '(' after 'for'." p0

  (initStmt, p2) <-
    case (parserMatch [SEMICOLON] p1, parserMatch [VAR] p1) of
      ((True, pSemi), _) -> Right (Nothing, pSemi)
      (_, (True, pVar))  -> do (s, p') <- stmtVarDeclaration pVar; Right (Just s, p')
      _                  -> do (s, p') <- stmtExpression p1;       Right (Just s, p')

  (condExpr, p3) <- optionalExpr SEMICOLON p2
  (p4, _)        <- parserConsume SEMICOLON "Expect ';' after loop condition." p3
  (incExpr, p5)  <- optionalExpr RIGHT_PAREN p4
  (p6, _)        <- parserConsume RIGHT_PAREN "Expect ')' after for clauses." p5
  (body, p7)     <- loopBody "for clauses" p6

  Right (S_FOR initStmt condExpr incExpr body, p7)
  where
    optionalExpr terminator p
      | parserCheck p terminator = Right (Nothing, p)
      | otherwise = do
          (e, p') <- parseExpression p
          Right (Just e, p')

stmtJump :: (Token -> Stmt) -> BS.ByteString -> Parser -> PResult Stmt
stmtJump mk name p0 = do
  let keyword = parserPrevious p0
  (p1, _) <- parserConsume SEMICOLON ("Expect ';' after '" <> name <> "'.") p0
  Right (mk keyword, p1)

stmtReturn :: Parser -> PResult Stmt
stmtReturn p0 = do
  let keyword = parserPrevious p0
  (val, p1) <-
    if parserCheck p0 SEMICOLON
      then Right (Nothing, p0)
      else do
        (expr, p1) <- parseExpression p0
        Right (Just expr, p1)
  (p2, _) <- parserConsume SEMICOLON "Expect ';' after return value." p1
  Right (S_RETURN keyword val, p2)

stmtVarDeclaration :: Parser -> PResult Stmt
stmtVarDeclaration p0 = do
  (p1, nameTok) <- parserConsume IDENTIFIER "Expect variable name." p0
  (maybeInit, p2) <-
    case parserMatch [EQUAL] p1 of
      (True, pEq) -> do
        (expr, p') <- parseExpression pEq
        Right (Just expr, p')
      (False, _) -> Right (Nothing, p1)
  (p3, _) <- parserConsume SEMICOLON "Expect ';' after variable declaration." p2
  Right (S_VAR nameTok maybeInit, p3)

funDecl :: Parser -> BS.ByteString -> PResult FunDecl
funDecl p0 kind = do
  (p1, name) <- parserConsume IDENTIFIER ("Expect " <> kind <> " name.") p0
  (p2, _)    <- parserConsume LEFT_PAREN ("Expect '(' after " <> kind <> " name.") p1

  (params, p3) <-
    if parserCheck p2 RIGHT_PAREN
      then Right ([], p2)
      else paramLoop p2 []

  (p4, _)    <- parserConsume RIGHT_PAREN "Expect ')' after parameters." p3
  (p5, _)    <- parserConsume LEFT_BRACE ("Expect '{' before " <> kind <> " body.") p4
  (body, p6) <- stmtBlock p5

  Right (FunDecl name params body, p6)
  where
    paramLoop pIn acc
      | length acc >= 255 = errorAtCurrent pIn "Can't have more than 255 parameters."
      | otherwise = do
          (pName, nameTok) <- parserConsume IDENTIFIER "Expect parameter name." pIn
          case parserMatch [COMMA] pName of
            (True, pComma) -> paramLoop pComma (nameTok : acc)
            (False, _)     -> Right (reverse (nameTok : acc), pName)

stmtClassDeclaration :: Parser -> PResult Stmt
stmtClassDeclaration p0 = do
  (p1, nameTok) <- parserConsume IDENTIFIER "Expect class name." p0

  (superclass, p2) <-
    case parserMatch [LESS] p1 of
      (True, pLess) -> do
        (pSuper, superTok) <- parserConsume IDENTIFIER "Expect superclass name." pLess
        Right (Just (E_VARIABLE superTok Nothing), pSuper)
      (False, _) -> Right (Nothing, p1)

  (p3, _) <- parserConsume LEFT_BRACE "Expect '{' before class body." p2

  let loop p acc
        | parserCheck p RIGHT_BRACE || parserIsAtEnd p = Right (reverse acc, p)
        | otherwise = do
            (method, p') <- funDecl p "method"
            loop p' (method : acc)

  (methods, p4) <- loop p3 []
  (p5, _)       <- parserConsume RIGHT_BRACE "Expect '}' after class body." p4

  Right (S_CLASS nameTok superclass methods, p5)
