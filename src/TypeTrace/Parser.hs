module TypeTrace.Parser
  ( parseExpr
  , parseType
  ) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace)
import TypeTrace.AST

-- | Simple recursive-descent parser with Either error reporting.
newtype Parser a = Parser { runP :: String -> Either String (a, String) }

instance Functor Parser where
  fmap f (Parser p) = Parser $ \s -> case p s of
    Left e        -> Left e
    Right (a, s') -> Right (f a, s')

instance Applicative Parser where
  pure a = Parser $ \s -> Right (a, s)
  Parser pf <*> Parser pa = Parser $ \s -> case pf s of
    Left e         -> Left e
    Right (f, s1)  -> case pa s1 of
      Left e        -> Left e
      Right (a, s2) -> Right (f a, s2)

instance Monad Parser where
  Parser pa >>= f = Parser $ \s -> case pa s of
    Left e        -> Left e
    Right (a, s1) -> runP (f a) s1

(<|>) :: Parser a -> Parser a -> Parser a
Parser p1 <|> Parser p2 = Parser $ \s -> case p1 s of
  Right res -> Right res
  Left _    -> p2 s

skipWS :: Parser ()
skipWS = Parser $ \s -> Right ((), skip s)
  where
    skip ('-':'-':rest) = skip (dropWhile (/= '\n') rest)
    skip (c:cs) | isSpace c = skip cs
    skip rest = rest

lexeme :: Parser a -> Parser a
lexeme p = p <* skipWS

symbol :: String -> Parser String
symbol tok = lexeme $ Parser $ \s ->
  if take (length tok) s == tok
    then Right (tok, drop (length tok) s)
    else Left ("Expected `" ++ tok ++ "` near `" ++ take 20 s ++ "`")

keyword :: String -> Parser String
keyword kw = lexeme $ Parser $ \s ->
  let n = length kw
  in if take n s == kw && not (isIdentChar (case drop n s of (c:_) -> c; [] -> ' '))
       then Right (kw, drop n s)
       else Left ("Expected keyword `" ++ kw ++ "` near `" ++ take 20 s ++ "`")

isIdentStart :: Char -> Bool
isIdentStart c = isAlpha c || c == '_'

isIdentChar :: Char -> Bool
isIdentChar c = isAlphaNum c || c == '_' || c == '\''

reserved :: [String]
reserved = ["let", "rec", "in", "if", "then", "else", "True", "False"]

identifier :: Parser String
identifier = lexeme $ Parser $ \s -> case s of
  (c:cs) | isIdentStart c ->
    let (rest, rem') = span isIdentChar cs
        name = c : rest
    in if name `elem` reserved
         then Left ("Unexpected keyword `" ++ name ++ "`")
         else Right (name, rem')
  _ -> Left ("Expected identifier near `" ++ take 20 s ++ "`")

typeIdent :: Parser String
typeIdent = lexeme $ Parser $ \s -> case s of
  (c:cs) | isIdentStart c ->
    let (rest, rem') = span isIdentChar cs
    in Right (c : rest, rem')
  _ -> Left ("Expected type name near `" ++ take 20 s ++ "`")

integer :: Parser Integer
integer = lexeme $ Parser $ \s ->
  let (ds, rem') = span isDigit s
  in if null ds
       then Left ("Expected integer near `" ++ take 20 s ++ "`")
       else Right (read ds, rem')

stringLit :: Parser String
stringLit = lexeme $ Parser $ \s -> case s of
  ('"':cs) -> readStr cs ""
  _        -> Left "Expected string literal"
  where
    readStr ('\\':'"':cs) acc = readStr cs ('"' : acc)
    readStr ('\\':'n':cs) acc = readStr cs ('\n' : acc)
    readStr ('\\':'\\':cs) acc = readStr cs ('\\' : acc)
    readStr ('"':cs) acc = Right (reverse acc, cs)
    readStr (c:cs) acc = readStr cs (c : acc)
    readStr [] _ = Left "Unterminated string literal"

eof :: Parser ()
eof = skipWS *> Parser (\s ->
  if null s then Right ((), "")
            else Left ("Unexpected trailing input: `" ++ take 30 s ++ "`"))

-- | Parse a surface expression.
parseExpr :: String -> Either String Expr
parseExpr input = case runP (skipWS *> pExpr <* eof) input of
  Left err     -> Left err
  Right (e, _) -> Right e

-- | Parse a standalone type annotation.
parseType :: String -> Either String Type
parseType input = case runP (skipWS *> pType <* eof) input of
  Left err     -> Left err
  Right (t, _) -> Right t

pExpr :: Parser Expr
pExpr = pLet <|> pIf <|> pLam <|> pAnn

pLet :: Parser Expr
pLet = do
  keyword "let"
  isRec <- (True <$ keyword "rec") <|> pure False
  x <- identifier
  symbol "="
  val <- pExpr
  keyword "in"
  body <- pExpr
  pure $ if isRec then ELetRec x val body else ELet x val body

pIf :: Parser Expr
pIf = do
  keyword "if"
  c <- pExpr
  keyword "then"
  t <- pExpr
  keyword "else"
  e <- pExpr
  pure (EIf c t e)

pLam :: Parser Expr
pLam = do
  symbol "\\"
  params <- someIdents
  symbol "->"
  body <- pExpr
  pure (foldr ELam body params)
  where
    someIdents = do
      x <- identifier
      xs <- manyIdents
      pure (x : xs)
    manyIdents = ((:) <$> identifier <*> manyIdents) <|> pure []

pAnn :: Parser Expr
pAnn = do
  e <- pOr
  (do symbol "::"
      t <- pType
      pure (EAnn e t))
    <|> pure e

chainl1 :: Parser a -> Parser (a -> a -> a) -> Parser a
chainl1 p op = do
  x <- p
  rest x
  where
    rest acc = (do f <- op
                   y <- p
                   rest (f acc y))
               <|> pure acc

pOr :: Parser Expr
pOr = chainl1 pAnd (EBinOp OpOr <$ symbol "||")

pAnd :: Parser Expr
pAnd = chainl1 pCmp (EBinOp OpAnd <$ symbol "&&")

pCmp :: Parser Expr
pCmp = chainl1 pCons cmpOp
  where
    cmpOp =  (EBinOp OpEq  <$ symbol "==")
         <|> (EBinOp OpNeq <$ symbol "/=")
         <|> (EBinOp OpLe  <$ symbol "<=")
         <|> (EBinOp OpGe  <$ symbol ">=")
         <|> (EBinOp OpLt  <$ symbol "<")
         <|> (EBinOp OpGt  <$ symbol ">")

pCons :: Parser Expr
pCons = do
  x <- pAdd
  (do op <- (OpConcat <$ symbol "++") <|> (OpCons <$ symbol ":")
      y <- pCons
      pure (EBinOp op x y))
    <|> pure x

pAdd :: Parser Expr
pAdd = chainl1 pMul addOp
  where
    addOp =  (EBinOp OpAdd <$ symbol "+")
         <|> (EBinOp OpSub <$ symbol "-")

pMul :: Parser Expr
pMul = chainl1 pApp mulOp
  where
    mulOp =  (EBinOp OpMul <$ symbol "*")
         <|> (EBinOp OpDiv <$ symbol "/")

pApp :: Parser Expr
pApp = do
  f <- pAtom
  args <- manyAtoms
  pure (foldl EApp f args)
  where
    manyAtoms = ((:) <$> pAtom <*> manyAtoms) <|> pure []

pAtom :: Parser Expr
pAtom =  (ELit LUnit <$ symbol "()")
     <|> pParenOrTuple
     <|> pList
     <|> (ELit (LBool True) <$ keyword "True")
     <|> (ELit (LBool False) <$ keyword "False")
     <|> (ELit . LString <$> stringLit)
     <|> (ELit . LInt <$> integer)
     <|> (EVar <$> identifier)

pParenOrTuple :: Parser Expr
pParenOrTuple = do
  symbol "("
  first <- pExpr
  rest <- commaSepTail
  symbol ")"
  pure $ case rest of
    [] -> first
    _  -> ETuple (first : rest)
  where
    commaSepTail = (do symbol ","
                       e <- pExpr
                       es <- commaSepTail
                       pure (e : es))
                   <|> pure []

pList :: Parser Expr
pList = do
  symbol "["
  es <- (do first <- pExpr
            rest <- commaSepTail
            pure (first : rest))
        <|> pure []
  symbol "]"
  pure (EList es)
  where
    commaSepTail = (do symbol ","
                       e <- pExpr
                       es <- commaSepTail
                       pure (e : es))
                   <|> pure []

pType :: Parser Type
pType = do
  t1 <- pTypeAtom
  (do symbol "->"
      t2 <- pType
      pure (TArr t1 t2))
    <|> pure t1

pTypeAtom :: Parser Type
pTypeAtom =  pTypeParenOrTuple
         <|> pTypeList
         <|> pTypeName
  where
    pTypeParenOrTuple = do
      symbol "("
      first <- pType
      rest <- commaSepTail
      symbol ")"
      pure $ case rest of
        [] -> first
        _  -> TTuple (first : rest)
    commaSepTail = (do symbol ","
                       t <- pType
                       ts <- commaSepTail
                       pure (t : ts))
                   <|> pure []
    pTypeList = do
      symbol "["
      t <- pType
      symbol "]"
      pure (TList t)
    pTypeName = do
      n <- typeIdent
      pure $ case n of
        "Int"    -> TCon "Int"
        "Bool"   -> TCon "Bool"
        "String" -> TCon "String"
        "Unit"   -> TCon "Unit"
        (c:_) | c >= 'A' && c <= 'Z' -> TCon n
        _ -> TVar n
