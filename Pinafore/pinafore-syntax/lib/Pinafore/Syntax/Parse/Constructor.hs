module Pinafore.Syntax.Parse.Constructor
    ( readRecordValue
    , readRecordEntries
    , readConstructor
    )
where

import Shapes hiding (try)

import Pinafore.Syntax.Name
import Pinafore.Syntax.Parse.Basic
import Pinafore.Syntax.Parse.Parser
import Pinafore.Syntax.Syntax
import Pinafore.Syntax.Token

readRecordWildCard :: Parser ()
readRecordWildCard = readExactlyThis TokOperator "*"

readRecordEntries :: Parser a -> Parser (Bool, [a])
readRecordEntries entry = do
    entries <- readBraced $ (readRecordWildCard >> pure Nothing) <|> fmap Just entry
    when (length (filter isNothing entries) > 1) $ fail "duplicate record wildcard"
    return (any isNothing entries, catMaybes entries)

readRecordValue :: Parser SyntaxExpression -> Parser SyntaxRecordArgList
readRecordValue p = do
    (wild, vv) <- readRecordEntries $ do
        spos <- getPosition
        ns <- readAskNamespace
        n <- readLName
        v <- (readThis TokAssign >> p) <|> pure (MkWithSourcePos spos $ SEVar ns (UnqualifiedFullNameRef n) Nothing)
        return (n, v)
    return $ MkSyntaxRecordArgList wild vv

readConstructor :: Maybe (Parser SyntaxExpression) -> Parser SyntaxConstructor
readConstructor mp =
    ( do
        name <- readUFullNameRef
        mvals <-
            case mp of
                Just p -> optional $ readRecordValue p
                Nothing -> return Nothing
        return $ SLNamedConstructor name mvals
    )
        <|> ( do
                n <- readThis TokNumber
                return $ SLNumber n
            )
        <|> ( do
                str <- readThis TokString
                return $ SLString str
            )
