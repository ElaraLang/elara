module Elara.Parse.Names where

import Elara.AST.Name (ConName (..), InfixName (..), LowerAlphaName (..), MaybeQualified (..), ModuleName (..), OpName (..), TypeName (..), VarName (..))
import Elara.Lexer.Token
import Elara.Parse.Primitives (Parser, inParens, satisfyMap)

moduleName :: Parser ModuleName
moduleName = satisfyMap $ \case
    TokenQConstructorIdentifier (ModuleName m, n) -> Just $ ModuleName (m <> one n)
    TokenConstructorIdentifier n -> Just $ ModuleName (one n)
    _ -> Nothing

infixName :: Parser (InfixName (MaybeQualified VarName) (MaybeQualified ConName))
infixName =
    (InfixCon <$> conName)
        <|> (InfixVar . fmap NormalVarName <$> normalVarName)

varName :: Parser (MaybeQualified VarName)
varName = operatorVarName' <|> normalVarName'
  where
    operatorVarName' = OperatorVarName <<$>> inParens opName
    normalVarName' = NormalVarName <<$>> normalVarName

unqualifiedVarName :: Parser VarName
unqualifiedVarName = operatorVarName' <|> normalVarName'
  where
    operatorVarName' = OperatorVarName <$> inParens opId
    normalVarName' = NormalVarName <$> varId

normalVarName :: Parser (MaybeQualified LowerAlphaName)
normalVarName = qVarId <|> (`MaybeQualified` Nothing) <$> varId

conName :: Parser (MaybeQualified ConName)
conName = qConId <|> (`MaybeQualified` Nothing) <$> conId

typeName :: Parser (MaybeQualified TypeName)
typeName = qTypeId <|> (`MaybeQualified` Nothing) <$> typeId

opName :: Parser (MaybeQualified OpName)
opName = qOpId <|> (`MaybeQualified` Nothing) <$> opId

-- Qualified identifiers

qVarId :: Parser (MaybeQualified LowerAlphaName)
qVarId = satisfyMap $ \case
    TokenQVariableIdentifier (m, v) -> Just $ MaybeQualified (LowerAlphaName v) (Just m)
    _ -> Nothing

qConId :: Parser (MaybeQualified ConName)
qConId = satisfyMap $ \case
    TokenQConstructorIdentifier (m, v) -> Just $ MaybeQualified (ConName v) (Just m)
    _ -> Nothing

qTypeId :: Parser (MaybeQualified TypeName)
qTypeId = satisfyMap $ \case
    TokenQConstructorIdentifier (m, v) -> Just $ MaybeQualified (TypeName v) (Just m)
    _ -> Nothing

qOpId :: Parser (MaybeQualified OpName)
qOpId = satisfyMap $ \case
    TokenQOperatorIdentifier (m, v) -> Just $ MaybeQualified (OpName v) (Just m)
    _ -> Nothing

-- Unqualified identifiers

varId :: Parser LowerAlphaName
varId = satisfyMap $ \case
    TokenVariableIdentifier v -> Just $ LowerAlphaName v
    _ -> Nothing

conId :: Parser ConName
conId = satisfyMap $ \case
    TokenConstructorIdentifier v -> Just $ ConName v
    _ -> Nothing

typeId :: Parser TypeName
typeId = satisfyMap $ \case
    TokenConstructorIdentifier v -> Just $ TypeName v
    _ -> Nothing

opId :: Parser OpName
opId = satisfyMap $ \case
    TokenOperatorIdentifier v -> Just $ OpName v
    _ -> Nothing
