{-# LANGUAGE UndecidableInstances #-}

module Elara.AST.Phases.Desugared where

import Prettyprinter (Doc, flatAlt, group, hsep, line, (<+>))

import Elara.AST.Extensions
import Elara.AST.Location
import Elara.AST.Name (ConName, InfixName, LowerAlphaName, MaybeQualified, OpName, TypeName, VarName)
import Elara.AST.Phase
import Elara.AST.Pretty
import Elara.AST.Region (SourceRegion)
import Elara.AST.Types
import Elara.Data.Pretty (Ann, Pretty (..), punctuate)
import Prelude hiding (group)

{- | Desugared AST stage. Key changes from Frontend:
* Lambdas have exactly 1 argument (multi-arg desugared into nested)
* Let bindings have no patterns (desugared into lambdas)
* Def and Let declarations are merged
-}
data Desugared

instance ElaraPhase Desugared where
    -- Occurrences (same as Frontend)
    type ValueOccurrence Desugared loc = LocateNode VarNode loc (MaybeQualified VarName)
    type ConstructorOccurrence Desugared loc = LocateNode TypeNode loc (MaybeQualified ConName)
    type TypeOccurrence Desugared loc = LocateNode TypeNode loc (MaybeQualified TypeName)
    type OperatorOccurrence Desugared loc = LocateNode VarNode loc (MaybeQualified OpName)
    type InfixedOccurrence Desugared loc = LocateNode VarNode loc (InfixName (MaybeQualified VarName) (MaybeQualified ConName))

    -- Binders (same as Frontend)
    type ValueBinder Desugared loc = LocateNode VarNode loc VarName
    type TopValueBinder Desugared loc = LocateNode VarNode loc VarName
    type TopTypeBinder Desugared loc = LocateNode TypeNode loc TypeName
    type TypeVariable Desugared loc = LocateNode TypeNode loc LowerAlphaName
    type ConstructorBinder Desugared loc = LocateNode TypeNode loc ConName
    type LambdaBinder Desugared loc = Pattern loc Desugared -- always single pattern now

    -- Metadata
    type ExpressionMeta Desugared loc = ()
    type PatternMeta Desugared loc = Maybe (Type loc Desugared)
    type TypeMeta Desugared loc = ()

    -- Constructor extensions (no extra data)
    type VariableExtension Desugared = NoExtension
    type LambdaExtension Desugared = NoExtension
    type LetExtension Desugared = NoExtension
    type ApplicationExtension Desugared = NoExtension
    type ConstructorNodeExtension Desugared = NoExtension

    -- Syntax extensions (still has BinOp, InParens, List, Tuple but NOT multi-lam or let-patterns)
    type ExpressionExtension Desugared loc = DesugaredExpressionExtension loc
    type PatternExtension Desugared loc = ListTuplePatternExtension loc Desugared
    type TypeSyntaxExtension Desugared loc = TupleTypeExtension loc Desugared
    type DeclBodyExtension Desugared loc = Void -- ValueTypeDef merged during desugar

    -- Value declaration fields (eliminated after desugar)
    type ValueDeclPatterns Desugared loc = ()
    type ValueDeclTypeAnnotation Desugared loc = ()

    -- Declaration metadata
    type ValueDeclMetadata Desugared loc = Maybe (Type loc Desugared) -- merged type signature
    type TypeDeclMetadata Desugared loc = NoExtension

-- | Desugared-specific expression syntax (no multi-lam, no let-patterns)
data DesugaredExpressionExtension loc
    = DesugaredBinaryOperator (BinaryOperatorExtension loc Desugared)
    | DesugaredInParens (InParensExtension loc Desugared)
    | DesugaredList (ListExprExtension loc Desugared)
    | DesugaredTuple (TupleExprExtension loc Desugared)
    | DesugaredLetBangIn
        (LocateNode VarNode loc VarName)
        (Expr loc Desugared)
        (Expr loc Desugared)
    | -- | A block @{s1; ...; sn; e}@: one or more statements followed by the expression that determines the block's type and value.
      DesugaredBlock (NonEmpty (Statement loc Desugared)) (Expr loc Desugared)
    deriving (Generic)

-- Type aliases
type DesugaredExpr = Expr SourceRegion Desugared

type DesugaredExpr' = Expr' SourceRegion Desugared

type DesugaredPattern = Pattern SourceRegion Desugared

type DesugaredPattern' = Pattern' SourceRegion Desugared

type DesugaredType = Type SourceRegion Desugared

type DesugaredType' = Type' SourceRegion Desugared

type DesugaredDeclaration = Declaration SourceRegion Desugared

type DesugaredDeclaration' = Declaration' SourceRegion Desugared

type DesugaredDeclarationBody = DeclarationBody SourceRegion Desugared

type DesugaredDeclarationBody' = DeclarationBody' SourceRegion Desugared

type DesugaredTypeDeclaration = TypeDeclaration SourceRegion Desugared

type DesugaredBinaryOperator = BinaryOperator SourceRegion Desugared

instance PrettyPhase Desugared where
    prettyValueOccurrence = pretty
    prettyConstructorOccurrence = pretty
    prettyTypeOccurrence = pretty
    prettyOperatorOccurrence = pretty
    prettyInfixedOccurrence = pretty
    prettyValueBinder = pretty
    prettyTopValueBinder = pretty
    prettyTopTypeBinder = pretty
    prettyTypeVariable = pretty
    prettyConstructorBinder = pretty
    prettyLambdaBinder = prettyPattern
    prettyExpressionMeta () = Nothing
    prettyPatternMeta Nothing = Nothing
    prettyPatternMeta (Just t) = Just (prettyType t)
    prettyTypeMeta () = Nothing

instance PrettyExtensions Desugared where
    prettyExpressionExtension = prettyDesugaredExprExt
    isParenthesised = \case
        DesugaredInParens _ -> True
        _ -> False
    prettyPatternExtension = prettyListTuplePatternExt
    prettyTypeSyntaxExtension = prettyTupleTypeExt
    prettyDeclBodyExtension = absurd

prettyDesugaredExprExt :: forall loc. (PrettyPhase Desugared, PrettyPhaseLoc Desugared loc) => DesugaredExpressionExtension loc -> Doc Ann
prettyDesugaredExprExt = \case
    DesugaredBinaryOperator ext -> prettyBinaryOperatorExt ext
    DesugaredInParens ext -> prettyInParensExt ext
    DesugaredList ext -> prettyListExprExt ext
    DesugaredTuple ext -> prettyTupleExprExt ext
    DesugaredLetBangIn binder val body ->
        group
            ( "let!"
                <+> pretty binder
                <+> "="
                <+> prettyExpr val
                <> flatAlt (line <> "in" <+> prettyExpr body) (" in " <> prettyExpr body)
            )
    DesugaredBlock stmts final ->
        "{" <+> hsep (punctuate ";" (map prettyStatement (toList stmts) <> [prettyExpr final])) <+> "}"
