{-# LANGUAGE TypeData #-}
{-# LANGUAGE UndecidableInstances #-}

module Elara.AST.Phases.Typed where

import Elara.AST.Location
import Elara.AST.Name (ConName, OpName, Qualified, TypeName, VarName)
import Elara.AST.Phase
import Elara.AST.Pretty
import Elara.AST.Region (SourceRegion)
import Elara.AST.Types (TypedLambdaParam (..))
import Elara.AST.VarRef (VarRef)
import Elara.Data.Kind (ElaraKind)
import Elara.Data.Pretty (Pretty (..))
import Elara.Data.Unique (Unique)
import Elara.TypeInfer.Type (Monotype)
import Elara.TypeInfer.Unique (UniqueTyVar)

import Elara.AST.Types qualified as AST
import Elara.TypeInfer.Type qualified as Infer

type data Typed

instance ElaraPhase Typed where
    type ValueOccurrence Typed loc = LocateNode VarNode loc (VarRef VarName)
    type ConstructorOccurrence Typed loc = LocateNode TypeNode loc (Qualified ConName)
    type TypeOccurrence Typed loc = LocateNode TypeNode loc (Qualified TypeName)
    type OperatorOccurrence Typed loc = LocateNode VarNode loc (VarRef OpName)
    type InfixedOccurrence Typed loc = LocateNode VarNode loc (VarRef VarName)

    type ValueBinder Typed loc = LocateNode VarNode loc (Unique VarName)
    type TopValueBinder Typed loc = LocateNode VarNode loc (Qualified VarName)
    type TopTypeBinder Typed loc = LocateNode TypeNode loc (Qualified TypeName)
    type TypeVariable Typed loc = LocateNode TypeNode loc UniqueTyVar
    type ConstructorBinder Typed loc = LocateNode TypeNode loc (Qualified ConName)
    type LambdaBinder Typed loc = TypedLambdaParam (Unique VarName) loc Typed

    type ExpressionMeta Typed loc = Monotype SourceRegion
    type PatternMeta Typed loc = Monotype SourceRegion
    type TypeMeta Typed loc = ElaraKind

    type VariableExtension Typed = Infer.Type SourceRegion
    type LambdaExtension Typed = NoExtension
    type LetExtension Typed = NoExtension
    type ApplicationExtension Typed = NoExtension
    type ConstructorNodeExtension Typed = NoExtension

    type ExpressionExtension Typed loc = Void
    type PatternExtension Typed loc = Void
    type TypeSyntaxExtension Typed loc = Void
    type DeclBodyExtension Typed loc = Void

    type ValueDeclPatterns Typed loc = ()
    type ValueDeclTypeAnnotation Typed loc = ()

    type ValueDeclMetadata Typed loc = Infer.Type SourceRegion
    type TypeDeclMetadata Typed loc = ElaraKind

-- Type aliases (qualified AST to avoid clash with Infer.Type)
type TypedExpr = AST.Expr SourceRegion Typed

type TypedExpr' = AST.Expr' SourceRegion Typed

type TypedPattern = AST.Pattern SourceRegion Typed

type TypedPattern' = AST.Pattern' SourceRegion Typed

type TypedType = AST.Type SourceRegion Typed

type TypedType' = AST.Type' SourceRegion Typed

type TypedDeclaration = AST.Declaration SourceRegion Typed

type TypedDeclaration' = AST.Declaration' SourceRegion Typed

type TypedDeclarationBody = AST.DeclarationBody SourceRegion Typed

type TypedDeclarationBody' = AST.DeclarationBody' SourceRegion Typed

type TypedTypeDeclaration = AST.TypeDeclaration SourceRegion Typed

instance PrettyPhase Typed where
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
    prettyLambdaBinder = prettyTypedLambdaParam
    prettyExpressionMeta t = Just (pretty t)
    prettyPatternMeta t = Just (pretty t)
    prettyTypeMeta k = Just (pretty k)

instance PrettyExtensions Typed where
    prettyExpressionExtension = absurd
    prettyPatternExtension = absurd
    prettyTypeSyntaxExtension = absurd
    prettyDeclBodyExtension = absurd
