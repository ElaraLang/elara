{-# OPTIONS_GHC -Wno-orphans #-}

module Arbitrary.AST where

import Hedgehog hiding (Var)

import Hedgehog.Gen qualified as Gen
import Hedgehog.Range qualified as Range

import Arbitrary.Literals
import Arbitrary.Names
import Elara.AST.Extensions
import Elara.AST.Name
import Elara.AST.Phase (NoExtension (..))
import Elara.AST.Phases.Frontend
import Elara.AST.Types
import Elara.Data.AtLeast2List (AtLeast2List (AtLeast2List))
import Normalise (mkExpr, mkPat, mkStatement)
import Prelude hiding (Op)

smallRecursive :: [Gen a] -> [Gen a]
smallRecursive = fmap (Gen.scale (round . (* (0.6 :: Double)) . fromIntegral))

genPattern :: Gen (Pattern () Frontend)
genPattern =
    Gen.recursive
        Gen.choice
        [ Normalise.mkPat . PVar . NormalVarName <$> genNormalVarName
        , pure (Normalise.mkPat PWildcard)
        , pure (Normalise.mkPat PUnit)
        , Normalise.mkPat . PInt <$> genInteger
        , Normalise.mkPat . PFloat <$> genDouble
        , Normalise.mkPat . PString <$> genLowerAlphaText
        , Normalise.mkPat . PChar <$> Gen.unicode
        ]
        ( smallRecursive
            [ Gen.subterm2 genPattern genPattern (\x y -> Normalise.mkPat (PExtension (ConsPattern x y)))
            , Normalise.mkPat . PExtension . ListPattern <$> Gen.list (Range.linear 0 5) genPattern
            , (\c ps -> Normalise.mkPat (PCon c ps))
                <$> genMaybeQualified genConName
                <*> Gen.list (Range.linear 0 5) genPattern
            ]
        )

genBinaryOperator :: Gen (BinaryOperator () Frontend)
genBinaryOperator =
    Gen.choice
        [ SymOp () <$> genMaybeQualified genOpName
        , InfixedOp () <$> genInfixName
        ]

genInfixName :: Gen (InfixName (MaybeQualified VarName) (MaybeQualified ConName))
genInfixName =
    Gen.choice
        [ InfixVar . fmap NormalVarName <$> genMaybeQualified genNormalVarName
        , InfixCon <$> genMaybeQualified genConName
        ]

genExpr :: Gen (Expr () Frontend)
genExpr = Normalise.mkExpr <$> genExpr'

genExpr' :: Gen (Expr' () Frontend)
genExpr' =
    Gen.recursive
        Gen.choice
        [ EInt <$> genInteger
        , EFloat <$> genDouble
        , EString <$> genLowerAlphaText
        , EChar <$> Gen.unicode
        , EVar NoExtension <$> genMaybeQualified genVarName
        , ECon NoExtension <$> genMaybeQualified genConName
        ]
        ( smallRecursive
            [ Gen.subtermM
                genExpr'
                ( \x -> do
                    pats <- Gen.list (Range.linear 0 3) genPattern
                    let body = Normalise.mkExpr x
                    pure $ case pats of
                        [] -> EExtension (FrontendMultiLam [Normalise.mkPat PWildcard] body)
                        _ -> EExtension (FrontendMultiLam pats body)
                )
            , Gen.subtermM2 genExpr' genExpr' (\x y -> pure $ EApp NoExtension (Normalise.mkExpr x) (Normalise.mkExpr y))
            , Gen.subtermM3 genExpr' genExpr' genExpr' (\x y z -> pure $ EIf (Normalise.mkExpr x) (Normalise.mkExpr y) (Normalise.mkExpr z))
            , Gen.subtermM2
                genExpr'
                genExpr'
                ( \y z -> do
                    op <- genBinaryOperator
                    pure $ EExtension (FrontendBinaryOperator (BinaryOperatorExpression op (Normalise.mkExpr y) (Normalise.mkExpr z)))
                )
            , EExtension . FrontendList . ListExpression <$> Gen.list (Range.linear 0 10) genExpr
            , Gen.subtermM
                genExpr'
                ( \x -> do
                    cases <- Gen.list (Range.linear 0 5) (liftA2 (,) genPattern genExpr)
                    pure $ EMatch (Normalise.mkExpr x) cases
                )
            , Gen.subtermM2
                genExpr'
                genExpr'
                ( \x y -> do
                    n <- genVarName
                    pats <- Gen.list (Range.linear 0 5) genPattern
                    let e = Normalise.mkExpr x
                    let body = Normalise.mkExpr y
                    pure $ case pats of
                        [] -> ELetIn NoExtension n e body
                        _ -> EExtension (FrontendLetInWithPatterns n pats e body)
                )
            , EExtension . FrontendTuple . TupleExpression <$> (AtLeast2List <$> genExpr <*> genExpr <*> Gen.list (Range.linear 0 10) genExpr)
            ]
        )

genStatement :: Gen (Statement () Frontend)
genStatement = Normalise.mkStatement <$> genStatement'

genStatement' :: Gen (Statement' () Frontend)
genStatement' =
    Gen.choice
        [ SExpr <$> genExpr
        , do
            n <- genVarName
            pats <- Gen.list (Range.linear 0 5) genPattern
            SLet n pats <$> genExpr
        , SLetBang <$> genVarName <*> genExpr
        ]

genBlock' :: Gen (Expr' () Frontend)
genBlock' = EExtension . FrontendBlock <$> Gen.nonEmpty (Range.linear 2 10) genStatement
