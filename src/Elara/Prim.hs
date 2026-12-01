{-# LANGUAGE OverloadedLists #-}

-- | Stores information about the primitive types and functions of Elara.
module Elara.Prim (
    -- * Known Type Registry
    OpaquePrim (..),
    WiredInPrim (..),
    KnownType (..),
    KnownTypeInfo (..),
    knownTypeInfo,
    wiredInPrimCtors,
    lookupByInternalName,
    lookupByQualifiedTypeName,
    allOpaquePrims,
    allWiredInPrims,
    allKnownTypes,

    -- * Primitive Operations
    PrimOp (..),
    parsePrimOp,
    primOpArity,

    -- * Module & Region Utilities
    primModuleName,
    mkPrimQual,
    mkPrimVarRef,
    elaraPrimitiveName,
    primitiveTypes,

    -- * Fixity Annotations
    fixityAnnotationConName,
    associativityAnnotationName,
    leftAssociativeAnnotationName,
    rightAssociativeAnnotationName,
    nonAssociativeAnnotationName,

    -- * Kind Context
    primKindCheckContext,

    -- * Primitive Function Names
    bindName,

    -- * Constructor Names
    trueCtorName,
    falseCtorName,
    nilCtorName,
    consCtorName,
    tuple2CtorName,
    tupleNCtorName,
    tupleNTypeName,
    ltCtorName,
    eqCtorName,
    gtCtorName,
    unitCtorName,
)
where

import Data.Data (Data)

import Data.Map.Strict qualified as Map

import Elara.AST.Name (ConName (..), ModuleName (..), Qualified (..), TypeName (..), VarName (..))
import Elara.AST.Region (Located, generatedLocated)
import Elara.Data.Kind (ElaraKind (..))
import Elara.Data.Pretty (Pretty (..))

{- | Opaque primitives: types with no source definition, backed directly by the backend.
Each gets an internal @Prim_*@ name and a user-facing alias in @Elara.Prim.elr@.
-}
data OpaquePrim
    = PrimInt
    | PrimFloat
    | PrimDouble
    | PrimString
    | PrimChar
    | PrimIO
    deriving (Bounded, Data, Enum, Eq, Ord, Show)

{- | Wired-in primitives: defined as normal source code in @stdlib/Elara.Prim.elr@,
but structurally required for the language to function (e.g. desugaring targets).
-}
data WiredInPrim
    = WiredInBool
    | WiredInList
    | WiredInTuple2
    | WiredInOrdering
    | WiredInUnit
    deriving (Bounded, Enum, Eq, Ord, Show)

-- | All types the compiler needs to reference by name.
data KnownType
    = KnownOpaque OpaquePrim
    | KnownWiredIn WiredInPrim
    deriving (Eq, Ord, Show)

-- | Core metadata for each known type.
data KnownTypeInfo = KnownTypeInfo
    { knownInternalName :: !TypeName
    -- ^ The internal compiler name, e.g. @TypeName "Prim_Int"@
    , knownUserFacingName :: !Text
    -- ^ The user-visible name for error messages, e.g. @"Int"@
    , knownQualified :: !(Qualified TypeName)
    -- ^ Fully qualified, e.g. @Qualified (TypeName "Prim_Int") primModuleName@
    }
    deriving (Show)

-- | The registry: metadata for each known type.
knownTypeInfo :: KnownType -> KnownTypeInfo
knownTypeInfo = \case
    KnownOpaque PrimInt -> mkInfo "Prim_Int" "Int"
    KnownOpaque PrimFloat -> mkInfo "Prim_Float" "Float"
    KnownOpaque PrimDouble -> mkInfo "Prim_Double" "Double"
    KnownOpaque PrimString -> mkInfo "Prim_String" "String"
    KnownOpaque PrimChar -> mkInfo "Prim_Char" "Char"
    KnownOpaque PrimIO -> mkInfo "Prim_IO" "IO"
    KnownWiredIn WiredInBool -> mkInfo "Bool" "Bool"
    KnownWiredIn WiredInList -> mkInfo "List" "List"
    KnownWiredIn WiredInTuple2 -> mkInfo "Tuple2" "Tuple2"
    KnownWiredIn WiredInOrdering -> mkInfo "Ordering" "Ordering"
    KnownWiredIn WiredInUnit -> mkInfo "Unit" "Unit"
  where
    mkInfo :: Text -> Text -> KnownTypeInfo
    mkInfo internal user =
        KnownTypeInfo
            (TypeName internal)
            user
            (mkPrimQual (TypeName internal))

-- | The unqualified constructor names for each wired-in primitive.
wiredInPrimCtors :: WiredInPrim -> [Qualified ConName]
wiredInPrimCtors = \case
    WiredInBool -> [trueCtorName, falseCtorName]
    WiredInList -> [nilCtorName, consCtorName]
    WiredInTuple2 -> [tuple2CtorName]
    WiredInOrdering -> [ltCtorName, eqCtorName, gtCtorName]
    WiredInUnit -> [unitCtorName]

allOpaquePrims :: [OpaquePrim]
allOpaquePrims = universe

allWiredInPrims :: [WiredInPrim]
allWiredInPrims = universe

allKnownTypes :: [KnownType]
allKnownTypes = (KnownOpaque <$> allOpaquePrims) ++ (KnownWiredIn <$> allWiredInPrims)

-- | Look up a known type by its internal 'TypeName' (e.g. @TypeName "Prim_Int"@).
lookupByInternalName :: TypeName -> Maybe KnownType
lookupByInternalName tn = Map.lookup tn internalNameMap
  where
    internalNameMap :: Map TypeName KnownType
    internalNameMap = Map.fromList [(knownInternalName (knownTypeInfo p), p) | p <- allKnownTypes]
    {-# NOINLINE internalNameMap #-}

-- | Check if a qualified type name refers to a known type.
lookupByQualifiedTypeName :: Qualified TypeName -> Maybe KnownType
lookupByQualifiedTypeName (Qualified tn modName)
    | modName == primModuleName = lookupByInternalName tn
    | otherwise = Nothing

-- | Primitive operations, resolved from @elaraPrimitive@ string keys during the ToCore stage.
data PrimOp
    = PrimIntAdd
    | PrimIntSubtract
    | PrimIntMultiply
    | PrimIntDivide
    | PrimIntRemainder
    | PrimIntNegate
    | PrimPrintln
    | PrimToString
    | PrimStringCons
    | PrimStringHead
    | PrimStringIsEmpty
    | PrimStringTail
    | PrimEquals
    | PrimCompare
    | PrimIOPure
    | PrimIOBind
    | PrimThrowError
    | PrimDebugWithMsg
    | PrimReadFile
    | PrimGetArgs
    deriving (Bounded, Data, Enum, Eq, Generic, Ord, Show)

instance Pretty PrimOp

-- | Parse an @elaraPrimitive@ string key into a typed 'PrimOp'.
parsePrimOp :: Text -> Maybe PrimOp
parsePrimOp = \case
    "+" -> Just PrimIntAdd
    "-" -> Just PrimIntSubtract
    "*" -> Just PrimIntMultiply
    "/" -> Just PrimIntDivide
    "%" -> Just PrimIntRemainder
    "negate" -> Just PrimIntNegate
    "println" -> Just PrimPrintln
    "toString" -> Just PrimToString
    "stringCons" -> Just PrimStringCons
    "stringHead" -> Just PrimStringHead
    "stringIsEmpty" -> Just PrimStringIsEmpty
    "stringTail" -> Just PrimStringTail
    "==" -> Just PrimEquals
    "compare" -> Just PrimCompare
    "pure" -> Just PrimIOPure
    ">>=" -> Just PrimIOBind
    "error" -> Just PrimThrowError
    "debugWithMsg" -> Just PrimDebugWithMsg
    "readFile" -> Just PrimReadFile
    "getArgs" -> Just PrimGetArgs
    _ -> Nothing

-- | The arity of each primitive operation.
primOpArity :: PrimOp -> Int
primOpArity = \case
    PrimIntAdd -> 2
    PrimIntSubtract -> 2
    PrimIntMultiply -> 2
    PrimIntDivide -> 2
    PrimIntRemainder -> 2
    PrimIntNegate -> 1
    PrimPrintln -> 1
    PrimToString -> 1
    PrimStringCons -> 2
    PrimStringHead -> 1
    PrimStringIsEmpty -> 1
    PrimStringTail -> 1
    PrimEquals -> 2
    PrimCompare -> 2
    PrimIOPure -> 1
    PrimIOBind -> 2
    PrimThrowError -> 1
    PrimDebugWithMsg -> 2
    PrimReadFile -> 1
    PrimGetArgs -> 0

primModuleName :: ModuleName
primModuleName = ModuleName ["Elara", "Prim"]

mkPrimQual :: c -> Qualified c
mkPrimQual c = Qualified c primModuleName

mkPrimVarRef :: c -> Located (Qualified c)
mkPrimVarRef c = generatedLocated (Just "<primitive>") (mkPrimQual c)

elaraPrimitiveName :: IsString s => Qualified s
elaraPrimitiveName = mkPrimQual "elaraPrimitive"

-- Elara.Prim.>>= for IO
bindName :: Qualified VarName
bindName = mkPrimQual (OperatorVarName ">>=")

-- | Type names to seed into the primitive rename state.
primitiveTypes :: [TypeName]
primitiveTypes =
    knownInternalName . knownTypeInfo . KnownOpaque <$> allOpaquePrims

fixityAnnotationConName :: Qualified ConName
fixityAnnotationConName = mkPrimQual (ConName "Fixity")

associativityAnnotationName :: Qualified TypeName
associativityAnnotationName = mkPrimQual (TypeName "Associativity")

leftAssociativeAnnotationName :: Qualified ConName
leftAssociativeAnnotationName = mkPrimQual (ConName "LeftAssociative")

rightAssociativeAnnotationName :: Qualified ConName
rightAssociativeAnnotationName = mkPrimQual (ConName "RightAssociative")

nonAssociativeAnnotationName :: Qualified ConName
nonAssociativeAnnotationName = mkPrimQual (ConName "NonAssociative")

primKindCheckContext :: Map (Qualified TypeName) ElaraKind
primKindCheckContext =
    fromList
        [ (knownQualified (knownTypeInfo (KnownOpaque PrimIO)), FunctionKind TypeKind TypeKind)
        , (knownQualified (knownTypeInfo (KnownWiredIn WiredInList)), FunctionKind TypeKind TypeKind)
        , (knownQualified (knownTypeInfo (KnownWiredIn WiredInTuple2)), FunctionKind TypeKind (FunctionKind TypeKind TypeKind))
        ]
        <> fromList ((\kt -> (knownQualified (knownTypeInfo kt), TypeKind)) <$> allKnownTypes)

trueCtorName, falseCtorName :: Qualified ConName
trueCtorName = mkPrimQual (ConName "True")
falseCtorName = mkPrimQual (ConName "False")

nilCtorName, consCtorName :: Qualified ConName
nilCtorName = mkPrimQual (ConName "Nil")
consCtorName = mkPrimQual (ConName "Cons")

tuple2CtorName :: Qualified ConName
tuple2CtorName = mkPrimQual (ConName "Tuple2")

ltCtorName, eqCtorName, gtCtorName :: Qualified ConName
ltCtorName = mkPrimQual (ConName "LT")
eqCtorName = mkPrimQual (ConName "EQ")
gtCtorName = mkPrimQual (ConName "GT")

unitCtorName :: Qualified ConName
unitCtorName = mkPrimQual (ConName "Unit")

tupleNCtorName :: Int -> Qualified ConName
tupleNCtorName n = mkPrimQual (ConName ("Tuple" <> show n))

tupleNTypeName :: Int -> Qualified TypeName
tupleNTypeName n = mkPrimQual (TypeName ("Tuple" <> show n))
