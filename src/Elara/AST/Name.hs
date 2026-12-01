-- | The kinds of name used in the AST
module Elara.AST.Name (
    ModuleName (..),
    VarName (..),
    LowerAlphaName (..),
    OpName (..),
    TypeName (..),
    ConName (..),
    Name (..),
    DeclName (..),
    InfixName (..),
    MaybeQualified (..),
    Qualified (..),
    unqualified,
    NameLike (..),
    ToName (..),
)
where

import Data.Data (Data)
import Text.Show (Show (..))

import Data.Text qualified as T (intercalate)

import Elara.AST.Region (Located, unlocated)
import Elara.Data.Pretty
import Prelude hiding (Show, show)

import Elara.Data.Pretty.Styles qualified as Style

-- | Things with a textual name
class NameLike name where
    -- | Get the name as a 'Text'. This will not include qualification, if present
    nameText :: name -> Text

-- | Names that can be widened to the catch-all t'Name'
class ToName name where
    -- | Convert to a t'Name', removing any qualification if present.
    toName :: name -> Name

-- | The dot-separated name of a module, e.g. @Elara.Prim@
newtype ModuleName = ModuleName (NonEmpty Text)
    deriving (Data, Eq, Generic, Ord, Show)

instance Hashable ModuleName

instance NameLike ModuleName where
    nameText (ModuleName name) = T.intercalate "." (toList name)

instance Pretty ModuleName where
    pretty (ModuleName m) = Style.moduleName (hcat (punctuate "." (fmap pretty (toList m))))

{- | A valid Variable name. This includes anything that could appear in `let [name] = ...`
In other words, a normal alphanumeric name, or a parenthesis wrapped operator name
-}
data VarName
    = -- | A normal alphanumeric name
      NormalVarName LowerAlphaName
    | {- | An operator var name.
      Note that while in the source code, the name must be surrounded in parentheses, this is not the case in the AST!
      In fact, the underlying 'OpName' must _not_ include parentheses.
      -}
      OperatorVarName OpName
    deriving (Data, Eq, Generic, Ord, Show)

instance Hashable VarName

instance IsString VarName where
    fromString = NormalVarName . fromString

instance NameLike VarName where
    nameText (NormalVarName name) = nameText name
    nameText (OperatorVarName name) = nameText name

instance ToName VarName where
    toName (NormalVarName n) = NameValue n
    toName (OperatorVarName n) = NameOp n

instance Pretty VarName where
    pretty (NormalVarName n) = Style.varName (pretty n)
    pretty (OperatorVarName n) = "(" <> pretty n <> ")"

{- | A lowercase alphanumeric name. Could be used for variables or type variables
Since type variables can't be operators though, we don't use 'VarName' for them
-}
newtype LowerAlphaName = LowerAlphaName Text
    deriving (Data, Eq, Generic, IsString, Ord, Show)

instance Hashable LowerAlphaName

instance NameLike LowerAlphaName where
    nameText (LowerAlphaName name) = name

instance ToName LowerAlphaName where
    toName = NameValue

instance Pretty LowerAlphaName where
    pretty (LowerAlphaName n) = pretty n

-- | A symbolic operator name such as @+@, typically on the value level but potentially on the type level
newtype OpName = OpName Text
    deriving (Data, Eq, Generic, IsString, Ord, Show)

instance Hashable OpName

instance NameLike OpName where
    nameText (OpName name) = name

instance ToName OpName where
    toName = NameOp

instance Pretty OpName where
    pretty (OpName n) = Style.operator (pretty n)

-- | The name of a type, e.g. @Bool@, _not_ a data constructor (t'ConName')
newtype TypeName = TypeName Text
    deriving (Data, Eq, Generic, IsString, Ord, Semigroup, Show)

instance Hashable TypeName

instance NameLike TypeName where
    nameText (TypeName name) = name

instance ToName TypeName where
    toName = NameType

instance Pretty TypeName where
    pretty (TypeName n) = Style.typeName (pretty n)

-- | The name of a data constructor, e.g. @True@, _not_ a type (t'TypeName')
newtype ConName = ConName Text
    deriving (Data, Eq, Generic, Ord, Show)

instance Hashable ConName

instance NameLike ConName where
    nameText (ConName name) = name

instance ToName ConName where
    toName = NameCon

instance Pretty ConName where
    pretty (ConName n) = Style.constructor (pretty n)

{- | A name from any namespace, for code that has to handle all of them, such as lookups and errors.
Prefer a more specific type where the namespace is known.

Unlike 'VarName', alphanumeric and operator value names are separate cases here.
-}
data Name
    = -- | An alphanumeric value name
      NameValue LowerAlphaName
    | -- | A type name
      NameType TypeName
    | -- | An operator name
      NameOp OpName
    | -- | A data constructor name
      NameCon ConName
    deriving (Data, Eq, Generic, Ord, Show)

instance Hashable Name

instance NameLike Name where
    nameText (NameValue name) = nameText name
    nameText (NameType name) = nameText name
    nameText (NameOp name) = nameText name
    nameText (NameCon name) = nameText name

instance ToName Name where
    toName = identity

instance Pretty Name where
    pretty (NameValue name) = pretty name
    pretty (NameType name) = pretty name
    pretty (NameOp name) = pretty name
    pretty (NameCon name) = pretty name

{- | The name of a top-level declaration, preserving whether it is a value (@let@) or type (@type@) binding.

Unlike t'Name', this retains the original t'VarName' or t'TypeName' to avoid losing information.
-}
data DeclName
    = DeclVar VarName
    | DeclType TypeName
    deriving (Data, Eq, Generic, Ord, Show)

instance NameLike DeclName where
    nameText (DeclVar vn) = nameText vn
    nameText (DeclType tn) = nameText tn

instance ToName DeclName where
    toName (DeclVar vn) = toName vn
    toName (DeclType tn) = toName tn

instance Pretty DeclName where
    pretty = pretty . toName

-- | The target of an infixed operator, such as @a \`f\` b@ or @a \`Pair\` b@
data InfixName var con
    = -- | A variable name acts as the operator
      InfixVar var
    | -- | A constructor name acts as the operator
      InfixCon con
    deriving (Data, Eq, Generic, Ord, Show)

instance (Pretty var, Pretty con) => Pretty (InfixName var con) where
    pretty (InfixVar v) = pretty v
    pretty (InfixCon v) = pretty v

-- | A name as written in source, where the module qualifier is optional. See t'Qualified' for resolved names
data MaybeQualified name = MaybeQualified
    { _maybeQualifiedName :: name
    , _maybeQualifiedQualifier :: Maybe ModuleName
    }
    deriving (Data, Eq, Foldable, Functor, Generic, Ord, Show, Traversable)

instance NameLike n => NameLike (MaybeQualified n) where
    nameText (MaybeQualified name _) = nameText name

instance ToName n => ToName (MaybeQualified n) where
    toName (MaybeQualified n _) = toName n

instance {-# OVERLAPPABLE #-} Pretty x => Pretty (MaybeQualified x) where
    pretty (MaybeQualified n (Just m)) = pretty m <> "." <> pretty n
    pretty (MaybeQualified n Nothing) = pretty n

instance Pretty (MaybeQualified VarName) where
    pretty (MaybeQualified (OperatorVarName n) (Just q)) = "(" <> pretty q <> "." <> pretty n <> ")"
    pretty (MaybeQualified n (Just q)) = pretty q <> "." <> pretty n
    pretty (MaybeQualified n Nothing) = pretty n

-- | A name qualified with the 'ModuleName' it belongs to
data Qualified name = Qualified
    { _qualifiedName :: name
    , qualifier :: ModuleName
    }
    deriving (Data, Eq, Foldable, Functor, Generic, Ord, Show, Traversable)

-- | The name without its module qualifier
unqualified :: Lens' (Qualified name) name
unqualified =
    lens
        _qualifiedName
        (\q n -> q{_qualifiedName = n})

instance Hashable b => Hashable (Qualified b)

instance NameLike n => NameLike (Qualified n) where
    nameText (Qualified name _) = nameText name

instance ToName n => ToName (Qualified n) where
    toName (Qualified n _) = toName n

instance {-# OVERLAPPABLE #-} Pretty x => Pretty (Qualified x) where
    pretty (Qualified n m) = pretty m <> "." <> pretty n

instance NameLike n => NameLike (Located n) where
    nameText = nameText . view unlocated
