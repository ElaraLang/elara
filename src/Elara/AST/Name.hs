{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE FunctionalDependencies #-}
{-# LANGUAGE GeneralisedNewtypeDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

module Elara.AST.Name where

import Data.Aeson (ToJSON)
import Data.Data (Data)
import Data.Generics.Product
import Text.Show (Show (..))

import Data.Text qualified as T (intercalate)

import Elara.AST.Region (Located, unlocated)
import Elara.Data.Pretty
import Elara.Data.Unique
import Prelude hiding (Show, show)

import Elara.Data.Pretty.Styles qualified as Style

newtype ModuleName = ModuleName (NonEmpty Text)
    deriving (Data, Eq, Generic, Ord, Show)

{- | A valid Variable name. This includes anything that could appear in `let [name] = ...`
In other words, a normal alphanumeric name, or a parenthesis wrapped operator name
-}
data VarName
    = -- | A normal alphanumeric name
      NormalVarName LowerAlphaName
    | -- | An operator var name. Note that while in the source code, the name must be surrounded in parentheses, this is not the case in the AST!
      OperatorVarName OpName
    deriving (Data, Eq, Generic, Ord, Show)

instance IsString VarName where
    fromString = NormalVarName . fromString

{- | A lowercase alphanumeric name. Could be used for variables or type variables
Since type variables can't be operators though, we don't use 'VarName' for them
-}
newtype LowerAlphaName = LowerAlphaName Text
    deriving (Data, Eq, Generic, IsString, Ord, Show)

-- | A name that _must_ represent the name of a type
newtype TypeName = TypeName Text
    deriving (Data, Eq, Generic, IsString, Ord, Semigroup, Show)

-- | A name that represents the name of some operator, typically on the value level but potentially on the type level
newtype OpName = OpName Text
    deriving (Data, Eq, Generic, IsString, Ord, Show)

-- | A name that must represent the name of a constructor
newtype ConName = ConName Text
    deriving (Data, Eq, Generic, IsString, Ord, Semigroup, Show)

-- | Any type of name
data Name
    = NameValue LowerAlphaName
    | NameType TypeName
    | NameOp OpName
    | NameCon ConName
    deriving (Data, Eq, Generic, Ord, Show)

instance Hashable Name
instance Hashable TypeName
instance Hashable VarName
instance Hashable OpName
instance Hashable ConName
instance Hashable LowerAlphaName

type UniqueName = Unique Name

class NameLike name where
    -- | Get the name as a Text. This will not include qualification, if present
    nameText :: name -> Text

    -- | Get the full name, including qualification, if present
    fullNameText :: name -> Text

    moduleName :: name -> Maybe ModuleName
    moduleName _ = Nothing

{- | The name of a top-level declaration, preserving whether it is a value or type binding.

Unlike 'Name', this retains the original 'VarName' or 'TypeName' to avoid losing information.
-}
data DeclName
    = DeclVar VarName
    | DeclType TypeName
    deriving (Data, Eq, Generic, Ord, Show)

data InfixName var con = InfixVar var | InfixCon con
    deriving (Data, Eq, Generic, Ord, Show)

instance (Pretty var, Pretty con) => Pretty (InfixName var con) where
    pretty (InfixVar v) = pretty v
    pretty (InfixCon v) = pretty v

class ToName name where
    toName :: name -> Name

instance ToName VarName where
    toName (NormalVarName n) = NameValue n
    toName (OperatorVarName n) = NameOp n

instance ToName TypeName where
    toName = NameType

instance ToName ConName where
    toName = NameCon

instance ToName OpName where
    toName = NameOp

instance ToName LowerAlphaName where
    toName = NameValue

instance ToName DeclName where
    toName (DeclVar vn) = toName vn
    toName (DeclType tn) = toName tn

instance ToName Name where
    toName = identity

instance ToName n => ToName (MaybeQualified n) where
    toName (MaybeQualified n _) = toName n

instance ToName n => ToName (Qualified n) where
    toName (Qualified n _) = toName n

instance NameLike VarName where
    nameText (NormalVarName name) = nameText name
    nameText (OperatorVarName name) = nameText name
    fullNameText = nameText

instance NameLike LowerAlphaName where
    nameText (LowerAlphaName name) = name
    fullNameText = nameText

instance NameLike TypeName where
    nameText (TypeName name) = name
    fullNameText = nameText

instance NameLike ConName where
    nameText (ConName name) = name
    fullNameText = nameText

instance NameLike OpName where
    nameText (OpName name) = name
    fullNameText = nameText

instance NameLike ModuleName where
    nameText (ModuleName name) = T.intercalate "." (toList name)
    fullNameText = nameText

instance NameLike n => NameLike (MaybeQualified n) where
    nameText (MaybeQualified name _) = nameText name
    fullNameText (MaybeQualified name modName) =
        maybe
            (nameText name)
            (\m -> nameText m <> "." <> nameText name)
            modName

    moduleName (MaybeQualified _ modName) = modName

instance NameLike n => NameLike (Qualified n) where
    nameText (Qualified name _) = nameText name
    fullNameText (Qualified name modName) =
        nameText modName <> "." <> nameText name

    moduleName (Qualified _ modName) = Just modName

instance NameLike n => NameLike (Unqualified n) where
    nameText (Unqualified name) = nameText name
    fullNameText (Unqualified name) = nameText name

    moduleName _ = Nothing

instance NameLike Name where
    nameText (NameValue name) = nameText name
    nameText (NameType name) = nameText name
    nameText (NameOp name) = nameText name
    nameText (NameCon name) = nameText name

    fullNameText (NameValue name) = fullNameText name
    fullNameText (NameType name) = fullNameText name
    fullNameText (NameOp name) = fullNameText name
    fullNameText (NameCon name) = fullNameText name

    moduleName (NameValue name) = moduleName name
    moduleName (NameType name) = moduleName name
    moduleName (NameOp name) = moduleName name
    moduleName (NameCon name) = moduleName name

instance NameLike DeclName where
    nameText (DeclVar vn) = nameText vn
    nameText (DeclType tn) = nameText tn
    fullNameText (DeclVar vn) = fullNameText vn
    fullNameText (DeclType tn) = fullNameText tn

instance NameLike n => NameLike (Located n) where
    nameText = nameText . view unlocated
    fullNameText = fullNameText . view unlocated
    moduleName = moduleName . view unlocated

data MaybeQualified name = MaybeQualified
    { _maybeQualifiedName :: name
    , _maybeQualifiedQualifier :: Maybe ModuleName
    }
    deriving (Data, Eq, Foldable, Functor, Generic, Ord, Show, Traversable)

data Qualified name = Qualified
    { _qualifiedName :: name
    , qualifier :: ModuleName
    }
    deriving (Data, Eq, Foldable, Functor, Generic, Ord, Show, Traversable)

unqualified :: Lens' (Qualified name) name
unqualified =
    lens
        _qualifiedName
        (\q n -> q{_qualifiedName = n})

newtype Unqualified name = Unqualified
    { _unqualifiedName :: name
    }
    deriving (Data, Eq, Foldable, Functor, Generic, Ord, Show, Traversable)

instance {-# OVERLAPPABLE #-} Pretty x => Pretty (MaybeQualified x) where
    pretty (MaybeQualified n (Just m)) = pretty m <> "." <> pretty n
    pretty (MaybeQualified n Nothing) = pretty n

instance {-# OVERLAPPABLE #-} Pretty x => Pretty (Qualified x) where
    pretty (Qualified n m) = pretty m <> "." <> pretty n

instance {-# OVERLAPPABLE #-} Pretty x => Pretty (Unqualified x) where
    pretty uq = pretty (uq ^. name)

instance Pretty Name where
    pretty (NameValue name) = pretty name
    pretty (NameType name) = pretty name
    pretty (NameOp name) = pretty name
    pretty (NameCon name) = pretty name

instance Pretty DeclName where
    pretty = pretty . toName

instance Pretty ModuleName where
    pretty (ModuleName m) = Style.moduleName (hcat (punctuate "." (fmap pretty (toList m))))

instance Pretty VarName where
    pretty (NormalVarName n) = Style.varName (pretty n)
    pretty (OperatorVarName n) = "(" <> pretty n <> ")"

instance Pretty (MaybeQualified VarName) where
    pretty (MaybeQualified (OperatorVarName n) (Just q)) = "(" <> pretty q <> "." <> pretty n <> ")"
    pretty (MaybeQualified n (Just q)) = pretty q <> "." <> pretty n
    pretty (MaybeQualified n Nothing) = pretty n

instance Pretty TypeName where
    pretty (TypeName n) = Style.typeName (pretty n)

instance Pretty ConName where
    pretty (ConName n) = Style.constructor (pretty n)

instance Pretty OpName where
    pretty (OpName n) = Style.operator (pretty n)

instance Pretty LowerAlphaName where
    pretty (LowerAlphaName n) = pretty n

instance ToJSON n => ToJSON (Qualified n)

instance ToJSON ModuleName
instance ToJSON VarName
instance ToJSON OpName
instance ToJSON ConName

instance ToJSON TypeName

instance ToJSON LowerAlphaName

instance ToJSON Name

instance Hashable b => Hashable (Qualified b)

instance Hashable ModuleName

class HasName a n | a -> n where
    name :: Lens' a n

instance HasName (MaybeQualified n) n where
    name = field @"_maybeQualifiedName"

instance HasName (Qualified n) n where
    name = field @"_qualifiedName"

instance HasName (Unqualified n) n where
    name = field @"_unqualifiedName"

instance HasName Name Name where
    name = lensVL identity
