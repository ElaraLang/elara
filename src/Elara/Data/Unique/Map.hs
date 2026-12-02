{- | Efficient maps keyed by some 'Unique k'.
Intended to be imported qualified
-}
module Elara.Data.Unique.Map (UniqueMap, empty, insert, lookup, fromList, union) where

import Data.IntMap.Strict qualified as IntMap

import Elara.Data.Pretty (Pretty (..))
import Elara.Data.Unique (Unique (..))
import Prelude hiding (empty, fromList)

-- | A 'UniqueMap' is simply an 'IntMap' over the underlying 'Unique'\'s identifier
newtype UniqueMap k v = UniqueMap (IntMap v)
    deriving (Foldable, Functor)

instance Pretty v => Pretty (UniqueMap k v) where
    pretty (UniqueMap m) = pretty (IntMap.toList m)

empty :: UniqueMap k v
empty = UniqueMap IntMap.empty

insert :: Unique k -> v -> UniqueMap k v -> UniqueMap k v
insert (Unique _ i) v (UniqueMap m) = UniqueMap (IntMap.insert i v m)

lookup :: Unique k -> UniqueMap k v -> Maybe v
lookup (Unique _ i) (UniqueMap m) = IntMap.lookup i m

fromList :: [(Unique k, v)] -> UniqueMap k v
fromList = foldl' (\m (k, v) -> insert k v m) empty

union :: UniqueMap k v -> UniqueMap k v -> UniqueMap k v
union (UniqueMap a) (UniqueMap b) = UniqueMap (IntMap.union a b)
