{-@ LIQUID "--reflection" @-}
{-@ LIQUID "--ple"        @-}

module LH.ParserSpec (
    Table (..),
    isPrefix,
    noPrefixOf,
    noPrefixShadow,
    notElemKey,
    uniqueKeys,
    allNonEmpty,
    lookupKey,
    UniqueSpec (..),
    PrefixSafeSpec (..),
    mkUniqueSpec,
    mkPrefixSafeSpec,
    Proof,
    (?),
    prefixReflexive,
    noPrefixOfImpliesNotElem,
    noPrefixImpliesUnique,
    lookupSwap,
    lookupHeadUnique,
) where

type Proof = ()

infixl 3 ?
(?) :: a -> Proof -> a
x ? _ = x

data Table k v = TEmpty | TCons k v (Table k v)
    deriving (Eq, Show)

{-@ reflect isPrefix @-}
isPrefix :: (Eq a) => [a] -> [a] -> Bool
isPrefix [] _ = True
isPrefix (_ : _) [] = False
isPrefix (x : xs) (y : ys) = x == y && isPrefix xs ys

{-@ reflect noPrefixOf @-}
noPrefixOf :: (Eq a) => [a] -> [[a]] -> Bool
noPrefixOf _ [] = True
noPrefixOf k (y : ys) = not (isPrefix k y) && noPrefixOf k ys

-- | Invariant for unprotected ordered choice: no earlier key is a prefix of a
-- later key.
{-@ reflect noPrefixShadow @-}
noPrefixShadow :: (Eq a) => [[a]] -> Bool
noPrefixShadow [] = True
noPrefixShadow (x : xs) = noPrefixOf x xs && noPrefixShadow xs

{-@ reflect notElemKey @-}
notElemKey :: (Eq a) => a -> [a] -> Bool
notElemKey _ [] = True
notElemKey x (y : ys) = x /= y && notElemKey x ys

-- | Invariant for tokenized dispatch: all keys are pairwise distinct.
{-@ reflect uniqueKeys @-}
uniqueKeys :: (Eq a) => [a] -> Bool
uniqueKeys [] = True
uniqueKeys (x : xs) = notElemKey x xs && uniqueKeys xs

{-@ reflect allNonEmpty @-}
allNonEmpty :: [[a]] -> Bool
allNonEmpty [] = True
allNonEmpty ([] : _) = False
allNonEmpty ((_ : _) : xs) = allNonEmpty xs

{-@ reflect lookupKey @-}
lookupKey :: (Eq k) => k -> Table k v -> Maybe v
lookupKey _ TEmpty = Nothing
lookupKey k (TCons k' v rest)
    | k == k' = Just v
    | otherwise = lookupKey k rest

{-@ data UniqueSpec a = UniqueSpec { unUniqueSpec :: {xs:[a] | uniqueKeys xs} } @-}
newtype UniqueSpec a = UniqueSpec {unUniqueSpec :: [a]}
    deriving (Eq, Show)

{-@ data PrefixSafeSpec a = PrefixSafeSpec
      { unPrefixSafeSpec :: {xs:[[a]] | allNonEmpty xs && noPrefixShadow xs} }
@-}
newtype PrefixSafeSpec a = PrefixSafeSpec {unPrefixSafeSpec :: [[a]]}
    deriving (Eq, Show)

{-@ mkUniqueSpec :: {xs:[a] | uniqueKeys xs} -> UniqueSpec a @-}
mkUniqueSpec :: [a] -> UniqueSpec a
mkUniqueSpec = UniqueSpec

{-@ mkPrefixSafeSpec :: {xs:[[a]] | allNonEmpty xs && noPrefixShadow xs} -> PrefixSafeSpec a @-}
mkPrefixSafeSpec :: [[a]] -> PrefixSafeSpec a
mkPrefixSafeSpec = PrefixSafeSpec

{-@ prefixReflexive :: xs:[a] -> { isPrefix xs xs } @-}
prefixReflexive :: (Eq a) => [a] -> Proof
prefixReflexive [] = ()
prefixReflexive (_ : xs) = prefixReflexive xs

{-@ noPrefixOfImpliesNotElem :: k:[a] -> ys:{[[a]] | noPrefixOf k ys} -> { notElemKey k ys } @-}
noPrefixOfImpliesNotElem :: (Eq a) => [a] -> [[a]] -> Proof
noPrefixOfImpliesNotElem _ [] = ()
noPrefixOfImpliesNotElem k (_ : ys) =
    prefixReflexive k ? noPrefixOfImpliesNotElem k ys

-- | Prefix safety implies key uniqueness for every list of keys.
{-@ noPrefixImpliesUnique :: xs:{[[a]] | noPrefixShadow xs} -> { uniqueKeys xs } @-}
noPrefixImpliesUnique :: (Eq a) => [[a]] -> Proof
noPrefixImpliesUnique [] = ()
noPrefixImpliesUnique (x : xs) =
    noPrefixOfImpliesNotElem x xs ? noPrefixImpliesUnique xs

-- | Swapping two adjacent entries with distinct keys preserves lookupKey.
{-@ lookupSwap ::
      k:k -> k1:k -> v1:v -> k2:{k | k2 /= k1} -> v2:v -> rest:Table k v
      -> { lookupKey k (TCons k1 v1 (TCons k2 v2 rest)) == lookupKey k (TCons k2 v2 (TCons k1 v1 rest)) }
@-}
lookupSwap :: (Eq k) => k -> k -> v -> k -> v -> Table k v -> Proof
lookupSwap k k1 _ k2 _ _
    | k == k1 = ()
    | k == k2 = ()
    | otherwise = ()

{-@ lookupHeadUnique :: k:k -> v:v -> rest:Table k v -> { lookupKey k (TCons k v rest) == Just v } @-}
lookupHeadUnique :: (Eq k) => k -> v -> Table k v -> Proof
lookupHeadUnique _ _ _ = ()
