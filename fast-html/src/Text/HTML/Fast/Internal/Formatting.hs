-- | The list of active formatting elements.
module Text.HTML.Fast.Internal.Formatting (
    Formatting,
    Active (..),
    noFormatting,
    pushMarker,
    clearToMarker,
    add,
    lastWith,
    isListed,
    delete,
    deleteAfter,
    replace,
    insertAfter,
    closedOnes,
    reopened,
) where

import Control.Monad.ST (ST)
import Data.ByteString qualified as B
import Data.IntSet qualified as IS
import Data.List (find, sort)
import Data.List qualified as L
import Data.Map.Strict qualified as M

import Text.HTML.Fast.Internal.Tag (Tag)
import Text.HTML.Fast.Internal.Tree
import Text.XML.Fast.Types (Attribute (..))

-- | The elements since the last marker, and those before it.
data Formatting = Formatting
    { entries :: ![Active]
    -- ^ the last one first
    , counts :: !(M.Map Tag (M.Map Attributes Int))
    -- ^ how many of them are the same, so that a search for what is not there is quick
    , outer :: !(Maybe Formatting)
    , listed :: !IS.IntSet
    -- ^ all elements in the list, also before the marker; out of date in 'outer'
    }

data Active = Active
    { activeEl :: !El
    , activeTag :: !Tag
    , activeAttributes :: !Attributes
    }

-- | In alphabetical order.
type Attributes = [(B.ByteString, B.ByteString)]

noFormatting :: Formatting
noFormatting = Formatting [] M.empty Nothing IS.empty

pushMarker :: Formatting -> Formatting
pushMarker f = Formatting [] M.empty (Just f) (listed f)

clearToMarker :: Formatting -> Formatting
clearToMarker f = case outer f of
    Nothing -> noFormatting
    Just o -> o{listed = unlist (map activeEl (entries f)) (listed f)}

enlist, unlist :: [El] -> IS.IntSet -> IS.IntSet
enlist es s = L.foldl' (\acc (El i) -> IS.insert i acc) s es
unlist es s = L.foldl' (\acc (El i) -> IS.delete i acc) s es

-- | Add an element with these attributes. Of those that are the same, only the last three stay.
add :: El -> Tag -> [Attribute] -> Formatting -> Formatting
add e tag attributes f =
    f'
        { entries = Active e tag as : entries f'
        , counts = M.insertWith (M.unionWith (+)) tag (M.singleton as 1) (counts f')
        , listed = enlist [e] (listed f')
        }
  where
    as = sort [(n, v) | Attribute n v <- attributes]
    same = [activeEl x | x <- entries f, activeTag x == tag, activeAttributes x == as]
    f' = case M.lookup as =<< M.lookup tag (counts f) of
        Just n | n >= 3, oldest : _ <- drop 2 same -> delete oldest f
        _ -> f

-- | The last element with this tag since the last marker.
lastWith :: Tag -> Formatting -> Maybe El
lastWith t f
    | t `M.member` counts f = activeEl <$> find ((== t) . activeTag) (entries f)
    | otherwise = Nothing

-- | Whether it is in the list, before or after the last marker.
isListed :: El -> Formatting -> Bool
isListed (El i) f = i `IS.member` listed f

delete :: El -> Formatting -> Formatting
delete e = relist [e] [] . change e (const []) \x f -> f{counts = M.update (fewer x) (activeTag x) (counts f)}
  where
    fewer x sames =
        let sames' = M.update (\n -> if n > 1 then Just (n - 1) else Nothing) (activeAttributes x) sames
         in if M.null sames' then Nothing else Just sames'

-- | Delete the last ones, as long as they were made after this element.
deleteAfter :: El -> Formatting -> Formatting
deleteAfter (El i) f = L.foldl' (flip delete) f (takeWhile (\(El j) -> j > i) (map activeEl (entries f)))

-- | Put a copy of an element, which is in the list, in its place.
replace :: El -> El -> Formatting -> Formatting
replace old new = relist [old] [new] . change old (\x -> [x{activeEl = new}]) (const id)

relist :: [El] -> [El] -> Formatting -> Formatting
relist old new f = f{listed = enlist new (unlist old (listed f))}

-- | Move the first element to right after the second, as the copy that is the third.
insertAfter :: El -> El -> El -> Formatting -> Formatting
insertAfter old mark new f = case findActive old f of
    Nothing -> f
    Just x -> relist [old] [new] (change mark (\m -> [x{activeEl = new}, m]) (const id) (change old (const []) (const id) f))

findActive :: El -> Formatting -> Maybe Active
findActive e f = case find ((== e) . activeEl) (entries f) of
    Nothing -> findActive e =<< outer f
    x -> x

{- | Put these in the place of an element, and do this to the part of the list
that it is in. It looks no further than that element, which is most often
among the last.
-}
change :: El -> (Active -> [Active]) -> (Active -> Formatting -> Formatting) -> Formatting -> Formatting
change e by andThen f = case go (entries f) of
    Just (x, es) -> andThen x f{entries = es}
    Nothing -> f{outer = change e by andThen <$> outer f}
  where
    go = \case
        [] -> Nothing
        x : xs
            | activeEl x == e -> Just (x, by x ++ xs)
            | otherwise -> fmap (x :) <$> go xs

-- | The elements after the last one that is still open, or the last marker, in order.
closedOnes :: Tree s -> Formatting -> ST s [El]
closedOnes t = go [] . entries
  where
    go acc = \case
        x : rest -> do
            n <- position t (activeEl x)
            if n >= 0 then pure acc else go (activeEl x : acc) rest
        [] -> pure acc

-- | Put copies of the 'closedOnes' in their place.
reopened :: [El] -> Formatting -> Formatting
reopened new f = relist (map activeEl closed) new f{entries = zipWith (\x e -> x{activeEl = e}) closed (reverse new) ++ open}
  where
    (closed, open) = splitAt (length new) (entries f)
