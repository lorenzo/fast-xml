-- | The list of active formatting elements.
module Text.HTML.Fast.Internal.Formatting (
    Formatting,
    noFormatting,
    pushMarker,
    clearToMarker,
    add,
    lastWith,
    isListed,
    delete,
    replace,
    insertAfter,
    closedOnes,
    reopened,
) where

import Control.Monad.ST (ST)
import Data.ByteString qualified as B
import Data.List (find, sort)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)

import Text.HTML.Fast.Internal.Tag (Tag)
import Text.HTML.Fast.Internal.Tree
import Text.XML.Fast.Types (Attribute (..))

-- | The elements since the last marker, and those before it.
data Formatting s = Formatting
    { entries :: ![El s]
    -- ^ the last one first
    , counts :: !(M.Map Tag (M.Map Attributes Int))
    -- ^ how many of them are the same, so that a search for what is not there is quick
    , outer :: !(Maybe (Formatting s))
    }

-- | In alphabetical order.
type Attributes = [(B.ByteString, B.ByteString)]

noFormatting :: Formatting s
noFormatting = Formatting [] M.empty Nothing

pushMarker :: Formatting s -> Formatting s
pushMarker f = Formatting [] M.empty (Just f)

clearToMarker :: Formatting s -> Formatting s
clearToMarker = fromMaybe noFormatting . outer

attributesOf :: El s -> Attributes
attributesOf e = sort [(n, v) | Attribute n v <- elAttrs e]

-- | Add an element. Of those that are the same, only the last three stay.
add :: El s -> Formatting s -> Formatting s
add e f = f'{entries = e : entries f', counts = M.insertWith (M.unionWith (+)) (elTag e) (M.singleton as 1) (counts f')}
  where
    as = attributesOf e
    same = [x | x <- entries f, elTag x == elTag e, attributesOf x == as]
    f' = case M.lookup as =<< M.lookup (elTag e) (counts f) of
        Just n | n >= 3, oldest : _ <- drop 2 same -> delete oldest f
        _ -> f

-- | The last element with this tag since the last marker.
lastWith :: Tag -> Formatting s -> Maybe (El s)
lastWith t f
    | t `M.member` counts f = find ((== t) . elTag) (entries f)
    | otherwise = Nothing

-- | Whether it is in the list, before or after the last marker.
isListed :: El s -> Formatting s -> Bool
isListed e f = e `elem` entries f || maybe False (isListed e) (outer f)

delete :: El s -> Formatting s -> Formatting s
delete e = change e (const []) \f -> f{counts = M.update fewer (elTag e) (counts f)}
  where
    fewer sames =
        let sames' = M.update (\n -> if n > 1 then Just (n - 1) else Nothing) (attributesOf e) sames
         in if M.null sames' then Nothing else Just sames'

-- | Put a copy of an element in its place.
replace :: El s -> El s -> Formatting s -> Formatting s
replace old new = change old (const [new]) id

-- | Move the first element to right after the second, as the copy that is the third.
insertAfter :: El s -> El s -> El s -> Formatting s -> Formatting s
insertAfter old mark new = change mark (\x -> [new, x]) id . change old (const []) id

{- | Put these in the place of an element, and do this to the part of the list
that it is in. It looks no further than that element, which is most often
among the last.
-}
change :: El s -> (El s -> [El s]) -> (Formatting s -> Formatting s) -> Formatting s -> Formatting s
change e by andThen f = case go (entries f) of
    Just es -> andThen f{entries = es}
    Nothing -> f{outer = change e by andThen <$> outer f}
  where
    go = \case
        [] -> Nothing
        x : xs
            | x == e -> Just (by x ++ xs)
            | otherwise -> (x :) <$> go xs

-- | The elements after the last one that is still open, or the last marker, in order.
closedOnes :: Formatting s -> ST s [El s]
closedOnes = go [] . entries
  where
    go acc = \case
        e : rest -> do
            o <- isOpen e
            if o then pure acc else go (e : acc) rest
        [] -> pure acc

-- | Put copies of the 'closedOnes' in their place.
reopened :: [El s] -> Formatting s -> Formatting s
reopened new f = f{entries = reverse new ++ drop (length new) (entries f)}
