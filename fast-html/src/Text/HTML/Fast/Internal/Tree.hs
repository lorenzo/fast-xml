{- | The tree while it is being built. It is mutable, since HTML has rules
that move elements that are in the tree already.
-}
module Text.HTML.Fast.Internal.Tree (
    -- * Elements
    El (..),
    newEl,
    Kid (..),
    Place (..),
    place,
    placeEl,
    detach,
    moveKids,
    parentOf,
    addAttributes,
    isOpen,
    setOpen,
    freeze,
    freezeKids,

    -- * The stack of open elements
    Stack (..),
    rooted,
    push,
    pushAll,
    openEls,
    remove,
    hasInScope,
    special,
) where

import Control.Monad.ST (ST)
import Data.ByteString qualified as B
import Data.Foldable (for_)
import Data.List qualified as L
import Data.Maybe (fromMaybe)
import Data.STRef
import Data.Set qualified as S

import Text.HTML.Fast.Internal.Chars (lowerCase)
import Text.HTML.Fast.Internal.Foreign (Namespace (..))
import Text.HTML.Fast.Internal.Tag
import Text.XML.Fast.Types (Attribute (..), Element (..), Node (..))

data El s = El
    { elTag :: !Tag
    , elNamespace :: !Namespace
    , elName :: !B.ByteString
    , elAttrs :: ![Attribute]
    -- ^ those of its start tag
    , elState :: !(STRef s (State s))
    }

instance Eq (El s) where
    a == b = elState a == elState b

data State s = State
    { parent :: !(Maybe (El s))
    , open :: !Bool
    -- ^ whether it is on the stack; only kept for elements that formatting needs it for
    , added :: !(Maybe Added)
    -- ^ attributes from later tags for the same element
    , kids :: ![Kid s]
    -- ^ the last one first
    }

data Added = Added
    { addedAttrs :: ![Attribute]
    -- ^ the last one first
    , allNames :: !(S.Set B.ByteString)
    -- ^ of these, and of those of the start tag
    }

data Kid s
    = KidEl !(El s)
    | -- | pieces of text, the last one first
      KidText ![B.ByteString]
    | -- | anything that will not change any more
      KidNode !Node

newEl :: Tag -> Namespace -> B.ByteString -> [Attribute] -> ST s (El s)
newEl t ns n as = El t ns n as <$> newSTRef (State Nothing False Nothing [])

-- | In an element: after all that is in it, or before one of its children.
data Place s = Place !(El s) !(Maybe (El s))

place :: Place s -> Kid s -> ST s ()
place (Place p before) k = modifySTRef' (elState p) \st ->
    st{kids = maybe (add k) (`addBefore` k) before (kids st)}
  where
    add (KidText new) (KidText old : ks) = KidText (new ++ old) : ks
    add x ks = x : ks
    -- what comes after it is little, if anything
    addBefore e x ks = case break (isEl e) ks of
        (after, found : ks') -> after ++ found : add x ks'
        (_, []) -> add x ks

isEl :: El s -> Kid s -> Bool
isEl e = \case
    KidEl x -> x == e
    _ -> False

-- | Put an element that has no parent somewhere.
placeEl :: Place s -> El s -> ST s ()
placeEl p@(Place e _) x = do
    modifySTRef' (elState x) \st -> st{parent = Just e}
    place p (KidEl x)

-- | Take an element out of its parent.
detach :: El s -> ST s ()
detach e = do
    p <- parentOf e
    for_ p \p -> modifySTRef' (elState p) \st ->
        let (after, rest) = break (isEl e) (kids st) in st{kids = after ++ drop 1 rest}
    modifySTRef' (elState e) \st -> st{parent = Nothing}

-- | Move all that is in the first element to the second, which is empty.
moveKids :: El s -> El s -> ST s ()
moveKids from to = do
    ks <- kids <$> readSTRef (elState from)
    modifySTRef' (elState from) \st -> st{kids = []}
    modifySTRef' (elState to) \st -> st{kids = ks}
    for_ ks \case
        KidEl k -> modifySTRef' (elState k) \st -> st{parent = Just to}
        _ -> pure ()

parentOf :: El s -> ST s (Maybe (El s))
parentOf e = parent <$> readSTRef (elState e)

-- | Add the attributes that it does not have.
addAttributes :: [Attribute] -> El s -> ST s ()
addAttributes as e = modifySTRef' (elState e) \st ->
    st{added = Just (L.foldl' addNew (fromMaybe (Added [] (S.fromList (map attrName (elAttrs e)))) (added st)) as)}
  where
    addNew x a
        | attrName a `S.member` allNames x = x
        | otherwise = Added (a : addedAttrs x) (S.insert (attrName a) (allNames x))

isOpen :: El s -> ST s Bool
isOpen e = open <$> readSTRef (elState e)

setOpen :: Bool -> El s -> ST s ()
setOpen o e = modifySTRef' (elState e) \st -> st{open = o}

-- | The element as it is now, and all that is in it.
freeze :: El s -> ST s Element
freeze e = do
    later <- added <$> readSTRef (elState e)
    Element (elName e) (maybe id (\a as -> as ++ reverse (addedAttrs a)) later (elAttrs e)) <$> freezeKids e

freezeKids :: El s -> ST s [Node]
freezeKids e = go [] . kids =<< readSTRef (elState e)
  where
    go done = \case
        [] -> pure done
        -- what was between them can have moved elsewhere
        KidText a : KidText b : ks -> go done (KidText (a ++ b) : ks)
        KidText [t] : ks -> go (NodeText t : done) ks
        KidText ts : ks -> go (NodeText (B.concat (reverse ts)) : done) ks
        KidNode n : ks -> go (n : done) ks
        KidEl k : ks -> do
            x <- freeze k
            go (NodeElement x : done) ks

{- | The open elements, the current one on top, and the root at the bottom.
With each comes what answers the most common questions, so that they take no
walk down a deep stack.
-}
data Stack s = Stack
    { top :: !(El s)
    , under :: !(Maybe (Stack s))
    , inScope :: !TagSet
    -- ^ the elements "in scope", in the words of the standard
    , pInButtonScope :: !Bool
    , anyOpen :: !TagSet
    -- ^ all of them
    , closable :: !(S.Set B.ByteString)
    {- ^ the HTML elements that an end tag with no rule of its own can close:
    those up to and including the last 'special' one
    -}
    , closableForeign :: !(S.Set B.ByteString)
    -- ^ the names, in lower case, of the SVG and MathML elements since the last HTML element
    }

push :: El s -> Stack s -> Stack s
push e st =
    Stack
        { top = e
        , under = Just st
        , inScope = insert t (if bounds then noTags else inScope st)
        , pInButtonScope = t == P || t /= Button && not bounds && pInButtonScope st
        , anyOpen = insert t (anyOpen st)
        , closable = (if html then S.insert (elName e) else id) (if t `member` special then S.empty else closable st)
        , closableForeign = if html then S.empty else S.insert (lowerCase (elName e)) (closableForeign st)
        }
  where
    t = elTag e
    html = elNamespace e == HTML
    bounds = t `member` scopeBounds

-- | With only the root.
rooted :: El s -> Stack s
rooted e = Stack e Nothing (tags [elTag e]) False (tags [elTag e]) (S.singleton (elName e)) S.empty

-- | The elements that nothing outside of is in scope.
scopeBounds :: TagSet
scopeBounds =
    tags [Applet, Caption, Html, Table, Td, Th, Marquee, Object, Select, Template, HtmlPoint, MathTextPoint, AnnotationXml]

-- | The elements that an end tag for something outside of them does not close.
special :: TagSet
special =
    tags
        [ Address, Applet, Area, Article, Aside, Base, Basefont, Bgsound, Blockquote, Body, Br, Button, Caption, Center
        , Col, Colgroup, Dd, Details, Dir, Div, Dl, Dt, Embed, Fieldset, Figcaption, Figure, Footer, Form, Frame
        , Frameset, H1, H2, H3, H4, H5, H6, Head, Header, Hgroup, Hr, Html, Iframe, Img, Input, Keygen, Li, Link
        , Listing, Main, Marquee, Menu, Meta, Nav, Noembed, Noframes, Noscript, Object, Ol, P, Param, Plaintext, Pre
        , Script, Search, Section, Select, Source, Style, Summary, Table, Tbody, Td, Template, Textarea, Tfoot, Th
        , Thead, Title, Tr, Track, Ul, Wbr, Xmp
        , MathTextPoint, HtmlPoint, AnnotationXml
        ]

-- | From the current one on.
openEls :: Stack s -> [El s]
openEls st = top st : maybe [] openEls (under st)

-- | Push these elements, which are in the order of 'openEls'.
pushAll :: [El s] -> Stack s -> Stack s
pushAll es st = L.foldl' (flip push) st (reverse es)

-- | Without this element, which is not the root.
remove :: El s -> Stack s -> Stack s
remove e st = go [] st
  where
    go above s = case under s of
        Nothing -> st
        Just rest
            | top s == e -> pushAll (reverse above) rest
            | otherwise -> go (top s : above) rest

-- | Whether this very element is in scope.
hasInScope :: El s -> Stack s -> Bool
hasInScope e st
    | not (elTag e `member` inScope st) = False
    | top st == e = True
    | elTag (top st) `member` scopeBounds = False
    | otherwise = maybe False (hasInScope e) (under st)
