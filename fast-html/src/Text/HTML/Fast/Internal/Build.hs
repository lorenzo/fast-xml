{-# LANGUAGE MultiWayIf #-}

{- | The state of the tree builder, and the steps that its rules are made of.
All of this is for "Text.HTML.Fast.Internal.TreeBuilder".
-}
module Text.HTML.Fast.Internal.Build where

import Control.Monad (unless, when)
import Control.Monad.ST (ST)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT (..), asks)
import Data.ByteString qualified as B
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Primitive.MutVar
import Data.Primitive.PrimArray

import Text.HTML.Fast.Internal.Chars (lowerCase)
import Text.HTML.Fast.Foreign
import Text.HTML.Fast.Internal.Formatting (Formatting)
import Text.HTML.Fast.Internal.Lexer
import Text.HTML.Fast.Internal.Options (ParseOptions (..))
import Text.HTML.Fast.Internal.Stack hiding (pop, push)
import Text.HTML.Fast.Internal.Stack qualified as Stack
import Text.HTML.Fast.Internal.Tag
import Text.HTML.Fast.Internal.Tree
import Text.HTML.Fast.Tokenizer (modeAfter)
import Text.XML.Fast.Types (Attribute (..), Doctype, Misc)

--------------------------------------------------------------------------------
-- State

type Build s = ReaderT (Env s) (ST s)

data Env s = Env
    { options :: !ParseOptions
    , htmlMarkup :: !Mode
    -- ^ how to read the content of HTML elements
    , tree :: !(Tree s)
    , stack :: !(Stack s)
    , rootElement :: !El
    , context :: !El
    -- ^ the element that a fragment is the content of, or 'none'
    , fields :: !(MutablePrimArray s Int)
    -- ^ by 'Field'
    , templateModes :: !(MutVar s [InsertionMode])
    , formatting :: !(MutVar s Formatting)
    , textOnly :: !(MutVar s (Maybe Mode))
    -- ^ how to read the input, in an element that has only text
    , outside :: !(MutVar s Outside)
    , implied :: !(MutVar s [El])
    -- ^ for 'optOmitImplied': the elements to leave out, except for the body
    }

scripting :: Env s -> Bool
scripting = optScripting . options

-- | A variable that is a number.
newtype Field a = Field Int

class Number a where
    toNumber :: a -> Int
    fromNumber :: Int -> a

instance Number Int where
    toNumber = id
    fromNumber = id

instance Number Bool where
    toNumber b = if b then 1 else 0
    fromNumber = (/= 0)

instance Number El where
    toNumber (El i) = i
    fromNumber = El

instance Number InsertionMode where
    toNumber = fromEnum
    fromNumber = toEnum

insertionMode, originalMode :: Field InsertionMode
insertionMode = Field 0
-- | The one to return to after 'InText'.
originalMode = Field 1

bodyElement, headElement, formElement :: Field El
bodyElement = Field 2
headElement = Field 3
formElement = Field 4

framesetOk, fosterParenting, quirks, skipNewline, bodyImplied :: Field Bool
framesetOk = Field 5
fosterParenting = Field 6
quirks = Field 7
-- | Whether to ignore a line end if that comes next.
skipNewline = Field 8
-- | Whether the page has no tag for the body, so far.
bodyImplied = Field 9

-- | How many elements and attributes were copied, for 'optMaxCopied'.
copied :: Field Int
copied = Field 10

-- | What is in the document next to the root element.
data Outside = Outside
    { beforeDoctype :: [Misc]
    , theDoctype :: Maybe Doctype
    , beforeRoot :: [Misc]
    , afterRoot :: [Misc]
    -- ^ each of these with the last one first
    }

data InsertionMode
    = Initial
    | BeforeHtml
    | BeforeHead
    | InHead
    | InHeadNoscript
    | AfterHead
    | InBody
    | InText
    | InTable
    | InCaption
    | InColumnGroup
    | InTableBody
    | InRow
    | InCell
    | InTemplate
    | AfterBody
    | InFrameset
    | AfterFrameset
    | AfterAfterBody
    | AfterAfterFrameset
    deriving (Enum)

-- | A token as the rules want it.
data Input
    = Start !StartTag
    | -- | The name is 'noAtom' if no element has it.
      End !Tag !Atom
    | -- | all of the text up to the next token of another kind
      Chars !B.ByteString
    | -- | a comment or processing instruction, which the rules treat alike
      Note !Misc
    | DoctypeInput !DoctypeToken
    | EndOfFile

data StartTag = StartTag
    { tag :: !Tag
    , element :: !El
    -- ^ made already, as its attributes go there, but not part of the tree
    , selfClosing :: !Bool
    }

get :: (Number a) => Field a -> Build s a
get (Field i) = asks fields >>= \arr -> lift (fromNumber <$> readPrimArray arr i)
{-# INLINE get #-}

put :: (Number a) => Field a -> a -> Build s ()
put (Field i) x = asks fields >>= \arr -> lift (writePrimArray arr i (toNumber x))
{-# INLINE put #-}

getRef :: (Env s -> MutVar s a) -> Build s a
getRef ref = asks ref >>= lift . readMutVar
{-# INLINE getRef #-}

modify :: (Env s -> MutVar s a) -> (a -> a) -> Build s ()
modify ref f = asks ref >>= \r -> lift (modifyMutVar' r f)
{-# INLINE modify #-}

setRef :: (Env s -> MutVar s a) -> a -> Build s ()
setRef ref !x = asks ref >>= \r -> lift (writeMutVar r x)
{-# INLINE setRef #-}

inTree :: (Tree s -> ST s a) -> Build s a
inTree f = asks tree >>= lift . f
{-# INLINE inTree #-}

onStack :: (Stack s -> ST s a) -> Build s a
onStack f = asks stack >>= lift . f
{-# INLINE onStack #-}

onBoth :: (Tree s -> Stack s -> ST s a) -> Build s a
onBoth f = asks tree >>= \t -> onStack (f t)
{-# INLINE onBoth #-}

switchTo :: InsertionMode -> Build s ()
switchTo = put insertionMode

-- | If there is such an element.
with :: El -> (El -> Build s ()) -> Build s ()
with e act = unless (e == none) (act e)

whenM, unlessM :: Build s Bool -> Build s () -> Build s ()
whenM cond act = cond >>= \yes -> when yes act
unlessM cond act = cond >>= \yes -> unless yes act
{-# INLINE whenM #-}
{-# INLINE unlessM #-}

--------------------------------------------------------------------------------
-- The stack of open elements

tagAt :: El -> Build s Tag
tagAt e = inTree (`elTag` e)

namespaceOf :: El -> Build s Namespace
namespaceOf e = inTree (`elNamespace` e)

current :: Build s El
current = onStack \st -> do
    n <- height st
    openEl <$> openAt st (n - 1)

currentTag :: Build s Tag
currentTag = tagAt =<< current

-- | For a fragment, its context in place of the root.
adjustedCurrent :: Build s El
adjustedCurrent = do
    ctx <- asks context
    n <- onStack height
    if n == 1 && ctx /= none then pure ctx else current

-- | Open an HTML element.
pushEl :: El -> Build s ()
pushEl e = do
    name <- inTree (`elName` e)
    pushOpen (Open e (htmlKey name))

pushOpen :: Open -> Build s ()
pushOpen o = onBoth \t st -> Stack.push t st o

-- | Pop the current element, but never the root.
pop :: Build s ()
pop = do
    n <- onStack height
    unless (n == 1) (onBoth Stack.pop)

removeEl :: El -> Build s ()
removeEl e = onBoth \t st -> remove t st e

isOpen :: El -> Build s Bool
isOpen e = (>= 0) <$> inTree (`position` e)

-- | Pop all elements from this position on, but never the root.
popFrom :: Int -> Build s ()
popFrom n = onBoth \t st -> unwind t st (max 1 n)

-- | Pop elements while the current one is none of these.
popTo :: [Tag] -> Build s ()
popTo ts = popFrom . (+ 1) =<< onStack (`lastOpenOf` ts)
{-# INLINE popTo #-}

-- | Pop elements up to and including one of these.
popThrough :: [Tag] -> Build s ()
popThrough ts = popFrom =<< onStack (`lastOpenOf` ts)
{-# INLINE popThrough #-}

isInScope :: Tag -> Build s Bool
isInScope t = isAnyInScope [t]
{-# INLINE isInScope #-}

isAnyInScope :: [Tag] -> Build s Bool
isAnyInScope ts = onStack \st -> (>=) <$> lastOpenOf st ts <*> bound st Scope
{-# INLINE isAnyInScope #-}

-- | Whether the last of the first elements comes after each of the second, if that is an open one.
isAfter :: [Tag] -> [Tag] -> Build s Bool
isAfter ts bounds = onStack \st -> do
    n <- lastOpenOf st ts
    m <- lastOpenOf st bounds
    pure (n >= 0 && n >= m)
{-# INLINE isAfter #-}

isInListItemScope :: Tag -> Build s Bool
isInListItemScope t = (&&) <$> isInScope t <*> isAfter [t] [Ol, Ul]
{-# INLINE isInListItemScope #-}

isInTableScope :: Tag -> Build s Bool
isInTableScope t = isAnyInTableScope [t]
{-# INLINE isInTableScope #-}

isAnyInTableScope :: [Tag] -> Build s Bool
isAnyInTableScope ts = isAfter ts [Html, Table, Template]
{-# INLINE isAnyInTableScope #-}

isPInButtonScope :: Build s Bool
isPInButtonScope = (&&) <$> isInScope P <*> isAfter [P] [Button]

isTemplateOpen :: Build s Bool
isTemplateOpen = (>= 0) <$> onStack (`lastOpenOf` [Template])

-- | Where the form element pointer is not used.
inTemplateContents :: Build s Bool
inTemplateContents = do
    open <- isTemplateOpen
    ctx <- contextTag
    pure (open || ctx == Just Template)

contextTag :: Build s (Maybe Tag)
contextTag = do
    ctx <- asks context
    if ctx == none then pure Nothing else Just <$> tagAt ctx

isFragment :: Build s Bool
isFragment = asks ((/= none) . context)

closeP :: Build s ()
closeP = whenM isPInButtonScope do
    generateImpliedEndTags (except P)
    popThrough [P]

-- | Given the elements whose end tags can be left out.
generateImpliedEndTags :: TagSet -> Build s ()
generateImpliedEndTags ts = do
    t <- currentTag
    when (t `member` ts) (pop >> generateImpliedEndTags ts)

endImplied, endImpliedThoroughly :: TagSet
endImplied = tags impliedTags
endImpliedThoroughly = tags (impliedTags ++ [Caption, Colgroup, Tbody, Td, Tfoot, Th, Thead, Tr])

except :: Tag -> TagSet
except t = without t endImplied

impliedTags :: [Tag]
impliedTags = [Dd, Dt, Li, Optgroup, Option, P, Rb, Rp, Rt, Rtc]

{- | By the last open element that this depends on, or else by the root, for
which the context of a fragment stands in.
-}
resetInsertionMode :: Build s ()
resetInsertionMode = do
    hasHead <- (/= none) <$> get headElement
    templates <- getRef templateModes
    last' <- onStack (`lastOpenOf` [Td, Th, Tr, Tbody, Thead, Tfoot, Caption, Colgroup, Table, Template, Head, Body, Frameset])
    let isLast = last' < 1
    t <-
        if isLast
            then fromMaybe Html <$> contextTag
            else tagAt . openEl =<< onStack (`openAt` last')
    switchTo case t of
        Td | not isLast -> InCell
        Th | not isLast -> InCell
        Tr -> InRow
        Tbody -> InTableBody
        Thead -> InTableBody
        Tfoot -> InTableBody
        Caption -> InCaption
        Colgroup -> InColumnGroup
        Table -> InTable
        Template | mode : _ <- templates -> mode
        Head | not isLast -> InHead
        Frameset -> InFrameset
        Html -> if hasHead then AfterHead else BeforeHead
        _ -> InBody

--------------------------------------------------------------------------------
-- Creating and inserting nodes

-- | A start tag that is not in the input.
bare :: Tag -> Build s StartTag
bare t = do
    e <- inTree (`newElement` atomOf t)
    pure (StartTag t e False)

-- | The same, for an element that the page need not have a tag for.
impliedTag :: Tag -> Build s StartTag
impliedTag t = do
    s <- bare t
    omit <- asks (optOmitImplied . options)
    when omit (modify implied (element s :))
    pure s

-- | The appropriate place for inserting a node.
insertionPlace :: Build s Place
insertionPlace = insertionPlaceIn =<< current

-- | The same, as if this is the current element.
insertionPlaceIn :: El -> Build s Place
insertionPlaceIn e = do
    foster <- get fosterParenting
    t <- if foster then tagAt e else pure Ordinary
    if t `elem` [Table, Tbody, Tfoot, Thead, Tr]
        then do
            template <- onStack (`lastOpenOf` [Template])
            table <- onStack (`lastOpenOf` [Table])
            let inside n = (`Place` none) . openEl <$> onStack (`openAt` n)
            if
                | template > table -> inside template
                | table < 0 -> inside 0
                | otherwise -> do
                    x <- openEl <$> onStack (`openAt` table)
                    p <- inTree (`parentOf` x)
                    -- there is always the root above a table
                    if p == none then inside (table - 1) else pure (Place p x)
        else pure (Place e none)

insertHtml :: StartTag -> Build s El
insertHtml s = element s <$ insertElement (element s)

insertHtml_ :: StartTag -> Build s ()
insertHtml_ = insertElement . element

insertElement :: El -> Build s ()
insertElement e = insertVoid e >> pushEl e

-- | Insert an element that nothing can be in.
insertVoid :: El -> Build s ()
insertVoid e = do
    p <- insertionPlace
    inTree \t -> place t p e

insertText :: B.ByteString -> Build s ()
insertText x = unless (B.null x) do
    p <- insertionPlace
    inTree \t -> placeText t p x

insertNote :: Misc -> Build s ()
insertNote m = do
    p <- insertionPlace
    inTree \t -> placeNote t p m

insertForeign :: Namespace -> StartTag -> Build s ()
insertForeign ns s = do
    let e = element s
    a <- inTree \t -> do
        a <- elName t e
        n <- atomName t a
        renameAttributes t e (foreignAttribute ns)
        as <- if ns == MathML && n == "annotation-xml" then attributesOf t e else pure []
        let n' = foreignName ns n
        setKind t e ns (foreignTag ns n' as) =<< if n' == n then pure a else atomFor t (Raw False n')
        pure a
    insertVoid e
    unless (selfClosing s) (pushOpen (Open e (foreignKey a)))

foreignTag :: Namespace -> B.ByteString -> [Attribute] -> Tag
foreignTag ns n as = case ns of
    SVG | n `elem` ["foreignObject", "desc", "title"] -> HtmlPoint
    MathML
        | n `elem` ["mi", "mo", "mn", "ms", "mtext"] -> MathTextPoint
        | n == "annotation-xml" -> if holdsHtml then HtmlPoint else AnnotationXml
    _ -> Foreign
  where
    holdsHtml = fmap lowerCase (valueOf "encoding" as) `elem` [Just "text/html", Just "application/xhtml+xml"]

-- | How to read what is in this HTML element, if that is only text.
textMode :: Bool -> Tag -> Maybe Mode
textMode scripts t
    | t == Noscript = if scripts then Just (RawText (Just (tagName t))) else Nothing
    | otherwise = case modeAfter (tagName t) of
        Markup -> Nothing
        m -> Just m

-- | For elements that contain only text.
insertTextOnly :: StartTag -> Build s ()
insertTextOnly s = do
    insertHtml_ s
    scripts <- asks scripting
    setRef textOnly (textMode scripts (tag s))
    put originalMode =<< get insertionMode
    switchTo InText

attributes :: StartTag -> Build s [Attribute]
attributes s = inTree (`attributesOf` element s)

valueOf :: B.ByteString -> [Attribute] -> Maybe B.ByteString
valueOf n as = attrValue <$> find ((== n) . attrName) as

-- | Add the attributes of a tag to an element that is there already.
addTo :: El -> StartTag -> Build s ()
addTo e s = attributes s >>= \as -> inTree \t -> addLater t as e >> startsWith t e (element s)

-- | The same element again, without what is in it.
copyOf :: El -> Build s El
copyOf e = do
    size <- (+ 1) <$> inTree (`countOf` e)
    put copied . (+ size) =<< get copied
    inTree (`copyElement` e)

mayCopy :: Build s Bool
mayCopy = asks (optMaxCopied . options) >>= maybe (pure True) \limit -> (< limit) <$> get copied

notFramesetOk :: Build s ()
notFramesetOk = put framesetOk False
