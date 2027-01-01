{-# LANGUAGE MultiWayIf #-}

{- | The tree construction stage of the HTML standard. The names and the order
of the rules are those of the standard, so that the two can be compared:
<https://html.spec.whatwg.org/multipage/parsing.html#tree-construction>.

What it says about parse errors, scripts and custom elements is left out.
-}
module Text.HTML.Fast.Internal.TreeBuilder (
    Built (..),
    buildDocument,
    buildFragment,
) where

import Control.Monad (unless, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT (..), asks)
import Data.ByteString qualified as B
import Data.Foldable (for_)
import Data.List (find)
import Data.Maybe (fromMaybe)
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import FlatParse.Stateful (ParserST, liftST, runParserST)

import Text.HTML.Fast.Internal.Chars (isSpace, lowerCase, replaceNul)
import Text.HTML.Fast.Internal.Foreign
import Text.HTML.Fast.Internal.Formatting
import Text.HTML.Fast.Internal.Lexer
import Text.HTML.Fast.Internal.Options (Context (..))
import Text.HTML.Fast.Internal.Quirks (isQuirky)
import Text.HTML.Fast.Internal.Stack hiding (pop, push)
import Text.HTML.Fast.Internal.Stack qualified as Stack
import Text.HTML.Fast.Internal.Tag
import Text.HTML.Fast.Internal.Tree
import Text.HTML.Fast.Tokenizer (modeAfter)
import Text.XML.Fast.Types (Attribute (..), Doctype (Doctype), ExternalID (..), Instruction (..), Misc (..), Prolog (..))

--------------------------------------------------------------------------------
-- State

type Build s = ReaderT (Env s) (ST s)

data Env s = Env
    { scripting :: !Bool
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
    }

-- | A variable that is a number.
newtype Field a = Field Int

class Number a where
    toNumber :: a -> Int
    fromNumber :: Int -> a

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

framesetOk, fosterParenting, quirks, skipNewline :: Field Bool
framesetOk = Field 5
fosterParenting = Field 6
quirks = Field 7
-- | Whether to ignore a line end if that comes next.
skipNewline = Field 8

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

switchTo :: InsertionMode -> Build s ()
switchTo = put insertionMode

-- | If there is such an element.
with :: El -> (El -> Build s ()) -> Build s ()
with e act = unless (e == none) (act e)

--------------------------------------------------------------------------------
-- Running it

-- | How to take the result out of the tree: its root, and what is before and after that.
newtype Built a = Built (forall s. Tree s -> El -> Prolog -> [Misc] -> ST s a)

-- | The input is that of 'Text.HTML.Fast.Tokenizer.preprocess'.
buildDocument :: Built a -> Bool -> B.ByteString -> a
buildDocument (Built result) scripts s = runST do
    t <- newTree s
    env <- newEnv scripts t none
    parseWith env s
    o <- readMutVar (outside env)
    let prolog = Prolog Nothing (reverse (beforeDoctype o)) (theDoctype o) (reverse (beforeRoot o))
    result t (rootElement env) prolog (reverse (afterRoot o))

-- | The content of this element. It comes in an @html@ element.
buildFragment :: Built a -> Bool -> Context -> B.ByteString -> a
buildFragment (Built result) scripts ctxName s = runST do
    t <- newTree s
    a <- atomFor t (Raw False n)
    ctx <- newElement t a
    let kind = if ns == HTML then tagOf a else foreignTag ns n []
    setKind t ctx ns kind a
    env <- newEnv scripts t ctx
    flip runReaderT env do
        when (kind == Template) (setRef templateModes [InTemplate])
        when (kind == Form) (put formElement ctx)
        when (ns == HTML) (setRef textOnly (withoutEnd <$> textMode scripts kind))
        resetInsertionMode
    parseWith env s
    result t (rootElement env) (Prolog Nothing [] Nothing []) []
  where
    (ns, n) = case ctxName of
        InHtml x -> (HTML, lowerCase x)
        InSvg x -> (SVG, x)
        InMathML x -> (MathML, x)
    withoutEnd = \case
        EscapableText _ -> EscapableText Nothing
        RawText _ -> RawText Nothing
        ScriptText _ -> ScriptText Nothing
        m -> m

newEnv :: Bool -> Tree s -> El -> ST s (Env s)
newEnv scripts t ctx = do
    root <- newElement t =<< atomFor t (Raw False (tagName Html))
    st <- newStack
    Stack.push t st (Open root (htmlKey (atomOf Html)))
    fs <- newPrimArray 9
    setPrimArray fs 0 9 0
    env <- Env scripts t st root ctx fs <$> newMutVar [] <*> newMutVar noFormatting <*> newMutVar Nothing <*> newMutVar (Outside [] Nothing [] [])
    flip runReaderT env do
        switchTo Initial
        for_ [bodyElement, headElement, formElement] (`put` none)
        put framesetOk True
    pure env

-- | Read all of the input. The parser and the rules run in turns, a token at a time.
parseWith :: Env s -> B.ByteString -> ST s ()
parseWith env s = () <$ runParserST (run env) () 0 s

run :: Env s -> ParserST s () () ()
run env = go
  where
    t = tree env
    go = do
        mode <- liftST (runReaderT inputMode env)
        lexeme mode >>= \case
            StartOf n -> do
                e <- liftST (newElement t =<< atomFor t n)
                attributesWith (\_ a v -> let !a' = rawName a; !v' = rawValue v in liftST (addAttribute t e a' v')) () >>= \case
                    Unfinished -> finish
                    Attributes _ closing -> do
                        liftST (dropRepeats t e)
                        kind <- liftST (elTag t e)
                        next (Start (StartTag kind e closing))
            EndOf n ->
                attributesWith (\_ _ _ -> pure ()) () >>= \case
                    Unfinished -> finish
                    Attributes _ _ -> do
                        a <- liftST (existingAtom t n)
                        next (End (tagOf a) a)
            Characters x -> do
                skip <- liftST (runReaderT (get skipNewline) env)
                case if skip then B.stripPrefix "\n" x else Nothing of
                    Just x'
                        | B.null x' -> liftST (runReaderT (put skipNewline False) env) >> go
                        | otherwise -> next (Chars x')
                    Nothing -> next (Chars x)
            CommentOf x -> next (Note (MiscComment x))
            InstructionOf target x -> next (Note (MiscInstruction (Instruction target x)))
            DoctypeOf d -> next (DoctypeInput d)
            InputEnd -> finish
    next input = liftST (runReaderT (put skipNewline False >> dispatch input) env) >> go
    finish = liftST (runReaderT (dispatch EndOfFile) env)

inputMode :: Build s Mode
inputMode =
    getRef textOnly >>= \case
        Just mode -> pure mode
        Nothing -> do
            ns <- namespaceOf =<< adjustedCurrent
            pure (if ns == HTML then Markup else ForeignMarkup)

-- | How to read what is in this HTML element, if that is only text.
textMode :: Bool -> Tag -> Maybe Mode
textMode scripts t
    | t == Noscript = if scripts then Just (RawText (Just (tagName t))) else Nothing
    | otherwise = case modeAfter (tagName t) of
        Markup -> Nothing
        m -> Just m

-- | The tree construction dispatcher.
dispatch :: Input -> Build s ()
dispatch input = do
    e <- adjustedCurrent
    ns <- namespaceOf e
    if ns == HTML
        then process input
        else do
            here <- tagAt e
            html <- htmlRulesIn here
            if html then process input else inForeign input
  where
    htmlRulesIn here = case input of
        EndOfFile -> pure True
        Start s -> case here of
            HtmlPoint -> pure True
            MathTextPoint -> (`notElem` mathOnly) <$> inTree (`elName` element s)
            AnnotationXml -> pure (tag s == Svg)
            _ -> pure False
        Chars _ -> pure (here `elem` [HtmlPoint, MathTextPoint])
        _ -> pure False

-- | The elements of MathML that can be in the text of MathML.
mathOnly :: [Atom]
mathOnly = [knownAtom "mglyph", knownAtom "malignmark"]
{-# NOINLINE mathOnly #-}

-- | By the rules of the current insertion mode.
process :: Input -> Build s ()
process input = do
    mode <- get insertionMode
    rules mode input

rules :: InsertionMode -> Input -> Build s ()
rules = \case
    Initial -> initial
    BeforeHtml -> beforeHtml
    BeforeHead -> beforeHead
    InHead -> inHead
    InHeadNoscript -> inHeadNoscript
    AfterHead -> afterHead
    InBody -> inBody
    InText -> inText
    InTable -> inTable
    InCaption -> inCaption
    InColumnGroup -> inColumnGroup
    InTableBody -> inTableBody
    InRow -> inRow
    InCell -> inCell
    InTemplate -> inTemplate
    AfterBody -> afterBody
    InFrameset -> inFrameset
    AfterFrameset -> afterFrameset
    AfterAfterBody -> afterAfterBody
    AfterAfterFrameset -> afterAfterFrameset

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
pushEl :: Tag -> El -> Build s ()
pushEl t e = do
    a <- if t == Ordinary then inTree (`elName` e) else pure (atomOf t)
    pushOpen (Open e (htmlKey a))

pushOpen :: Open -> Build s ()
pushOpen o = asks tree >>= \t -> onStack \st -> Stack.push t st o

-- | Pop the current element, but never the root.
pop :: Build s ()
pop = do
    n <- onStack height
    unless (n == 1) (asks tree >>= \t -> onStack (Stack.pop t))

removeEl :: El -> Build s ()
removeEl e = asks tree >>= \t -> onStack \st -> remove t st e

isOpen :: El -> Build s Bool
isOpen e = (>= 0) <$> inTree (`position` e)

-- | Pop all elements from this position on, but never the root.
popFrom :: Int -> Build s ()
popFrom n = asks tree >>= \t -> onStack \st -> unwind t st (max 1 n)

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
closeP = do
    p <- isPInButtonScope
    when p do
        generateImpliedEndTags (except P)
        popThrough [P]

-- | Given the elements whose end tags can be left out.
generateImpliedEndTags :: TagSet -> Build s ()
generateImpliedEndTags ts = do
    t <- currentTag
    when (t `member` ts) (pop >> generateImpliedEndTags ts)

implied, impliedThoroughly :: TagSet
implied = tags impliedTags
impliedThoroughly = tags (impliedTags ++ [Caption, Colgroup, Tbody, Td, Tfoot, Th, Thead, Tr])

except :: Tag -> TagSet
except t = without t implied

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
    e <- inTree \tr -> newElement tr =<< atomFor tr (Raw False (tagName t))
    pure (StartTag t e False)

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
            let at n = openEl <$> onStack (`openAt` n)
            if
                | template > table -> (`Place` none) <$> at template
                | table < 0 -> (`Place` none) <$> at 0
                | otherwise -> do
                    x <- at table
                    p <- inTree (`parentOf` x)
                    -- there is always the root above a table
                    if p == none then (`Place` none) <$> at (table - 1) else pure (Place p x)
        else pure (Place e none)

insertHtml :: StartTag -> Build s El
insertHtml (StartTag t e _) = do
    insertVoid e
    pushEl t e
    pure e

insertHtml_ :: StartTag -> Build s ()
insertHtml_ s = () <$ insertHtml s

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
addTo e s = attributes s >>= \as -> inTree \t -> addLater t as e

notFramesetOk :: Build s ()
notFramesetOk = put framesetOk False

--------------------------------------------------------------------------------
-- Formatting

formattingTags :: TagSet
formattingTags = tags [A, B, Big, Code, Em, Font, I, Nobr, S, Small, Strike, Strong, Tt, U]

insertFormatting :: StartTag -> Build s ()
insertFormatting s = do
    reconstruct
    e <- insertHtml s
    as <- attributes s
    modify formatting (add e (tag s) as)

-- | Reconstruct the active formatting elements.
reconstruct :: Build s ()
reconstruct = do
    active <- getRef formatting
    old <- inTree (`closedOnes` active)
    unless (null old) do
        new <- for' old \e -> do
            e' <- inTree (`copyElement` e)
            t <- tagAt e'
            insertHtml (StartTag t e' False)
        modify formatting (reopened new)
  where
    for' = flip traverse

-- | The adoption agency algorithm, for formatting elements that end where they should not.
adoptionAgency :: Tag -> Build s ()
adoptionAgency subject = do
    e <- current
    t <- tagAt e
    listed <- isListed e <$> getRef formatting
    if t == subject && not listed then pop else go (8 :: Int)
  where
    go 0 = pure ()
    go count =
        lastWith subject <$> getRef formatting >>= \case
            Nothing -> anyOtherEndTag (atomOf subject)
            Just e -> do
                at <- inTree (`position` e)
                start <- onStack (`bound` Scope)
                if
                    | at < 0 -> modify formatting (delete e)
                    | at < start -> pure ()
                    | otherwise -> do
                        above <- onStack (`openFrom` (at + 1))
                        breakM (fmap (`member` special) . tagAt . openEl) above >>= \case
                            (between, block : deeper) -> do
                                adopt e at (reverse between) block deeper
                                go (count - 1)
                            _ -> do
                                popFrom at
                                modify formatting (delete e)
    breakM p = \case
        [] -> pure ([], [])
        x : xs ->
            p x >>= \case
                True -> pure ([], x : xs)
                False -> (\(a, b) -> (x : a, b)) <$> breakM p xs

{- | One round of it: the formatting element and its position, the open
elements in it up to the furthest block, with the innermost first, that block,
and those in the block, with the outermost first.
-}
adopt :: El -> Int -> [Open] -> Open -> [Open] -> Build s ()
adopt e at between block deeper = do
    (kept, outermost, bookmark) <- rewrap (1 :: Int) (openEl block) Nothing between
    inTree (`detach` outermost)
    ancestor <- openEl <$> onStack (`openAt` (at - 1))
    p <- insertionPlaceIn ancestor
    inTree \t -> place t p outermost
    Open _ key <- onStack (`openAt` at)
    new <- inTree (`copyElement` e)
    inTree \t -> do
        moveKids t (openEl block) new
        place t (Place (openEl block) none) new
    modify formatting (maybe (replace e) (insertAfter e) bookmark new)
    popFrom at
    for_ (reverse kept ++ block : Open new key : deeper) pushOpen
  where
    {- Put what is so far the outermost element into a copy of each formatting
    element around it. This gives the copies, which stay open, the outermost
    of them, and the first, next to which the new element comes in the list.
    -}
    rewrap i inner bookmark = \case
        [] -> pure ([], inner, bookmark)
        Open x key : xs -> do
            listed <- isListed x <$> getRef formatting
            if listed && i <= 3
                then do
                    new <- inTree (`copyElement` x)
                    modify formatting (replace x new)
                    inTree \t -> detach t inner >> place t (Place new none) inner
                    (kept, outermost, b) <- rewrap (i + 1) new (Just (fromMaybe new bookmark)) xs
                    pure (Open new key : kept, outermost, b)
                else do
                    when listed (modify formatting (delete x))
                    rewrap (i + 1) inner bookmark xs

--------------------------------------------------------------------------------
-- The rules, by insertion mode

{- | Split text into the white space that it starts with and the rest. Where
the rules are different for the two, they have to see them apart.
-}
leadingSpace :: B.ByteString -> (B.ByteString, B.ByteString)
leadingSpace = B.span isSpace

-- | Where white space is ignored, and anything else goes by other rules.
withoutSpace :: B.ByteString -> Build s () -> (Input -> Build s ()) -> Build s ()
withoutSpace t before continue = do
    let rest = snd (leadingSpace t)
    unless (B.null rest) (before >> continue (Chars rest))

-- | Where white space is inserted, and anything else goes by other rules.
spaceThen :: B.ByteString -> Build s () -> Build s ()
spaceThen t before = do
    let (space, rest) = leadingSpace t
    insertText space
    unless (B.null rest) (before >> process (Chars rest))

initial :: Input -> Build s ()
initial = \case
    Chars t -> withoutSpace t noDoctype process
    Note m -> modify outside \o -> o{beforeDoctype = m : beforeDoctype o}
    DoctypeInput d -> do
        modify outside \o -> o{theDoctype = Just (doctypeOf d)}
        put quirks (isQuirky d)
        switchTo BeforeHtml
    input -> noDoctype >> process input
  where
    noDoctype = put quirks True >> switchTo BeforeHtml

doctypeOf :: DoctypeToken -> Doctype
doctypeOf d@(DoctypeToken name _ _ _) = Doctype (fromMaybe B.empty name) external Nothing
  where
    external = case (doctypePublic d, doctypeSystem d) of
        (Nothing, s) -> SystemID <$> s
        (Just p, s) -> Just (PublicID p (fromMaybe B.empty s))

-- The root is there from the start, so this has only its attributes to add.
beforeHtml :: Input -> Build s ()
beforeHtml = \case
    DoctypeInput _ -> pure ()
    Note m -> modify outside \o -> o{beforeRoot = m : beforeRoot o}
    Chars t -> withoutSpace t next process
    Start s | tag s == Html -> do
        root <- asks rootElement
        addTo root s
        next
    End t _ | t `notElem` [Head, Body, Html, Br] -> pure ()
    input -> next >> process input
  where
    next = switchTo BeforeHead

beforeHead :: Input -> Build s ()
beforeHead = \case
    Chars t -> withoutSpace t (start =<< bare Head) process
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s)
        | tag s == Html -> inBody input
        | tag s == Head -> start s
    End t _ | t `notElem` [Head, Body, Html, Br] -> pure ()
    input -> (start =<< bare Head) >> process input
  where
    start s = do
        put headElement =<< insertHtml s
        switchTo InHead

inHead :: Input -> Build s ()
inHead = \case
    Chars t -> spaceThen t leave
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s) -> case tag s of
        Html -> inBody input
        Base -> insertVoid (element s)
        Basefont -> insertVoid (element s)
        Bgsound -> insertVoid (element s)
        Link -> insertVoid (element s)
        Meta -> insertVoid (element s)
        Title -> insertTextOnly s
        Noframes -> insertTextOnly s
        Style -> insertTextOnly s
        Script -> insertTextOnly s
        Noscript -> do
            scripts <- asks scripting
            if scripts then insertTextOnly s else insertHtml_ s >> switchTo InHeadNoscript
        Template -> do
            insertHtml_ s
            modify formatting pushMarker
            notFramesetOk
            switchTo InTemplate
            modify templateModes (InTemplate :)
        Head -> pure ()
        _ -> leave >> process input
    input@(End t _)
        | t == Head -> leave
        | t `elem` [Body, Html, Br] -> leave >> process input
        | t == Template -> do
            open <- isTemplateOpen
            when open do
                generateImpliedEndTags impliedThoroughly
                closeTemplate
        | otherwise -> pure ()
    EndOfFile -> leave >> process EndOfFile
  where
    leave = pop >> switchTo AfterHead

closeTemplate :: Build s ()
closeTemplate = do
    popThrough [Template]
    modify formatting clearToMarker
    modify templateModes (drop 1)
    resetInsertionMode

inHeadNoscript :: Input -> Build s ()
inHeadNoscript = \case
    DoctypeInput _ -> pure ()
    Chars t -> spaceThen t leave
    input@(Note _) -> inHead input
    input@(Start s)
        | tag s == Html -> inBody input
        | tag s `elem` [Basefont, Bgsound, Link, Meta, Noframes, Style] -> inHead input
        | tag s `elem` [Head, Noscript] -> pure ()
    End Noscript _ -> leave
    End t _ | t /= Br -> pure ()
    input -> leave >> process input
  where
    leave = pop >> switchTo InHead

afterHead :: Input -> Build s ()
afterHead = \case
    Chars t -> spaceThen t noBody
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s)
        | tag s == Html -> inBody input
        | tag s == Body -> body s >> notFramesetOk
        | tag s == Frameset -> insertHtml_ s >> switchTo InFrameset
        | tag s `member` headContent -> do
            h <- get headElement
            with h (pushEl Head)
            inHead input
            with h removeEl
        | tag s == Head -> pure ()
    input@(End t _)
        | t == Template -> inHead input
        | t `notElem` [Body, Html, Br] -> pure ()
    input -> noBody >> process input
  where
    noBody = (body =<< bare Body) >> put framesetOk True
    body s = do
        put bodyElement =<< insertHtml s
        switchTo InBody

headContent :: TagSet
headContent = tags [Base, Basefont, Bgsound, Link, Meta, Noframes, Script, Style, Template, Title]

withoutNul :: B.ByteString -> B.ByteString
withoutNul t = if B.elem 0 t then B.filter (/= 0) t else t

inBody :: Input -> Build s ()
inBody input = case input of
    Chars t0 -> do
        let t = withoutNul t0
        unless (B.null t) do
            reconstruct
            insertText t
            unless (B.all isSpace t) notFramesetOk
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    EndOfFile -> do
        templates <- getRef templateModes
        unless (null templates) (inTemplate EndOfFile)
    Start s -> startInBody s
    End t n -> endInBody t n

startInBody :: StartTag -> Build s ()
startInBody s
    | is Ordinary = ordinary
    | is Html = unlessTemplate (asks rootElement >>= (`addTo` s))
    | among headContent = inHead (Start s)
    | is Body = unlessTemplate do
        body <- get bodyElement
        with body \_ -> do
            notFramesetOk
            addTo body s
    | is Frameset = do
        ok <- get framesetOk
        body <- get bodyElement
        when (ok && body /= none) do
            inTree (`detach` body)
            put bodyElement none
            popFrom 1
            insertHtml_ s
            switchTo InFrameset
    | among blocks = closeP >> insertHtml_ s
    | among headingSet = do
        closeP
        t <- currentTag
        when (t `member` headingSet) pop
        insertHtml_ s
    | among (tags [Pre, Listing]) = do
        closeP
        insertHtml_ s
        put skipNewline True
        notFramesetOk
    | is Form = do
        template <- inTemplateContents
        form <- get formElement
        when (template || form == none) do
            closeP
            e <- insertHtml s
            unless template (put formElement e)
    | is Li = item [Li]
    | among (tags [Dd, Dt]) = item [Dd, Dt]
    | is Plaintext = do
        closeP
        insertHtml_ s
        setRef textOnly (Just PlainText)
    | is Button = do
        open <- isInScope Button
        when open do
            generateImpliedEndTags implied
            popThrough [Button]
        ordinary
        notFramesetOk
    | is A = do
        active <- lastWith A <$> getRef formatting
        for_ active \a -> do
            adoptionAgency A
            modify formatting (delete a)
            o <- isOpen a
            when o (removeEl a)
        insertFormatting s
    | is Nobr = do
        reconstruct
        open <- isInScope Nobr
        when open (adoptionAgency Nobr)
        insertFormatting s
    | among formattingTags = insertFormatting s
    | among (tags [Applet, Marquee, Object]) = do
        ordinary
        modify formatting pushMarker
        notFramesetOk
    | is Table = do
        quirky <- get quirks
        unless quirky closeP
        insertHtml_ s
        notFramesetOk
        switchTo InTable
    | among (tags [Area, Br, Embed, Img, Keygen, Wbr]) = void
    | is Input = unlessInSelect do
        _ <- closeSelect
        reconstruct
        insertVoid (element s)
        hidden <- isHidden s
        unless hidden notFramesetOk
    | among (tags [Param, Source, Track]) = insertVoid (element s)
    | is Hr = do
        closeP
        select <- isInScope Select
        when select (generateImpliedEndTags implied)
        insertVoid (element s)
        notFramesetOk
    | is Image = do
        inTree \t -> setKind t (element s) HTML Img =<< atomFor t (Raw False (tagName Img))
        startInBody s{tag = Img}
    | is Textarea = do
        insertTextOnly s
        put skipNewline True
        notFramesetOk
    | is Xmp = do
        closeP
        reconstruct
        notFramesetOk
        insertTextOnly s
    | is Iframe = notFramesetOk >> insertTextOnly s
    | is Noembed = insertTextOnly s
    | is Noscript = do
        scripts <- asks scripting
        if scripts then insertTextOnly s else ordinary
    | is Select = unlessInSelect do
        open <- closeSelect
        unless open (ordinary >> notFramesetOk)
    | among (tags [Option, Optgroup]) = do
        select <- isInScope Select
        t <- currentTag
        if
            | select -> generateImpliedEndTags (if is Option then except Optgroup else implied)
            | t == Option -> pop
            | otherwise -> pure ()
        ordinary
    | among (tags [Rb, Rtc]) = inRuby implied
    | among (tags [Rp, Rt]) = inRuby (except Rtc)
    | is Math = reconstruct >> insertForeign MathML s
    | is Svg = reconstruct >> insertForeign SVG s
    | among (tags [Caption, Col, Colgroup, Frame, Head, Tbody, Td, Tfoot, Th, Thead, Tr]) = pure ()
    | otherwise = ordinary
  where
    is = (== tag s)
    among = member (tag s)
    ordinary = reconstruct >> insertHtml_ s
    void = reconstruct >> insertVoid (element s) >> notFramesetOk

    unlessTemplate act = isTemplateOpen >>= \open -> unless open act
    unlessInSelect act = contextTag >>= \ctx -> unless (ctx == Just Select) act

    -- whether there was one
    closeSelect = do
        open <- isInScope Select
        when open (popThrough [Select])
        pure open

    inRuby ts = do
        ruby <- isInScope Ruby
        when ruby (generateImpliedEndTags ts)
        insertHtml_ s

    -- of a list, after any of these items before it
    item ts = do
        notFramesetOk
        n <- onStack (`lastOpenOf` ts)
        start <- onStack (`bound` Item)
        when (n >= max 0 start) do
            t <- tagAt . openEl =<< onStack (`openAt` n)
            generateImpliedEndTags (except t)
            popThrough [t]
        closeP
        insertHtml_ s

blocks, headingSet :: TagSet
blocks =
    tags
        [ Address, Article, Aside, Blockquote, Center, Details, Dialog, Dir, Div, Dl, Fieldset, Figcaption, Figure
        , Footer, Header, Hgroup, Main, Menu, Nav, Ol, P, Search, Section, Summary, Ul
        ]
headingSet = tags headings

headings :: [Tag]
headings = [H1, H2, H3, H4, H5, H6]

-- | The elements that are closed by their end tag, if they are in scope.
closedInScope :: TagSet
closedInScope =
    tags
        [ Address, Article, Aside, Blockquote, Button, Center, Details, Dialog, Dir, Div, Dl, Fieldset, Figcaption
        , Figure, Footer, Header, Hgroup, Listing, Main, Menu, Nav, Ol, Pre, Search, Section, Select, Summary, Ul
        ]

endInBody :: Tag -> Atom -> Build s ()
endInBody t n
    | t == Ordinary = anyOtherEndTag n
    | t == Template = inHead (End t n)
    | t `elem` [Body, Html] = do
        body <- isInScope Body
        when body do
            switchTo AfterBody
            when (t == Html) (process (End t n))
    | t `member` closedInScope = do
        open <- isInScope t
        when open (close implied [t])
    | t == Form = do
        template <- inTemplateContents
        if template
            then do
                open <- isInScope Form
                when open (close implied [Form])
            else do
                form <- get formElement
                put formElement none
                with form \e -> do
                    at <- inTree (`position` e)
                    start <- onStack (`bound` Scope)
                    when (at >= start) do
                        generateImpliedEndTags implied
                        removeEl e
    | t == P = do
        open <- isPInButtonScope
        unless open (insertHtml_ =<< bare P)
        closeP
    | t == Li = do
        open <- isInListItemScope Li
        when open (close (except Li) [Li])
    | t `elem` [Dd, Dt] = do
        open <- isInScope t
        when open (close (except t) [t])
    | t `member` headingSet = do
        open <- isAnyInScope headings
        when open (close implied headings)
    | t `member` formattingTags = adoptionAgency t
    | t `elem` [Applet, Marquee, Object] = do
        open <- isInScope t
        when open do
            close implied [t]
            modify formatting clearToMarker
    | t == Br = startInBody =<< bare Br
    | otherwise = anyOtherEndTag n
  where
    close ends ts = generateImpliedEndTags ends >> popThrough ts

anyOtherEndTag :: Atom -> Build s ()
anyOtherEndTag n = do
    at <- onStack (`lastOpen` htmlKey n)
    start <- onStack (`bound` Special)
    when (at >= max 0 start) do
        generateImpliedEndTags (except (tagOf n))
        popFrom at

inText :: Input -> Build s ()
inText = \case
    Chars t -> insertText t
    EndOfFile -> leave >> process EndOfFile
    _ -> leave
  where
    leave = do
        pop
        setRef textOnly Nothing
        switchTo =<< get originalMode

inTable :: Input -> Build s ()
inTable input = case input of
    Chars t0 -> do
        parent <- currentTag
        -- together these are the "in table text" mode: all of the text is in one token
        let t = withoutNul t0
        if parent `member` tags [Table, Tbody, Template, Tfoot, Thead, Tr] && B.all isSpace t
            then insertText t
            else anythingElse
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    EndOfFile -> inBody input
    Start s -> case tag s of
        Caption -> do
            clearToTable
            modify formatting pushMarker
            insertHtml_ s
            switchTo InCaption
        Colgroup -> clearToTable >> insertHtml_ s >> switchTo InColumnGroup
        Col -> clearToTable >> (insertHtml_ =<< bare Colgroup) >> switchTo InColumnGroup >> process input
        Tbody -> section s
        Tfoot -> section s
        Thead -> section s
        Td -> (section =<< bare Tbody) >> process input
        Th -> (section =<< bare Tbody) >> process input
        Tr -> (section =<< bare Tbody) >> process input
        Table -> closeTable (process input)
        Style -> inHead input
        Script -> inHead input
        Template -> inHead input
        Input -> do
            hidden <- isHidden s
            if hidden then insertVoid (element s) else anythingElse
        Form -> do
            template <- inTemplateContents
            form <- get formElement
            when (template || form == none) do
                e <- insertHtml s
                unless template (put formElement e)
                pop
        _ -> anythingElse
    End t _
        | t == Table -> closeTable (pure ())
        | t == Template -> inHead input
        | t `elem` [Body, Caption, Col, Colgroup, Html, Tbody, Td, Tfoot, Th, Thead, Tr] -> pure ()
        | otherwise -> anythingElse
  where
    clearToTable = popTo [Table, Template]
    section s = clearToTable >> insertHtml_ s >> switchTo InTableBody
    closeTable next = do
        open <- isInTableScope Table
        when open do
            popThrough [Table]
            resetInsertionMode
            next
    anythingElse = do
        put fosterParenting True
        inBody input
        put fosterParenting False

isHidden :: StartTag -> Build s Bool
isHidden s = (== Just "hidden") . fmap lowerCase . valueOf "type" <$> attributes s

inCaption :: Input -> Build s ()
inCaption input = case input of
    Start s | tag s `member` tableParts -> close (process input)
    End t _
        | t == Caption -> close (pure ())
        | t == Table -> close (process input)
        | t `elem` [Body, Html] || t `member` tableParts -> pure ()
    _ -> inBody input
  where
    close next = do
        open <- isInTableScope Caption
        when open do
            generateImpliedEndTags implied
            popThrough [Caption]
            modify formatting clearToMarker
            switchTo InTable
            next

-- | The elements that can be only in a table.
tableParts :: TagSet
tableParts = tags [Caption, Col, Colgroup, Tbody, Td, Tfoot, Th, Thead, Tr]

inColumnGroup :: Input -> Build s ()
inColumnGroup input = case input of
    Chars t -> do
        let (space, rest) = leadingSpace t
        insertText space
        unless (B.null rest) do
            group <- currentTag
            if group == Colgroup
                then leave >> process (Chars rest)
                else case B.dropWhile (not . isSpace) rest of
                    "" -> pure ()
                    rest' -> inColumnGroup (Chars rest')
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    EndOfFile -> inBody input
    Start s
        | tag s == Html -> inBody input
        | tag s == Col -> insertVoid (element s)
        | tag s == Template -> inHead input
    End t _
        | t == Colgroup -> whenInGroup leave
        | t == Col -> pure ()
        | t == Template -> inHead input
    _ -> whenInGroup (leave >> process input)
  where
    leave = pop >> switchTo InTable
    whenInGroup act = currentTag >>= \t -> when (t == Colgroup) act

inTableBody :: Input -> Build s ()
inTableBody input = case input of
    Start s
        | tag s == Tr -> row s
        | tag s `elem` [Th, Td] -> (row =<< bare Tr) >> process input
        | tag s `elem` [Caption, Col, Colgroup, Tbody, Tfoot, Thead] -> do
            open <- isAnyInTableScope sections
            when open (leave >> process input)
    End t _
        | t `elem` sections -> do
            open <- isInTableScope t
            when open leave
        | t == Table -> do
            open <- isAnyInTableScope sections
            when open (leave >> process input)
        | t `elem` [Body, Caption, Col, Colgroup, Html, Td, Th, Tr] -> pure ()
    _ -> inTable input
  where
    clearToBody = popTo [Tbody, Tfoot, Thead, Template]
    row s = clearToBody >> insertHtml_ s >> switchTo InRow
    leave = clearToBody >> pop >> switchTo InTable

sections :: [Tag]
sections = [Tbody, Tfoot, Thead]

inRow :: Input -> Build s ()
inRow input = case input of
    Start s
        | tag s `elem` [Th, Td] -> do
            clearToRow
            insertHtml_ s
            switchTo InCell
            modify formatting pushMarker
        | tag s `member` tableParts -> leave (process input)
    End t _
        | t == Tr -> leave (pure ())
        | t == Table -> leave (process input)
        | t `elem` sections -> do
            open <- isInTableScope t
            when open (leave (process input))
        | t `elem` [Body, Caption, Col, Colgroup, Html, Td, Th] -> pure ()
    _ -> inTable input
  where
    clearToRow = popTo [Tr, Template]
    leave next = do
        open <- isInTableScope Tr
        when open do
            clearToRow
            pop
            switchTo InTableBody
            next

inCell :: Input -> Build s ()
inCell input = case input of
    Start s | tag s `member` tableParts -> close [Td, Th] >> process input
    End t _
        | t `elem` [Td, Th] -> do
            open <- isInTableScope t
            when open (close [t])
        | t `elem` [Body, Caption, Col, Colgroup, Html] -> pure ()
        | t `elem` [Table, Tbody, Tfoot, Thead, Tr] -> do
            open <- isInTableScope t
            when open (close [Td, Th] >> process input)
    _ -> inBody input
  where
    close ts = do
        generateImpliedEndTags implied
        popThrough ts
        modify formatting clearToMarker
        switchTo InRow

inTemplate :: Input -> Build s ()
inTemplate input = case input of
    Start s
        | tag s `member` headContent -> inHead input
        | otherwise -> do
            let mode = case tag s of
                    Caption -> InTable
                    Colgroup -> InTable
                    Tbody -> InTable
                    Tfoot -> InTable
                    Thead -> InTable
                    Col -> InColumnGroup
                    Tr -> InTableBody
                    Td -> InRow
                    Th -> InRow
                    _ -> InBody
            modify templateModes ((mode :) . drop 1)
            switchTo mode
            process input
    End t _ -> when (t == Template) (inHead input)
    EndOfFile -> do
        open <- isTemplateOpen
        when open (closeTemplate >> process EndOfFile)
    _ -> inBody input

afterBody :: Input -> Build s ()
afterBody input = case input of
    Chars t -> do
        let (space, rest) = leadingSpace t
        unless (B.null space) (inBody (Chars space))
        unless (B.null rest) (switchTo InBody >> process (Chars rest))
    Note m -> do
        root <- asks rootElement
        inTree \t -> placeNote t (Place root none) m
    DoctypeInput _ -> pure ()
    Start s | tag s == Html -> inBody input
    End Html _ -> do
        fragment <- isFragment
        unless fragment (switchTo AfterAfterBody)
    EndOfFile -> pure ()
    _ -> switchTo InBody >> process input

inFrameset :: Input -> Build s ()
inFrameset input = case input of
    Chars t -> insertText (B.filter isSpace t)
    Note m -> insertNote m
    Start s -> case tag s of
        Html -> inBody input
        Frameset -> insertHtml_ s
        Frame -> insertVoid (element s)
        Noframes -> inHead input
        _ -> pure ()
    End Frameset _ -> do
        t <- currentTag
        unless (t == Html) do
            pop
            fragment <- isFragment
            t' <- currentTag
            unless (fragment || t' == Frameset) (switchTo AfterFrameset)
    _ -> pure ()

afterFrameset :: Input -> Build s ()
afterFrameset input = case input of
    Chars t -> insertText (B.filter isSpace t)
    Note m -> insertNote m
    Start s
        | tag s == Html -> inBody input
        | tag s == Noframes -> inHead input
    End Html _ -> switchTo AfterAfterFrameset
    _ -> pure ()

-- | Insert a comment or processing instruction after the root element.
insertAfterRoot :: Misc -> Build s ()
insertAfterRoot m = modify outside \o -> o{afterRoot = m : afterRoot o}

afterAfterBody :: Input -> Build s ()
afterAfterBody input = case input of
    Note m -> insertAfterRoot m
    DoctypeInput _ -> pure ()
    Chars _ -> afterBody input
    Start s | tag s == Html -> inBody input
    EndOfFile -> pure ()
    _ -> switchTo InBody >> process input

afterAfterFrameset :: Input -> Build s ()
afterAfterFrameset input = case input of
    Note m -> insertAfterRoot m
    Chars t -> do
        let space = B.filter isSpace t
        unless (B.null space) (inBody (Chars space))
    Start s
        | tag s == Html -> inBody input
        | tag s == Noframes -> inHead input
    _ -> pure ()

-- | The rules for parsing tokens in foreign content.
inForeign :: Input -> Build s ()
inForeign input = case input of
    Chars t -> do
        insertText (replaceNul t)
        unless (B.all (\w -> isSpace w || w == 0) t) notFramesetOk
    Note m -> insertNote m
    Start s -> do
        ends <- if tag s == Font then any ((`elem` ["color", "face", "size"]) . attrName) <$> attributes s else pure (tag s `member` htmlOnly)
        if ends
            then leave
            else do
                ns <- namespaceOf =<< adjustedCurrent
                insertForeign ns s
    End t n
        | t `elem` [Br, P] -> leave
        | otherwise -> do
            at <- onStack (`lastOpen` foreignKey n)
            html <- onStack (`bound` AnyHtml)
            size <- onStack height
            if
                | at > html -> popFrom at
                | size > 1 -> process input
                | otherwise -> pure ()
    _ -> pure ()
  where
    leave = popWhileForeign >> process input
    popWhileForeign = do
        e <- current
        ns <- namespaceOf e
        t <- tagAt e
        unless (ns == HTML || t `elem` [HtmlPoint, MathTextPoint]) (pop >> popWhileForeign)

-- | The elements of HTML whose start tag ends the SVG or MathML that it is in.
htmlOnly :: TagSet
htmlOnly =
    tags
        [ B, Big, Blockquote, Body, Br, Center, Code, Dd, Div, Dl, Dt, Em, Embed, H1, H2, H3, H4, H5, H6, Head, Hr, I
        , Img, Li, Listing, Menu, Meta, Nobr, Ol, P, Pre, Ruby, S, Small, Span, Strike, Strong, Sub, Sup, Table, Tt, U
        , Ul, Var
        ]
