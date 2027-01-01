{-# LANGUAGE MultiWayIf #-}

{- | The tree construction stage of the HTML standard. The names and the order
of the rules are those of the standard, so that the two can be compared:
<https://html.spec.whatwg.org/multipage/parsing.html#tree-construction>.

What it says about parse errors, scripts and custom elements is left out.
-}
module Text.HTML.Fast.Internal.TreeBuilder (
    buildDocument,
    buildFragment,
) where

import Control.Monad (unless, when)
import Control.Monad.ST (ST, runST)
import Control.Monad.Trans.Class (lift)
import Control.Monad.Trans.Reader (ReaderT (..), asks)
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Char (toLower)
import Data.Foldable (for_, traverse_)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust)
import Data.STRef
import Data.Set qualified as S

import Text.HTML.Fast.Internal.Chars (isSpace, lowerCase, replaceNul)
import Text.HTML.Fast.Internal.Foreign
import Text.HTML.Fast.Internal.Formatting
import Text.HTML.Fast.Internal.Quirks (isQuirky)
import Text.HTML.Fast.Internal.Tag
import Text.HTML.Fast.Internal.Tree
import Text.HTML.Fast.Tokenizer (DoctypeToken (..), Token, modeAfter, nextToken)
import Text.HTML.Fast.Tokenizer qualified as T
import Text.XML.Fast.Types (Attribute (..), Doctype (..), Document (..), Element (..), ExternalID (..), Instruction (..), Misc (..), Node (..), Prolog (..))

--------------------------------------------------------------------------------
-- State

type Build s = ReaderT (Env s) (ST s)

data Env s = Env
    { scripting :: !Bool
    , rootElement :: !(El s)
    , context :: !(Maybe (El s))
    -- ^ the element that a fragment is the content of
    , insertionMode :: !(STRef s InsertionMode)
    , originalMode :: !(STRef s InsertionMode)
    -- ^ the one to return to after 'InText'
    , templateModes :: !(STRef s [InsertionMode])
    , stack :: !(STRef s (Stack s))
    , formatting :: !(STRef s (Formatting s))
    , bodyElement :: !(STRef s (Maybe (El s)))
    -- ^ which, if there is one, is always the second open element
    , headElement :: !(STRef s (Maybe (El s)))
    , formElement :: !(STRef s (Maybe (El s)))
    , framesetOk :: !(STRef s Bool)
    , fosterParenting :: !(STRef s Bool)
    , quirks :: !(STRef s Bool)
    , skipNewline :: !(STRef s Bool)
    -- ^ whether to ignore a line end if that comes next
    , textOnly :: !(STRef s (Maybe T.Mode))
    -- ^ how to read the input, in an element that has only text
    , outside :: !(STRef s Outside)
    }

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

-- | A token as the rules want it.
data Input
    = Start !StartTag
    | End !Tag !B.ByteString
    | Chars !B.ByteString
    | -- | a comment or processing instruction, which the rules treat alike
      Note !Misc
    | DoctypeInput !DoctypeToken
    | EndOfFile

data StartTag = StartTag
    { tag :: !Tag
    , name :: !B.ByteString
    , attributes :: ![Attribute]
    , selfClosing :: !Bool
    }

get :: (Env s -> STRef s a) -> Build s a
get ref = asks ref >>= lift . readSTRef
{-# INLINE get #-}

put :: (Env s -> STRef s a) -> a -> Build s ()
put ref !x = asks ref >>= \r -> lift (writeSTRef r x)
{-# INLINE put #-}

modify :: (Env s -> STRef s a) -> (a -> a) -> Build s ()
modify ref f = asks ref >>= \r -> lift (modifySTRef' r f)
{-# INLINE modify #-}

switchTo :: InsertionMode -> Build s ()
switchTo = put insertionMode

--------------------------------------------------------------------------------
-- Running it

-- | The input is that of 'T.preprocess'.
buildDocument :: Bool -> B.ByteString -> Document
buildDocument scripts s = runST do
    env <- newEnv scripts Nothing
    flip runReaderT env do
        run s
        root <- lift . freeze =<< asks rootElement
        around root <$> get outside
  where
    around :: Element -> Outside -> Document
    around root o =
        Document (Prolog Nothing (reverse (beforeDoctype o)) (theDoctype o) (reverse (beforeRoot o))) root (reverse (afterRoot o))

-- | The content of an element with this name, in lower case if it is of HTML.
buildFragment :: Bool -> Namespace -> B.ByteString -> B.ByteString -> [Node]
buildFragment scripts ns n s = runST do
    ctx <- newEl (if ns == HTML then tagOf n else foreignTag ns n []) ns n []
    env <- newEnv scripts (Just ctx)
    flip runReaderT env do
        when (elTag ctx == Template) (put templateModes [InTemplate])
        when (elTag ctx == Form) (put formElement (Just ctx))
        when (ns == HTML) (put textOnly (withoutEnd <$> textMode scripts n))
        resetInsertionMode
        run s
        lift . freezeKids =<< asks rootElement
  where
    withoutEnd = \case
        T.EscapableText _ -> T.EscapableText Nothing
        T.RawText _ -> T.RawText Nothing
        T.ScriptText _ -> T.ScriptText Nothing
        m -> m

newEnv :: Bool -> Maybe (El s) -> ST s (Env s)
newEnv scripts ctx = do
    root <- newEl Html HTML "html" []
    Env scripts root ctx
        <$> newSTRef Initial
        <*> newSTRef Initial
        <*> newSTRef []
        <*> newSTRef (rooted root)
        <*> newSTRef noFormatting
        <*> newSTRef Nothing
        <*> newSTRef Nothing
        <*> newSTRef Nothing
        <*> newSTRef True
        <*> newSTRef False
        <*> newSTRef False
        <*> newSTRef False
        <*> newSTRef Nothing
        <*> newSTRef (Outside [] Nothing [] [])

run :: B.ByteString -> Build s ()
run s = do
    mode <- maybe contentMode pure =<< get textOnly
    case nextToken mode s of
        Nothing -> dispatch EndOfFile
        Just (t, rest) -> do
            skip <- get skipNewline
            when skip (put skipNewline False)
            for_ (inputOf skip t) dispatch
            run rest
  where
    contentMode = do
        ns <- elNamespace <$> adjustedCurrent
        pure (if ns == HTML then T.Markup else T.ForeignMarkup)

-- | Without the line end that it starts with, if asked so.
inputOf :: Bool -> Token -> Maybe Input
inputOf skip = \case
    T.StartTag n as closing -> Just (Start (StartTag (tagOf n) n as closing))
    T.EndTag n -> Just (End (tagOf n) n)
    T.Text t
        | skip, Just t' <- B.stripPrefix "\n" t -> if B.null t' then Nothing else Just (Chars t')
        | otherwise -> Just (Chars t)
    T.Comment t -> Just (Note (MiscComment t))
    T.Instruction t x -> Just (Note (MiscInstruction (Instruction t x)))
    T.Doctype d -> Just (DoctypeInput d)

-- | How to read what is in this HTML element, if that is only text.
textMode :: Bool -> B.ByteString -> Maybe T.Mode
textMode scripts n
    | n == "noscript" = if scripts then Just (T.RawText (Just n)) else Nothing
    | otherwise = case modeAfter n of
        T.Markup -> Nothing
        m -> Just m

-- | The tree construction dispatcher.
dispatch :: Input -> Build s ()
dispatch input = do
    e <- adjustedCurrent
    if htmlRulesIn e then process input else inForeign input
  where
    htmlRulesIn e
        | elNamespace e == HTML = True
        | otherwise = case input of
            EndOfFile -> True
            Start s -> case elTag e of
                HtmlPoint -> True
                MathTextPoint -> name s `notElem` ["mglyph", "malignmark"]
                AnnotationXml -> tag s == Svg
                _ -> False
            Chars _ -> elTag e `elem` [HtmlPoint, MathTextPoint]
            _ -> False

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

current :: Build s (El s)
current = top <$> get stack

currentTag :: Build s Tag
currentTag = elTag <$> current

-- | For a fragment, its context in place of the root.
adjustedCurrent :: Build s (El s)
adjustedCurrent = do
    st <- get stack
    ctx <- asks context
    pure case (under st, ctx) of
        (Nothing, Just e) -> e
        _ -> top st

pushEl :: El s -> Build s ()
pushEl e = do
    when (elTag e `member` formattingTags) (lift (setOpen True e))
    modify stack (push e)

-- | Pop the current element, but never the root.
pop :: Build s ()
pop = do
    st <- get stack
    for_ (under st) \rest -> do
        closed (top st)
        put stack rest

removeEl :: El s -> Build s ()
removeEl e = closed e >> modify stack (remove e)

closed :: El s -> Build s ()
closed e = when (elTag e `member` formattingTags) (lift (setOpen False e))

-- | Pop elements while the current one is none of these.
popTo :: TagSet -> Build s ()
popTo ts = do
    st <- get stack
    unless (elTag (top st) `member` ts || null (under st)) (pop >> popTo ts)

-- | Pop elements up to and including one of these.
popThrough :: TagSet -> Build s ()
popThrough ts = popTo ts >> pop

-- | Pop elements up to and including one that this is true of, which there is.
popThroughThe :: (El s -> Bool) -> Build s ()
popThroughThe p = do
    e <- current
    pop
    unless (p e) (popThroughThe p)

isInScope :: Tag -> Build s Bool
isInScope t = member t . inScope <$> get stack

isAnyInScope :: TagSet -> Build s Bool
isAnyInScope ts = overlap ts . inScope <$> get stack

isInListItemScope :: Tag -> Build s Bool
isInListItemScope t = do
    st <- get stack
    pure (t `member` inScope st && reaches (tags [t]) (tags [Ol, Ul]) st)

isInTableScope :: Tag -> Build s Bool
isInTableScope t = isAnyInTableScope (tags [t])

isAnyInTableScope :: TagSet -> Build s Bool
isAnyInTableScope ts = do
    st <- get stack
    pure (overlap ts (anyOpen st) && reaches ts (tags [Html, Table, Template]) st)

-- | Whether one of the first tags comes before all of the second, from the current element on.
reaches :: TagSet -> TagSet -> Stack s -> Bool
reaches ts bounds st
    | elTag (top st) `member` ts = True
    | elTag (top st) `member` bounds = False
    | otherwise = maybe False (reaches ts bounds) (under st)

isTemplateOpen :: Build s Bool
isTemplateOpen = member Template . anyOpen <$> get stack

-- | Where the form element pointer is not used.
inTemplateContents :: Build s Bool
inTemplateContents = (||) <$> isTemplateOpen <*> asks (any ((== Template) . elTag) . context)

closeP :: Build s ()
closeP = do
    p <- pInButtonScope <$> get stack
    when p do
        generateImpliedEndTags (except P)
        popThrough (tags [P])

-- | Given the elements whose end tags can be left out.
generateImpliedEndTags :: TagSet -> Build s ()
generateImpliedEndTags ts = do
    t <- currentTag
    when (t `member` ts) (pop >> generateImpliedEndTags ts)

implied, impliedThoroughly :: TagSet
implied = tags impliedTags
impliedThoroughly = tags (impliedTags ++ [Caption, Colgroup, Tbody, Td, Tfoot, Th, Thead, Tr])

except :: Tag -> TagSet
except t = tags (filter (/= t) impliedTags)

impliedTags :: [Tag]
impliedTags = [Dd, Dt, Li, Optgroup, Option, P, Rb, Rp, Rt, Rtc]

resetInsertionMode :: Build s ()
resetInsertionMode = do
    ctx <- asks context
    hasHead <- isJust <$> get headElement
    template <- get templateModes
    let go st = case (under st, ctx) of
            (Nothing, c) -> fromMaybe InBody (modeIn True (elTag (fromMaybe (top st) c)))
            (Just rest, _) -> fromMaybe (go rest) (modeIn False (elTag (top st)))
        modeIn isLast = \case
            Td | not isLast -> Just InCell
            Th | not isLast -> Just InCell
            Tr -> Just InRow
            Tbody -> Just InTableBody
            Thead -> Just InTableBody
            Tfoot -> Just InTableBody
            Caption -> Just InCaption
            Colgroup -> Just InColumnGroup
            Table -> Just InTable
            Template | mode : _ <- template -> Just mode
            Head | not isLast -> Just InHead
            Body -> Just InBody
            Frameset -> Just InFrameset
            Html -> Just (if hasHead then AfterHead else BeforeHead)
            _ -> Nothing
    switchTo . go =<< get stack

--------------------------------------------------------------------------------
-- Creating and inserting nodes

bare :: Tag -> StartTag
bare t = StartTag t (BC.pack (map toLower (show t))) [] False

create :: StartTag -> Build s (El s)
create s = lift (newEl (tag s) HTML (name s) (attributes s))

-- | The appropriate place for inserting a node.
insertionPlace :: Build s (Place s)
insertionPlace = insertionPlaceIn =<< current

-- | The same, as if this is the current element.
insertionPlaceIn :: El s -> Build s (Place s)
insertionPlaceIn e = do
    foster <- get fosterParenting
    if foster && elTag e `member` tags [Table, Tbody, Tfoot, Thead, Tr]
        then do
            (above, rest) <- break ((`elem` [Template, Table]) . elTag) . openEls <$> get stack
            case rest of
                [] -> pure (Place (last above) Nothing)
                t : outer
                    | elTag t == Template -> pure (Place t Nothing)
                    | otherwise ->
                        lift (parentOf t) >>= \case
                            Just p -> pure (Place p (Just t))
                            Nothing -> pure (Place (head' outer) Nothing)
        else pure (Place e Nothing)
  where
    -- there is always the root above a table
    head' = \case
        x : _ -> x
        [] -> e

insertHtml :: StartTag -> Build s (El s)
insertHtml s = do
    e <- create s
    p <- insertionPlace
    lift (placeEl p e)
    pushEl e
    pure e

insertHtml_ :: StartTag -> Build s ()
insertHtml_ s = () <$ insertHtml s

-- | Insert an element that nothing can be in.
insertVoid :: StartTag -> Build s ()
insertVoid s = insertNode (NodeElement (Element (name s) (attributes s) []))

insertNode :: Node -> Build s ()
insertNode n = do
    p <- insertionPlace
    lift (place p (KidNode n))

insertText :: B.ByteString -> Build s ()
insertText t = unless (B.null t) do
    p <- insertionPlace
    lift (place p (KidText [t]))

insertNote :: Misc -> Build s ()
insertNote = insertNode . noteNode

noteNode :: Misc -> Node
noteNode = \case
    MiscComment t -> NodeComment t
    MiscInstruction i -> NodeInstruction i

insertForeign :: Namespace -> StartTag -> Build s ()
insertForeign ns s
    | selfClosing s = insertNode (NodeElement (Element n as []))
    | otherwise = do
        e <- lift (newEl (foreignTag ns n as) ns n as)
        p <- insertionPlace
        lift (placeEl p e)
        pushEl e
  where
    n = foreignName ns (name s)
    as = map (foreignAttribute ns) (attributes s)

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
    put textOnly (textMode scripts (name s))
    put originalMode =<< get insertionMode
    switchTo InText

valueOf :: B.ByteString -> [Attribute] -> Maybe B.ByteString
valueOf n as = attrValue <$> find ((== n) . attrName) as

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
    modify formatting (add e)

-- | Reconstruct the active formatting elements.
reconstruct :: Build s ()
reconstruct = do
    old <- lift . closedOnes =<< get formatting
    unless (null old) do
        new <- traverse (\e -> insertHtml (StartTag (elTag e) (elName e) (elAttrs e) False)) old
        modify formatting (reopened new)

-- | The adoption agency algorithm, for formatting elements that end where they should not.
adoptionAgency :: Tag -> B.ByteString -> Build s ()
adoptionAgency subject n = do
    e <- current
    listed <- isListed e <$> get formatting
    if elTag e == subject && not listed then pop else go (8 :: Int)
  where
    go 0 = pure ()
    go count = do
        get formatting >>= \active -> case lastWith subject active of
            Nothing -> anyOtherEndTag n
            Just e -> do
                o <- lift (isOpen e)
                scoped <- hasInScope e <$> get stack
                if
                    | not o -> modify formatting (delete e)
                    | not scoped -> pure ()
                    | otherwise -> do
                        (inside, outer) <- break (== e) . openEls <$> get stack
                        let (between, rest) = break ((`member` special) . elTag) (reverse inside)
                        case (rest, drop 1 outer) of
                            (block : deeper, ancestor : _) -> do
                                adopt e (reverse between) block (reverse deeper) ancestor
                                go (count - 1)
                            _ -> do
                                popThroughThe (== e)
                                modify formatting (delete e)

{- | One round of it: the formatting element, the open elements in it up to the
furthest block, that block, those in the block, and the one around it all. The
lists start with the innermost.
-}
adopt :: El s -> [El s] -> El s -> [El s] -> El s -> Build s ()
adopt e between block deeper ancestor = do
    (kept, outermost, bookmark) <- rewrap (1 :: Int) block Nothing between
    lift (detach outermost)
    p <- insertionPlaceIn ancestor
    lift (placeEl p outermost)
    new <- copyOf e
    lift (moveKids block new)
    lift (placeEl (Place block Nothing) new)
    modify formatting (maybe (replace e) (insertAfter e) bookmark new)
    closed e
    lift (setOpen True new)
    modify stack \st -> maybe st (pushAll (deeper ++ new : block : kept)) (beneath e st)
  where
    beneath x st
        | top st == x = under st
        | otherwise = beneath x =<< under st

    copyOf x = lift (newEl (elTag x) HTML (elName x) (elAttrs x))

    {- Put what is so far the outermost element into a copy of each formatting
    element around it. This gives the copies, which stay open, the outermost
    of them, and the first, next to which the new element comes in the list.
    -}
    rewrap i inner bookmark = \case
        [] -> pure ([], inner, bookmark)
        x : xs -> do
            listed <- isListed x <$> get formatting
            if listed && i <= 3
                then do
                    new <- copyOf x
                    modify formatting (replace x new)
                    closed x
                    lift (setOpen True new)
                    lift (detach inner)
                    lift (placeEl (Place new Nothing) inner)
                    (kept, outermost, b) <- rewrap (i + 1) new (Just (fromMaybe new bookmark)) xs
                    pure (new : kept, outermost, b)
                else do
                    when listed (modify formatting (delete x))
                    closed x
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
doctypeOf d = Doctype (fromMaybe B.empty (doctypeName' d)) external Nothing
  where
    doctypeName' = T.doctypeName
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
        lift . addAttributes (attributes s) =<< asks rootElement
        next
    End t _ | t `notElem` [Head, Body, Html, Br] -> pure ()
    input -> next >> process input
  where
    next = switchTo BeforeHead

beforeHead :: Input -> Build s ()
beforeHead = \case
    Chars t -> withoutSpace t (start (bare Head)) process
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s)
        | tag s == Html -> inBody input
        | tag s == Head -> start s
    End t _ | t `notElem` [Head, Body, Html, Br] -> pure ()
    input -> start (bare Head) >> process input
  where
    start s = do
        put headElement . Just =<< insertHtml s
        switchTo InHead

inHead :: Input -> Build s ()
inHead = \case
    Chars t -> spaceThen t leave
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s) -> case tag s of
        Html -> inBody input
        Base -> insertVoid s
        Basefont -> insertVoid s
        Bgsound -> insertVoid s
        Link -> insertVoid s
        Meta -> insertVoid s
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
    popThrough (tags [Template])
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
            traverse_ pushEl h
            inHead input
            traverse_ removeEl h
        | tag s == Head -> pure ()
    input@(End t _)
        | t == Template -> inHead input
        | t `notElem` [Body, Html, Br] -> pure ()
    input -> noBody >> process input
  where
    noBody = body (bare Body) >> put framesetOk True
    body s = do
        put bodyElement . Just =<< insertHtml s
        switchTo InBody

headContent :: TagSet
headContent = tags [Base, Basefont, Bgsound, Link, Meta, Noframes, Script, Style, Template, Title]

inBody :: Input -> Build s ()
inBody input = case input of
    Chars t0 -> do
        let t = B.filter (/= 0) t0
        unless (B.null t) do
            reconstruct
            insertText t
            unless (B.all isSpace t) notFramesetOk
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    EndOfFile -> do
        templates <- get templateModes
        unless (null templates) (inTemplate EndOfFile)
    Start s -> startInBody s
    End t n -> endInBody t n

startInBody :: StartTag -> Build s ()
startInBody s
    | is Ordinary = ordinary
    | is Html = unlessTemplate (lift . addAttributes (attributes s) =<< asks rootElement)
    | among headContent = inHead (Start s)
    | is Body = unlessTemplate do
        get bodyElement >>= traverse_ \body -> do
            notFramesetOk
            lift (addAttributes (attributes s) body)
    | is Frameset = do
        ok <- get framesetOk
        body <- get bodyElement
        for_ (if ok then body else Nothing) \body -> do
            lift (detach body)
            put bodyElement Nothing
            popTo noTags
            insertHtml_ s
            switchTo InFrameset
    | among blocks = closeP >> insertHtml_ s
    | among headings = do
        closeP
        t <- currentTag
        when (t `member` headings) pop
        insertHtml_ s
    | among (tags [Pre, Listing]) = do
        closeP
        insertHtml_ s
        put skipNewline True
        notFramesetOk
    | is Form = do
        template <- inTemplateContents
        form <- get formElement
        when (template || not (isJust form)) do
            closeP
            e <- insertHtml s
            unless template (put formElement (Just e))
    | is Li = item (tags [Li])
    | among (tags [Dd, Dt]) = item (tags [Dd, Dt])
    | is Plaintext = do
        closeP
        insertHtml_ s
        put textOnly (Just T.PlainText)
    | is Button = do
        open <- isInScope Button
        when open do
            generateImpliedEndTags implied
            popThrough (tags [Button])
        ordinary
        notFramesetOk
    | is A = do
        active <- lastWith A <$> get formatting
        for_ active \a -> do
            adoptionAgency A (name s)
            modify formatting (delete a)
            o <- lift (isOpen a)
            when o (removeEl a)
        insertFormatting s
    | is Nobr = do
        reconstruct
        open <- isInScope Nobr
        when open (adoptionAgency Nobr (name s))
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
        insertVoid s
        unless (isHidden s) notFramesetOk
    | among (tags [Param, Source, Track]) = insertVoid s
    | is Hr = do
        closeP
        select <- isInScope Select
        when select (generateImpliedEndTags implied)
        insertVoid s
        notFramesetOk
    | is Image = startInBody s{tag = Img, name = "img"}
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
    void = reconstruct >> insertVoid s >> notFramesetOk

    unlessTemplate act = isTemplateOpen >>= \open -> unless open act
    unlessInSelect act = asks (fmap elTag . context) >>= \ctx -> unless (ctx == Just Select) act

    -- whether there was one
    closeSelect = do
        open <- isInScope Select
        when open (popThrough (tags [Select]))
        pure open

    inRuby ts = do
        ruby <- isInScope Ruby
        when ruby (generateImpliedEndTags ts)
        insertHtml_ s

    -- of a list, after any of these items before it
    item ts = do
        notFramesetOk
        st <- get stack
        when (overlap ts (anyOpen st)) (closeItem ts (openEls st))
        closeP
        insertHtml_ s
    closeItem ts = \case
        e : rest
            | elTag e `member` ts -> do
                generateImpliedEndTags (except (elTag e))
                popThrough (tags [elTag e])
            | elTag e `member` special && elTag e `notElem` [Address, Div, P] -> pure ()
            | otherwise -> closeItem ts rest
        [] -> pure ()

blocks, headings :: TagSet
blocks =
    tags
        [ Address, Article, Aside, Blockquote, Center, Details, Dialog, Dir, Div, Dl, Fieldset, Figcaption, Figure
        , Footer, Header, Hgroup, Main, Menu, Nav, Ol, P, Search, Section, Summary, Ul
        ]
headings = tags [H1, H2, H3, H4, H5, H6]

-- | The elements that are closed by their end tag, if they are in scope.
closedInScope :: TagSet
closedInScope =
    tags
        [ Address, Article, Aside, Blockquote, Button, Center, Details, Dialog, Dir, Div, Dl, Fieldset, Figcaption
        , Figure, Footer, Header, Hgroup, Listing, Main, Menu, Nav, Ol, Pre, Search, Section, Select, Summary, Ul
        ]

endInBody :: Tag -> B.ByteString -> Build s ()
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
        when open (close implied (tags [t]))
    | t == Form = do
        template <- inTemplateContents
        if template
            then do
                open <- isInScope Form
                when open (close implied (tags [Form]))
            else do
                form <- get formElement
                put formElement Nothing
                for_ form \e -> do
                    open <- hasInScope e <$> get stack
                    when open do
                        generateImpliedEndTags implied
                        removeEl e
    | t == P = do
        open <- pInButtonScope <$> get stack
        unless open (insertHtml_ (bare P))
        closeP
    | t == Li = do
        open <- isInListItemScope Li
        when open (close (except Li) (tags [Li]))
    | t `elem` [Dd, Dt] = do
        open <- isInScope t
        when open (close (except t) (tags [t]))
    | t `member` headings = do
        open <- isAnyInScope headings
        when open (close implied headings)
    | t `member` formattingTags = adoptionAgency t n
    | t `elem` [Applet, Marquee, Object] = do
        open <- isInScope t
        when open do
            close implied (tags [t])
            modify formatting clearToMarker
    | t == Br = startInBody (bare Br)
    | otherwise = anyOtherEndTag n
  where
    close ends ts = generateImpliedEndTags ends >> popThrough ts

anyOtherEndTag :: B.ByteString -> Build s ()
anyOtherEndTag n = do
    st <- get stack
    when (n `S.member` closable st) do
        generateImpliedEndTags (except (tagOf n))
        popThroughThe \e -> elNamespace e == HTML && elName e == n

inText :: Input -> Build s ()
inText = \case
    Chars t -> insertText t
    EndOfFile -> leave >> process EndOfFile
    _ -> leave
  where
    leave = do
        pop
        put textOnly Nothing
        switchTo =<< get originalMode

inTable :: Input -> Build s ()
inTable input = case input of
    Chars t0 -> do
        parent <- currentTag
        -- together these are the "in table text" mode: all of the text is in one token
        let t = B.filter (/= 0) t0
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
        Col -> clearToTable >> insertHtml_ (bare Colgroup) >> switchTo InColumnGroup >> process input
        Tbody -> section s
        Tfoot -> section s
        Thead -> section s
        Td -> section (bare Tbody) >> process input
        Th -> section (bare Tbody) >> process input
        Tr -> section (bare Tbody) >> process input
        Table -> closeTable (process input)
        Style -> inHead input
        Script -> inHead input
        Template -> inHead input
        Input | isHidden s -> insertVoid s
        Form -> do
            template <- inTemplateContents
            form <- get formElement
            when (template || not (isJust form)) do
                e <- insertHtml s
                unless template (put formElement (Just e))
                pop
        _ -> anythingElse
    End t _
        | t == Table -> closeTable (pure ())
        | t == Template -> inHead input
        | t `elem` [Body, Caption, Col, Colgroup, Html, Tbody, Td, Tfoot, Th, Thead, Tr] -> pure ()
        | otherwise -> anythingElse
  where
    clearToTable = popTo (tags [Table, Template])
    section s = clearToTable >> insertHtml_ s >> switchTo InTableBody
    closeTable next = do
        open <- isInTableScope Table
        when open do
            popThrough (tags [Table])
            resetInsertionMode
            next
    anythingElse = do
        put fosterParenting True
        inBody input
        put fosterParenting False

isHidden :: StartTag -> Bool
isHidden s = fmap lowerCase (valueOf "type" (attributes s)) == Just "hidden"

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
            popThrough (tags [Caption])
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
        | tag s == Col -> insertVoid s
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
        | tag s `elem` [Th, Td] -> row (bare Tr) >> process input
        | tag s `elem` [Caption, Col, Colgroup, Tbody, Tfoot, Thead] -> do
            open <- isAnyInTableScope sections
            when open (leave >> process input)
    End t _
        | t `member` sections -> do
            open <- isInTableScope t
            when open leave
        | t == Table -> do
            open <- isAnyInTableScope sections
            when open (leave >> process input)
        | t `elem` [Body, Caption, Col, Colgroup, Html, Td, Th, Tr] -> pure ()
    _ -> inTable input
  where
    clearToBody = popTo (tags [Tbody, Tfoot, Thead, Template])
    row s = clearToBody >> insertHtml_ s >> switchTo InRow
    leave = clearToBody >> pop >> switchTo InTable

sections :: TagSet
sections = tags [Tbody, Tfoot, Thead]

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
        | t `member` sections -> do
            open <- isInTableScope t
            when open (leave (process input))
        | t `elem` [Body, Caption, Col, Colgroup, Html, Td, Th] -> pure ()
    _ -> inTable input
  where
    clearToRow = popTo (tags [Tr, Template])
    leave next = do
        open <- isInTableScope Tr
        when open do
            clearToRow
            pop
            switchTo InTableBody
            next

inCell :: Input -> Build s ()
inCell input = case input of
    Start s | tag s `member` tableParts -> close (tags [Td, Th]) >> process input
    End t _
        | t `elem` [Td, Th] -> do
            open <- isInTableScope t
            when open (close (tags [t]))
        | t `elem` [Body, Caption, Col, Colgroup, Html] -> pure ()
        | t `elem` [Table, Tbody, Tfoot, Thead, Tr] -> do
            open <- isInTableScope t
            when open (close (tags [Td, Th]) >> process input)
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
        lift (place (Place root Nothing) (KidNode (noteNode m)))
    DoctypeInput _ -> pure ()
    Start s | tag s == Html -> inBody input
    End Html _ -> do
        fragment <- asks (isJust . context)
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
        Frame -> insertVoid s
        Noframes -> inHead input
        _ -> pure ()
    End Frameset _ -> do
        t <- currentTag
        unless (t == Html) do
            pop
            fragment <- asks (isJust . context)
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
    Start s
        | endsForeign (name s) (attributes s) -> leave
        | otherwise -> do
            ns <- elNamespace <$> adjustedCurrent
            insertForeign ns s
    End t n
        | t `elem` [Br, P] -> leave
        | otherwise -> do
            st <- get stack
            if
                | n `S.member` closableForeign st -> popThroughThe ((== n) . lowerCase . elName)
                | isJust (under st) -> process input
                | otherwise -> pure ()
    _ -> pure ()
  where
    leave = popWhileForeign >> process input
    popWhileForeign = do
        e <- current
        unless (elNamespace e == HTML || elTag e `elem` [HtmlPoint, MathTextPoint]) (pop >> popWhileForeign)
