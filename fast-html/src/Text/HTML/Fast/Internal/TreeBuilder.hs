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
import Control.Monad.Trans.Reader (ReaderT (..), asks)
import Data.ByteString qualified as B
import Data.Foldable (for_)
import Data.Maybe (fromMaybe)
import Data.Primitive.MutVar
import Data.Primitive.PrimArray
import Data.Traversable (for)
import FlatParse.Stateful (ParserST, liftST, runParserST)

import Text.HTML.Fast.Internal.Build
import Text.HTML.Fast.Internal.Chars (isSpace, lowerCase, replaceNul)
import Text.HTML.Fast.Foreign
import Text.HTML.Fast.Internal.Formatting
import Text.HTML.Fast.Internal.Lexer
import Text.HTML.Fast.Internal.Options (Context (..), ParseOptions (..))
import Text.HTML.Fast.Internal.Output
import Text.HTML.Fast.Internal.Quirks (isQuirky)
import Text.HTML.Fast.Internal.Stack hiding (pop, push)
import Text.HTML.Fast.Internal.Stack qualified as Stack
import Text.HTML.Fast.Internal.Tag
import Text.HTML.Fast.Internal.Tree
import Text.XML.Fast.Types (Attribute (..), Doctype (Doctype), ExternalID (..), Instruction (..), Misc (..), Prolog (..))

--------------------------------------------------------------------------------
-- Running it

-- | The input is that of 'Text.HTML.Fast.Tokenizer.preprocess'.
buildDocument :: Output a -> ParseOptions -> B.ByteString -> a
buildDocument (Output result) opts s = runST do
    t <- newTree s
    env <- newEnv opts t none
    parseWith env s
    runReaderT omitImplied env
    o <- readMutVar (outside env)
    let prolog = Prolog Nothing (reverse (beforeDoctype o)) (theDoctype o) (reverse (beforeRoot o))
    result t (rootElement env) prolog (reverse (afterRoot o))

-- | The content of this element. It comes in an @html@ element.
buildFragment :: Output a -> ParseOptions -> Context -> B.ByteString -> a
buildFragment (Output result) opts ctxName s = runST do
    t <- newTree s
    a <- atomFor t (Raw False n)
    ctx <- newElement t a
    let kind = if ns == HTML then tagOf a else foreignTag ns n []
    setKind t ctx ns kind a
    env <- newEnv opts t ctx
    flip runReaderT env do
        when (kind == Template) (setRef templateModes [InTemplate])
        when (kind == Form) (put formElement ctx)
        when (ns == HTML) (setRef textOnly (withoutEnd <$> textMode (optScripting opts) kind))
        resetInsertionMode
    parseWith env s
    runReaderT omitImplied env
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

newEnv :: ParseOptions -> Tree s -> El -> ST s (Env s)
newEnv opts t ctx = do
    root <- newElement t (atomOf Html)
    st <- newStack
    Stack.push t st (Open root (htmlKey (atomOf Html)))
    fs <- newPrimArray 11
    setPrimArray fs 0 11 0
    env <-
        Env opts (if optXhtml opts then ForeignMarkup else Markup) t st root ctx fs
            <$> newMutVar []
            <*> newMutVar noFormatting
            <*> newMutVar Nothing
            <*> newMutVar (Outside [] Nothing [] [] [])
    flip runReaderT env do
        switchTo Initial
        for_ [bodyElement, headElement, formElement] (`put` none)
        put framesetOk True
    pure env

-- | For 'optOmitImplied', after all else.
omitImplied :: Build s ()
omitImplied = do
    getRef outside >>= mapM_ (\e -> inTree (`unwrap` e)) . leftOut
    omit <- asks (optOmitImplied . options)
    noTag <- get bodyImplied
    when (omit && noTag) do
        body <- get bodyElement
        with body \e -> inTree (`unwrap` e)

-- | Read all of the input. The parser and the rules run in turns, a token at a time.
parseWith :: Env s -> B.ByteString -> ST s ()
parseWith env s = () <$ runParserST (run env) () 0 s

run :: Env s -> ParserST s () () ()
run env = go
  where
    build act = liftST (runReaderT act env)
    go = do
        mode <- build inputMode
        lexeme mode >>= \case
            StartOf n -> do
                e <- build (inTree (`newElementFor` n))
                let add _ a v = let !a' = rawName a; !v' = rawValue v in build (inTree \t -> addAttribute t e a' v')
                attributesWith add () >>= \case
                    Attributes _ closing -> do
                        build (inTree (`dropRepeats` e))
                        t <- build (tagAt e)
                        if closing then build (selfClosed t e) >> go else next (Start (StartTag t e False))
                    Unfinished -> finish
            EndOf n ->
                attributesWith (\_ _ _ -> pure ()) () >>= \case
                    Attributes _ _ -> do
                        a <- build (inTree (`existingAtom` n))
                        next (End (tagOf a) a)
                    Unfinished -> finish
            Characters x -> do
                skip <- build (get skipNewline)
                let x' = if skip then fromMaybe x (B.stripPrefix "\n" x) else x
                if B.null x' then build (put skipNewline False) >> go else next (Chars x')
            CommentOf x -> next (Note (MiscComment x))
            InstructionOf target x -> next (Note (MiscInstruction (Instruction target x)))
            DoctypeOf d -> next (DoctypeInput d)
            InputEnd -> finish
    next input = build (put skipNewline False >> dispatch input) >> go
    finish = build (dispatch EndOfFile)

{- | For 'optXhtml': the end tag of an element that has none, unless it is one
that is never open, such as a @br@, or was ignored.
-}
selfClosed :: Tag -> El -> Build s ()
selfClosed t e = do
    put skipNewline False
    dispatch (Start (StartTag t e True))
    xhtml <- asks (optXhtml . options)
    open <- isOpen e
    when (xhtml && open) do
        name <- inTree (`elName` e)
        dispatch (End t name)
        -- after a plaintext, which no end tag can end in HTML
        setRef textOnly Nothing
        put skipNewline False
{-# NOINLINE selfClosed #-}

inputMode :: Build s Mode
inputMode =
    getRef textOnly >>= \case
        Just mode -> pure mode
        Nothing -> do
            ns <- namespaceOf =<< adjustedCurrent
            if ns == HTML then asks htmlMarkup else pure ForeignMarkup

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
        may <- mayCopy
        if may
            then do
                new <- for old \e -> do
                    e' <- copyOf e
                    insertElement e'
                    pure e'
                modify formatting (reopened new)
            else for_ old (modify formatting . delete)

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
                                may <- mayCopy
                                if may
                                    then adopt e at (reverse between) block deeper >> go (count - 1)
                                    else close e at
                            _ -> close e at
    close e at = popFrom at >> modify formatting (delete e)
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
    new <- copyOf e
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
                    new <- copyOf x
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
    Chars t -> withoutSpace t (start =<< impliedTag Head) process
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s)
        | tag s == Html -> inBody input
        | tag s == Head -> start s
    End t _ | t `notElem` [Head, Body, Html, Br] -> pure ()
    input -> (start =<< impliedTag Head) >> process input
  where
    start s = do
        put headElement =<< insertHtml s
        switchTo InHead

inHead :: Input -> Build s ()
inHead = \case
    Chars t -> spaceThen t leave
    Note m -> insertNote m
    DoctypeInput _ -> pure ()
    input@(Start s)
        | tag s == Html -> inBody input
        | tag s `elem` [Base, Basefont, Bgsound, Link, Meta] -> insertVoid (element s)
        | tag s `elem` [Title, Noframes, Style, Script] -> insertTextOnly s
        | tag s == Noscript -> do
            scripts <- asks scripting
            if scripts then insertTextOnly s else insertHtml_ s >> switchTo InHeadNoscript
        | tag s == Template -> do
            insertHtml_ s
            modify formatting pushMarker
            notFramesetOk
            switchTo InTemplate
            modify templateModes (InTemplate :)
        | tag s == Head -> pure ()
        | otherwise -> leave >> process input
    input@(End t _)
        | t == Head -> leave
        | t `elem` [Body, Html, Br] -> leave >> process input
        | t == Template -> do
            whenM isTemplateOpen do
                generateImpliedEndTags endImpliedThoroughly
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
            with h (pushEl)
            inHead input
            with h removeEl
        | tag s == Head -> pure ()
    input@(End t _)
        | t == Template -> inHead input
        | t `notElem` [Body, Html, Br] -> pure ()
    input -> noBody >> process input
  where
    noBody = (body =<< bare Body) >> put framesetOk True >> put bodyImplied True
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
            put bodyImplied False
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
        whenM (isInScope Button) do
            generateImpliedEndTags endImplied
            popThrough [Button]
        ordinary
        notFramesetOk
    | is A = do
        active <- lastWith A <$> getRef formatting
        for_ active \a -> do
            adoptionAgency A
            modify formatting (delete a)
            whenM (isOpen a) (removeEl a)
        insertFormatting s
    | is Nobr = do
        reconstruct
        whenM (isInScope Nobr) (adoptionAgency Nobr)
        insertFormatting s
    | among formattingTags = insertFormatting s
    | among (tags [Applet, Marquee, Object]) = do
        ordinary
        modify formatting pushMarker
        notFramesetOk
    | is Table = do
        unlessM (get quirks) closeP
        insertHtml_ s
        notFramesetOk
        switchTo InTable
    | among (tags [Area, Br, Embed, Img, Keygen, Wbr]) = void
    | is Input = unlessInSelect do
        _ <- closeSelect
        reconstruct
        insertVoid (element s)
        unlessM (isHidden s) notFramesetOk
    | among (tags [Param, Source, Track]) = insertVoid (element s)
    | is Hr = do
        closeP
        whenM (isInScope Select) (generateImpliedEndTags endImplied)
        insertVoid (element s)
        notFramesetOk
    | is Image = do
        inTree \t -> setKind t (element s) HTML Img (atomOf Img)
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
    | is Select = unlessInSelect (unlessM closeSelect (ordinary >> notFramesetOk))
    | among (tags [Option, Optgroup]) = do
        select <- isInScope Select
        t <- currentTag
        if
            | select -> generateImpliedEndTags (if is Option then except Optgroup else endImplied)
            | t == Option -> pop
            | otherwise -> pure ()
        ordinary
    | among (tags [Rb, Rtc]) = inRuby endImplied
    | among (tags [Rp, Rt]) = inRuby (except Rtc)
    | is Math = reconstruct >> insertForeign MathML s
    | is Svg = reconstruct >> insertForeign SVG s
    | among (tags [Caption, Col, Colgroup, Frame, Head, Tbody, Td, Tfoot, Th, Thead, Tr]) = do
        keep <- asks (optStrayCells . options)
        when keep (for_ (strayPart (tag s)) (startStray s))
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
        whenM (isInScope Ruby) (generateImpliedEndTags ts)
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
        whenM (isInScope Body) do
            switchTo AfterBody
            when (t == Html) (process (End t n))
    | t `member` closedInScope = whenM (isInScope t) (close endImplied [t])
    | t == Form = do
        template <- inTemplateContents
        if template
            then whenM (isInScope Form) (close endImplied [Form])
            else do
                form <- get formElement
                put formElement none
                with form \e -> do
                    at <- inTree (`position` e)
                    start <- onStack (`bound` Scope)
                    when (at >= start) do
                        generateImpliedEndTags endImplied
                        removeEl e
    | t == P = do
        unlessM isPInButtonScope (insertHtml_ =<< bare P)
        closeP
    | t == Li = whenM (isInListItemScope Li) (close (except Li) [Li])
    | t `elem` [Dd, Dt] = whenM (isInScope t) (close (except t) [t])
    | t `member` headingSet = whenM (isAnyInScope headings) (close endImplied headings)
    | t `member` formattingTags = adoptionAgency t
    | t `elem` [Applet, Marquee, Object] = do
        whenM (isInScope t) do
            close endImplied [t]
            modify formatting clearToMarker
    | t == Br = startInBody =<< bare Br
    | t `member` tableParts = unlessM (maybe (pure False) closeStray (strayPart t)) (anyOtherEndTag n)
    | otherwise = anyOtherEndTag n
  where
    close ends ts = generateImpliedEndTags ends >> popThrough ts

-- | For 'optStrayCells': the parts of a table, each of which can be in the next.
data StrayPart = Cell | Row | RowGroup
    deriving (Eq, Enum)

strayPart :: Tag -> Maybe StrayPart
strayPart t
    | t `elem` [Td, Th] = Just Cell
    | t `elem` [Tr, Caption] = Just Row
    | t `elem` sections = Just RowGroup
    | otherwise = Nothing

-- | One of its own, as the rules for tables look for a @td@ by its key, and must not find this.
strayKey :: StrayPart -> Key
strayKey = htmlKey . knownAtom . \case
    Cell -> "0cell"
    Row -> "0row"
    RowGroup -> "0group"

startStray :: StartTag -> StrayPart -> Build s ()
startStray s part = do
    _ <- closeStray part
    closeP
    let e = element s
    inTree \t -> setKind t e HTML Stray (atomOf (tag s))
    insertVoid e
    pushOpen (Open e (strayKey part))

-- | Close this part and those that can be in it, and tell whether any was open.
closeStray :: StrayPart -> Build s Bool
closeStray = fmap or . traverse closeOne . enumFromTo Cell

closeOne :: StrayPart -> Build s Bool
closeOne part = do
    at <- onStack (`lastOpen` strayKey part)
    start <- onStack (`bound` Scope)
    let open = at > max 0 start
    when open do
        e <- openEl <$> onStack (`openAt` at)
        popFrom at
        -- what is bold in one cell is not in the next
        modify formatting (deleteAfter e)
    pure open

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
    Start s
        | tag s == Caption -> do
            clearToTable
            modify formatting pushMarker
            insertHtml_ s
            switchTo InCaption
        | tag s == Colgroup -> columnGroup s
        | tag s == Col -> (columnGroup =<< impliedTag Colgroup) >> process input
        | tag s `elem` sections -> section s
        | tag s `elem` [Td, Th, Tr] -> (section =<< impliedTag Tbody) >> process input
        | tag s == Table -> closeTable (process input)
        | tag s `elem` [Style, Script, Template] -> inHead input
        | tag s == Input -> do
            hidden <- isHidden s
            if hidden then insertVoid (element s) else anythingElse
        | tag s == Form -> do
            template <- inTemplateContents
            form <- get formElement
            when (template || form == none) do
                e <- insertHtml s
                unless template (put formElement e)
                pop
        | otherwise -> anythingElse
    End t _
        | t == Table -> closeTable (pure ())
        | t == Template -> inHead input
        | t `elem` [Body, Caption, Col, Colgroup, Html, Tbody, Td, Tfoot, Th, Thead, Tr] -> pure ()
        | otherwise -> anythingElse
  where
    clearToTable = popTo [Table, Template]
    columnGroup s = clearToTable >> insertHtml_ s >> switchTo InColumnGroup
    section s = clearToTable >> insertHtml_ s >> switchTo InTableBody
    closeTable next = do
        whenM (isInTableScope Table) do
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
        whenM (isInTableScope Caption) do
            generateImpliedEndTags endImplied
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
        | tag s `elem` [Th, Td] -> (row =<< impliedTag Tr) >> process input
        | tag s `elem` [Caption, Col, Colgroup, Tbody, Tfoot, Thead] ->
            whenM (isAnyInTableScope sections) (leave >> process input)
    End t _
        | t `elem` sections -> whenM (isInTableScope t) leave
        | t == Table -> whenM (isAnyInTableScope sections) (leave >> process input)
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
        | t `elem` sections -> whenM (isInTableScope t) (leave (process input))
        | t `elem` [Body, Caption, Col, Colgroup, Html, Td, Th] -> pure ()
    _ -> inTable input
  where
    clearToRow = popTo [Tr, Template]
    leave next = do
        whenM (isInTableScope Tr) do
            clearToRow
            pop
            switchTo InTableBody
            next

inCell :: Input -> Build s ()
inCell input = case input of
    Start s | tag s `member` tableParts -> close [Td, Th] >> process input
    End t _
        | t `elem` [Td, Th] -> whenM (isInTableScope t) (close [t])
        | t `elem` [Body, Caption, Col, Colgroup, Html] -> pure ()
        | t `elem` [Table, Tbody, Tfoot, Thead, Tr] -> whenM (isInTableScope t) (close [Td, Th] >> process input)
    _ -> inBody input
  where
    close ts = do
        generateImpliedEndTags endImplied
        popThrough ts
        modify formatting clearToMarker
        switchTo InRow

inTemplate :: Input -> Build s ()
inTemplate input = case input of
    Start s
        | tag s `member` headContent -> inHead input
        | otherwise -> do
            let mode
                    | tag s `elem` Caption : Colgroup : sections = InTable
                    | tag s == Col = InColumnGroup
                    | tag s == Tr = InTableBody
                    | tag s `elem` [Td, Th] = InRow
                    | otherwise = InBody
            modify templateModes ((mode :) . drop 1)
            switchTo mode
            process input
    End t _ -> when (t == Template) (inHead input)
    EndOfFile -> whenM isTemplateOpen (closeTemplate >> process EndOfFile)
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
    End Html _ -> unlessM isFragment (switchTo AfterAfterBody)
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
        ends <-
            if tag s == Font
                then any ((`elem` ["color", "face", "size"]) . attrName) <$> attributes s
                else pure (tag s `member` htmlOnly)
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
