{-# LANGUAGE TemplateHaskell #-}

{- | The document type declaration: its external identifier and the
internal subset, whose entity and attribute-list declarations go into the
parser environment. Only well-formedness is checked; nothing is fetched.
-}
module Text.XML.Fast.Internal.DTD (
    doctypeDecl,
    subsetNames,
) where

import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.List qualified as List
import Data.Map.Strict qualified as M
import FlatParse.Stateful hiding (Parser)

import Text.XML.Fast.Internal.Lexer
import Text.XML.Fast.Types

-- | After @<!DOCTYPE@.
doctypeDecl :: Bool -> Env -> P (Doctype, Env)
doctypeDecl standalone env0 = do
    requireSpace
    n <- name
    ext <-
        ( do
            space1
            lookahead ($(string "SYSTEM") <|> $(string "PUBLIC"))
            Just <$> externalID False
        )
            <|> pure Nothing
    skipSpaces
    c <- peekByte
    (subset, env1) <-
        if c == 0x5B
            then do
                skipBytes 1
                let st0 = (newState (declsOf env0)){dtdStandalone = standalone, dtdExternal = ext /= Nothing}
                (raw, st) <- withByteString (intSubset st0) (\st raw -> pure (raw, st))
                expect $(char ']') "']' at end of internal subset"
                skipSpaces
                pure (Just raw, (withDecls (dtdDecls st) env0){envLaxUndeclared = dtdSawPERef st})
            else pure (Nothing, env0)
    expect $(char '>') "'>' at end of document type declaration"
    let lax = not standalone && (envLaxUndeclared env1 || ext /= Nothing)
        env2 =
            if optProcessDoctype (envOpts env0)
                then env1{envLaxUndeclared = lax}
                else env0
    pure (Doctype n ext subset, env2)

{- | The declaration tables of an 'Env': all that the internal subset
changes. Kept apart from the rest of the environment so that the DTD code
cannot replace the state of entity expansion along with the declarations
(see 'withDeclarations').
-}
data Decls = Decls
    { declEntities :: M.Map B.ByteString Entity
    , declParams :: M.Map B.ByteString Entity
    , declAttLists :: M.Map B.ByteString AttList
    }

declsOf :: Env -> Decls
declsOf env = Decls (envEntities env) (envParams env) (envAttLists env)

-- | The environment with these declarations, and everything else from it.
withDecls :: Decls -> Env -> Env
withDecls d env = env{envEntities = declEntities d, envParams = declParams d, envAttLists = declAttLists d}

-- | Accumulated state while processing the internal subset.
data DtdState = DtdState
    { dtdDecls :: Decls
    -- ^ the declarations read so far
    , dtdProcess :: Bool
    {- ^ becomes False after a reference to a parameter entity that was not
    read, unless the document is standalone; later entity and
    attribute-list declarations are then ignored (XML 1.0 §5.1)
    -}
    , dtdSawPERef :: Bool
    , dtdStandalone :: Bool
    -- ^ the XML declaration says @standalone="yes"@
    , dtdExternal :: Bool
    -- ^ the document type declaration names an external subset
    , dtdNotations :: [B.ByteString]
    {- ^ notation names, declared or used (@NDATA@, @NOTATION@ attribute
    types), and the names of entity declarations that were ignored, for
    the namespace checks
    -}
    , dtdTargets :: [B.ByteString]
    -- ^ targets of the processing instructions in the subset
    }

-- | The state before the first declaration, with these declarations.
newState :: Decls -> DtdState
newState d = DtdState d True False False False [] []

{- | Whether a reference to an undeclared entity is skipped rather than an
error, as in 'envLaxUndeclared', at this point of the subset: there may
be declarations we did not read, and the document is not standalone.
-}
laxHere :: DtdState -> Bool
laxHere st = not (dtdStandalone st) && (dtdExternal st || dtdSawPERef st)

-- | Markup declarations until @]@ (not consumed) or end of input.
intSubset :: DtdState -> P DtdState
intSubset st = do
    skipSpaces
    c <- peekByte
    case c of
        0x5D -> pure st
        -1 -> pure st
        0x25 -> do
            skipBytes 1
            n <- name
            expect $(char ';') "';' after parameter entity reference"
            st <- pure st{dtdSawPERef = True}
            case M.lookup n (declParams (dtdDecls st)) of
                Just (InternalEntity t _) | dtdProcess st -> do
                    -- '%' keeps parameter and general entities apart in the
                    -- recursion check: their names are separate
                    st' <- withDeclarations st (withEntityText ("%" <> n) t (intSubset st))
                    intSubset st'
                Just _ -> intSubset (unread st)
                Nothing -> intSubset (unread st)
        _ -> do
            st' <- withDeclarations st (markupDecl st)
            intSubset st'
  where
    -- after a parameter entity reference that was not read: §5.1
    unread s = s{dtdProcess = dtdProcess s && dtdStandalone s}

{- | Run a parser with the declarations read so far. Only the declaration
tables change: the state of entity expansion (which entities are being
expanded, whether the input is replacement text) stays the current one,
so that a parameter entity cannot recurse unnoticed. 'DtdState' holds
'Decls', not an 'Env', so there is no other environment to switch to.
-}
withDeclarations :: DtdState -> P a -> P a
withDeclarations st p = local (withDecls (dtdDecls st)) p

markupDecl :: DtdState -> P DtdState
markupDecl st =
    $( switch
        [|
            case _ of
                "<!--" -> comment >> pure st
                "<?" -> instruction >>= \i -> pure st{dtdTargets = piTarget i : dtdTargets st}
                "<!ENTITY" -> entityDecl st
                "<!ATTLIST" -> attlistDecl st
                "<!ELEMENT" -> elementDecl >> pure st
                "<!NOTATION" -> notationDecl >>= \n -> pure st{dtdNotations = n : dtdNotations st}
                _ -> failAt "expected a markup declaration in the internal subset"
            |]
     )

endDecl :: P ()
endDecl = skipSpaces >> expect $(char '>') "'>' at end of declaration"

{- | @SYSTEM "..."@ or @PUBLIC "..." "..."@. With @allowPublicOnly@ (notations)
the system literal after a public identifier is optional.
-}
externalID :: Bool -> P ExternalID
externalID allowPublicOnly =
    ($(string "SYSTEM") >> requireSpace >> SystemID <$> quotedRaw)
        <|> ( $(string "PUBLIC") >> requireSpace >> do
                pub <- quoted (BC.all isPubid) "public identifier"
                if allowPublicOnly
                    then
                        ( do
                            space1
                            q <- peekByte
                            if q == 0x22 || q == 0x27 then PublicID pub <$> quotedRaw else pure (PublicID pub "")
                        )
                            <|> pure (PublicID pub "")
                    else requireSpace >> PublicID pub <$> quotedRaw
            )
        <|> failAt "expected 'SYSTEM' or 'PUBLIC'"
  where
    isPubid c =
        c == ' '
            || c == '\r'
            || c == '\n'
            || (c >= 'a' && c <= 'z')
            || (c >= 'A' && c <= 'Z')
            || (c >= '0' && c <= '9')
            || c `elem` ("-'()+,./:=?;!*#@$_%" :: String)

{- | Whether replacement text can be inserted as character data without
parsing it: no markup, no references, and no @]]>@ (which character data
may not contain).
-}
isPlainText :: B.ByteString -> Bool
isPlainText v = B.notElem 0x3C v && B.notElem 0x26 v && not ("]]>" `B.isInfixOf` v)

-- | After @<!ENTITY@.
entityDecl :: DtdState -> P DtdState
entityDecl st = do
    requireSpace
    isPE <- ($(char '%') >> requireSpace >> pure True) <|> pure False
    n <- name
    requireSpace
    q <- peekByte
    (ent, notation) <-
        if q == 0x22 || q == 0x27
            then do
                v <- entityValue
                pure (InternalEntity v (isPlainText v), Nothing)
            else do
                _ <- externalID False
                ndata <-
                    if isPE
                        then pure Nothing
                        else
                            (do space1; $(string "NDATA"); requireSpace; Just <$> name) <|> pure Nothing
                pure (maybe ExternalEntity (const UnparsedEntity) ndata, ndata)
    endDecl
    let withNotation = st{dtdNotations = maybe id (:) notation (dtdNotations st)}
    if not (dtdProcess st)
        then -- not declared, but its name must still meet the namespace constraints
            pure withNotation{dtdNotations = n : dtdNotations withNotation}
        else do
            let d = dtdDecls st
                -- the first declaration of an entity is binding
                ins = M.insertWith (\_ old -> old) n ent
            pure
                withNotation
                    { dtdDecls =
                        if isPE
                            then d{declParams = ins (declParams d)}
                            else d{declEntities = ins (declEntities d)}
                    }

{- | A quoted entity value: character references are expanded, general entity
references are kept (checked for syntax), parameter entity references are
rejected (not allowed inside declarations in the internal subset).
-}
entityValue :: P B.ByteString
entityValue = do
    q <- peekByte
    skipBytes 1
    go q []
  where
    go q acc = do
        chunk <- byteStringOf (scan q)
        let !acc' = if B.null chunk then acc else chunk : acc
        c <- peekByte
        case c of
            _ | c == q -> skipBytes 1 >> pure (B.concat (reverse acc'))
            0x26 -> do
                n <- peekByteAt 1
                if n == 0x23
                    then do
                        skipBytes 2
                        code <- charRef
                        go q (encodeChar code : acc')
                    else do
                        -- general entity references, the predefined ones included,
                        -- are bypassed: kept verbatim for expansion at use
                        raw <- byteStringOf do
                            skipBytes 1
                            _ <- name
                            expect $(char ';') "';' after entity reference"
                        go q (raw : acc')
            0x25 -> failAt "parameter entity references are not allowed within markup declarations in the internal subset"
            0x0D -> do
                lf <- lineEnd
                go q (encodeChar lf : acc')
            -1 -> failAt "unterminated entity value"
            _ -> illegalChar c
    scan q = do
        c <- peekByte
        if c == q || c == 0x26 || c == 0x25 || c == 0x0D || c < 0
            then pure ()
            else
                if c == 0xEF
                    then checkEF >> scan q
                    else
                        if c < 0x20 && c /= 0x09 && c /= 0x0A
                            then pure ()
                            else skipBytes 1 >> scan q

-- | After @<!ATTLIST@.
attlistDecl :: DtdState -> P DtdState
attlistDecl st = do
    requireSpace
    ename <- name
    (defs, notations) <- go [] []
    let withNotations = st{dtdNotations = notations ++ dtdNotations st}
    if not (dtdProcess st)
        then pure withNotations
        else do
            let d = dtdDecls st
                existing = M.findWithDefault emptyAttList ename (declAttLists d)
                -- the first declaration of an attribute is binding
                !merged = List.foldl' (flip addAttDef) existing defs
            pure withNotations{dtdDecls = d{declAttLists = M.insert ename merged (declAttLists d)}}
  where
    -- after the element name or a definition: '>', or whitespace and then
    -- '>' or another definition
    -- also collects the notation names of NOTATION types
    go acc notations = do
        let done = skipBytes 1 >> pure (reverse acc, notations)
        c <- peekByte
        if c == 0x3E
            then done
            else do
                requireSpace
                c' <- peekByte
                if c' == 0x3E
                    then done
                    else do
                        n <- name
                        requireSpace
                        (cdata, used) <- attType
                        requireSpace
                        dflt <- defaultDecl
                        let dflt' = if cdata then dflt else collapseSpaces <$> dflt
                        go (AttDef n cdata dflt' : acc) (used ++ notations)
    -- whether the type is CDATA, and the notations a NOTATION type names
    attType =
        $( switch
            [|
                case _ of
                    "CDATA" -> pure (True, [])
                    "IDREFS" -> pure (False, [])
                    "IDREF" -> pure (False, [])
                    "ID" -> pure (False, [])
                    "ENTITY" -> pure (False, [])
                    "ENTITIES" -> pure (False, [])
                    "NMTOKENS" -> pure (False, [])
                    "NMTOKEN" -> pure (False, [])
                    "NOTATION" -> do
                        requireSpace
                        expect $(char '(') "'('"
                        ns <- enumeration name
                        pure (False, ns)
                    "(" -> enumeration nmtoken >> pure (False, [])
                    _ -> failAt "expected an attribute type"
                |]
         )
    -- after '(': items separated by '|', then ')'
    enumeration item = do
        skipSpaces
        first <- item
        let more acc = do
                skipSpaces
                ($(char '|') >> skipSpaces >> item >>= \i -> more (i : acc))
                    <|> (expect $(char ')') "')' or '|' in enumeration" >> pure (reverse acc))
        more [first]
    defaultDecl =
        ($(string "#REQUIRED") >> pure Nothing)
            <|> ($(string "#IMPLIED") >> pure Nothing)
            <|> ($(string "#FIXED") >> requireSpace >> Just <$> defaultValue)
            <|> (Just <$> defaultValue)
    -- a reference to an entity that may be declared where we did not read
    -- is skipped, as in content
    defaultValue = local (\e -> e{envLaxUndeclared = laxHere st}) attValue

-- | After @<!ELEMENT@.
elementDecl :: P ()
elementDecl = do
    requireSpace
    _ <- name
    requireSpace
    ($(string "EMPTY") <|> $(string "ANY") <|> contentModel)
    endDecl
  where
    contentModel = do
        expect $(char '(') "'(', 'EMPTY' or 'ANY' in element declaration"
        skipSpaces
        ($(string "#PCDATA") >> mixed) <|> (children >> occurrence)
    mixed = do
        skipSpaces
        ($(char ')') >> (($(char '*')) <|> pure ()))
            <|> ( do
                    let names = do
                            skipSpaces
                            ($(char '|') >> skipSpaces >> name >> names)
                                <|> expect $(string ")*") "')*' after mixed content names"
                    names
                )
    -- after '(' and spaces: the rest of a choice or sequence
    children = do
        cp
        skipSpaces
        c <- peekByte
        case c of
            0x29 -> skipBytes 1
            0x7C -> sepBy 0x7C
            0x2C -> sepBy 0x2C
            _ -> failAt "expected ')', '|' or ',' in content model"
    sepBy sep = do
        skipBytes 1
        skipSpaces
        cp
        skipSpaces
        c <- peekByte
        if c == sep
            then sepBy sep
            else
                if c == 0x29
                    then skipBytes 1
                    else failAt "inconsistent or missing separator in content model"
    cp = do
        c <- peekByte
        if c == 0x28
            then skipBytes 1 >> skipSpaces >> children
            else () <$ name
        occurrence
    occurrence = $(char '?') <|> $(char '*') <|> $(char '+') <|> pure ()

-- | After @<!NOTATION@.
notationDecl :: P B.ByteString
notationDecl = do
    requireSpace
    n <- name
    requireSpace
    _ <- externalID True
    endDecl
    pure n

{- | The names declared in an internal subset (as kept in
'doctypeInternalSubset'), for the namespace checks: the general and
parameter entities and notations, and the targets of the processing
instructions. The subset is parsed again, with the given options (entity
expansion limits included); an error is returned as such, not as an
empty result.
-}
subsetNames :: ParseOptions -> B.ByteString -> Either String ([B.ByteString], [B.ByteString])
subsetNames opts raw =
    case runParser (intSubset (newState (declsOf env0))) env0 0 raw of
        OK st _ _ ->
            Right
                ( M.keys (declEntities (dtdDecls st)) ++ M.keys (declParams (dtdDecls st)) ++ dtdNotations st
                , dtdTargets st
                )
        Err (PErr _ msg) -> Left msg
        Fail -> Left "malformed internal subset"
  where
    env0 = initialEnv opts (B.length raw)
