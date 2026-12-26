{- | The parser type shared by the three front ends, its environment and
errors, and the bookkeeping of entity expansion: recursion and depth
checks, and the expansion counter (flatparse's 'Int' state), which counts
the bytes of replacement text inserted so far against 'envExpansionLimit'.
-}
module Text.XML.Fast.Internal.Monad (
    -- * Parser type
    P,
    PErr (..),
    Env (..),
    Entity (..),
    AttDef (..),
    AttList (..),
    emptyAttList,
    addAttDef,
    initialEnv,
    expansionLimit,
    failAt,
    expect,
    runTop,
    runTopIO,
    mkError,

    -- * Entity expansion
    lookupGeneral,
    withEntityText,
    enterEntity,
    entityEnd,
    entityResult,
    countExpansion,
    countDefaults,
) where

import Control.Monad (when)
import Data.Bits ((.&.))
import Data.ByteString qualified as B
import Data.ByteString.Char8 qualified as BC
import Data.Map.Strict qualified as M
import Data.Sequence qualified as Seq
import FlatParse.Stateful hiding (Parser)
import FlatParse.Stateful qualified as FP

import Text.XML.Fast.Types

-- | Errors carry the flatparse position (distance from the end of the buffer).
data PErr = PErr Int String

{- | The parser type, polymorphic in flatparse's state token so the same
lexer serves the pure front ends and the ST-based compact builder.
-}
type P a = forall st. FP.ParserT st Env PErr a

data Entity
    = {- | replacement text; 'True' if it contains no markup or references and
      can be inserted verbatim
      -}
      InternalEntity B.ByteString Bool
    | ExternalEntity
    | UnparsedEntity

data AttDef = AttDef
    { adName :: B.ByteString
    , adCData :: Bool
    , adDefault :: (Maybe B.ByteString)
    }

-- | The attributes declared for one element type.
data AttList = AttList
    { alDefs :: M.Map B.ByteString AttDef
    -- ^ by name (the first declaration of an attribute is binding)
    , alDefaults :: Seq.Seq Attribute
    -- ^ the attributes with a default value, in the order declared
    , alDefaultBytes :: Int
    -- ^ the bytes of 'alDefaults', names and values
    , alNormalise :: Bool
    -- ^ some attribute is not CDATA, so its value is normalised further
    }

emptyAttList :: AttList
emptyAttList = AttList M.empty Seq.empty 0 False

-- | Declare one more attribute, unless it is declared already.
addAttDef :: AttDef -> AttList -> AttList
addAttDef d al
    | M.member (adName d) (alDefs al) = al
    | otherwise =
        AttList
            { alDefs = M.insert (adName d) d (alDefs al)
            , alDefaults = maybe (alDefaults al) ((alDefaults al Seq.|>) . Attribute (adName d)) (adDefault d)
            , alDefaultBytes = alDefaultBytes al + maybe 0 (\v -> B.length (adName d) + B.length v) (adDefault d)
            , alNormalise = alNormalise al || not (adCData d)
            }

data Env = Env
    { envEntities :: (M.Map B.ByteString Entity)
    , envParams :: (M.Map B.ByteString Entity)
    , envAttLists :: (M.Map B.ByteString AttList)
    , envActive :: [B.ByteString]
    -- ^ entities currently being expanded (recursion detection)
    , envInEntity :: Bool
    {- ^ the input is entity replacement text, which was normalised when it
    was declared: a CR in it is a character reference's, and is kept. This
    is about the buffer being read, not the content loop: an element nested
    in replacement text is parsed by an ordinary element loop, still with
    this set (compare the @entityBody@ argument of the content loops)
    -}
    , envLaxUndeclared :: Bool
    {- ^ the DTD has declarations we did not read (an external subset or
    parameter entity references) and the document is not standalone: a
    reference to an undeclared entity is then not a well-formedness error
    (§4.1, WFC: Entity Declared) and is skipped
    -}
    , envOpts :: ParseOptions
    , envExpansionLimit :: Int
    -- ^ the bytes that may be expanded in this document (see 'optEntityExpansionLimit')
    , envPlain :: M.Map B.ByteString B.ByteString
    {- ^ for the compact DOM, which sets it after the prolog: the
    replacement text of the entities without markup
    -}
    , envStored :: M.Map (Int, Int) Int
    {- ^ for the compact DOM, which sets it after the prolog: where it
    stored the declared attribute strings that are not slices of the input
    -}
    }

-- | The environment at the start of an input of @len@ bytes.
initialEnv :: ParseOptions -> Int -> Env
initialEnv o len = Env M.empty M.empty M.empty [] False False o (expansionLimit o len) M.empty M.empty

-- | The bytes that may be expanded in an input of @len@ bytes.
expansionLimit :: ParseOptions -> Int -> Int
expansionLimit o len = max (optEntityExpansionLimit o) scaled
  where
    ratio = optEntityExpansionRatio o
    scaled
        | ratio <= 0 = 0
        | len > maxBound `div` ratio = maxBound
        | otherwise = ratio * len

failAt :: String -> P a
failAt msg = do
    Pos p <- getPos
    err (PErr p msg)
{-# NOINLINE failAt #-}

expect :: P () -> String -> P ()
expect p what = p <|> failAt ("expected " ++ what)
{-# INLINE expect #-}

-- | Run a parser over a whole buffer, converting errors to 'XmlError'.
runTop :: FP.Parser Env PErr a -> Env -> B.ByteString -> Either XmlError a
runTop p env bs = case runParser p env 0 bs of
    OK a _ _ -> Right a
    Fail -> Left (mkError bs 0 "malformed document")
    Err (PErr pos msg) -> Left (mkError bs (B.length bs - pos) msg)

-- | 'runTop' for a parser that runs IO actions.
runTopIO :: FP.ParserIO Env PErr a -> Env -> B.ByteString -> IO (Either XmlError a)
runTopIO p env bs =
    FP.runParserIO p env 0 bs >>= \case
        OK a _ _ -> pure (Right a)
        Fail -> pure (Left (mkError bs 0 "malformed document"))
        Err (PErr pos msg) -> pure (Left (mkError bs (B.length bs - pos) msg))

{- | An error at byte offset @off@ of the (UTF-8) input. Lines end at LF,
CR or CRLF, as in XML; columns count characters.
-}
mkError :: B.ByteString -> Int -> String -> XmlError
mkError bs off msg =
    let before = B.take off bs
        -- a CR is a line end of its own unless an LF follows (anywhere: a
        -- CR just before the offset may be followed by an LF at it)
        loneCRs = length [() | i <- B.elemIndices 13 before, B.indexMaybe bs (i + 1) /= Just 10]
        line = BC.count '\n' before + loneCRs + 1
        lastLine = snd (B.breakEnd (\w -> w == 10 || w == 13) before)
        -- count characters, not bytes: skip UTF-8 continuation bytes
        col = B.length (B.filter (\w -> w .&. 0xC0 /= 0x80) lastLine) + 1
     in XmlError off line col msg

--------------------------------------------------------------------------------
-- Entity expansion

{- | Look up a general entity, rejecting undeclared, external and unparsed
entities (which cannot be referenced from content in a non-validating,
non-fetching processor, or at all).

The text of an entity in 'optExtraEntities' comes from the caller, so it is
checked here, where it is used: the strings of a document are turned into
'Data.Text.Text' without checking them again.

Returns @("", True)@ for a skipped undeclared entity (see 'envLaxUndeclared').
-}
lookupGeneral :: B.ByteString -> P (B.ByteString, Bool)
lookupGeneral n = do
    env <- ask
    case M.lookup n (envEntities env) of
        Just (InternalEntity t simple) -> pure (t, simple)
        Nothing
            | Just t <- M.lookup n (optExtraEntities (envOpts env)) ->
                if B.isValidUtf8 t
                    then pure (t, True)
                    else failAt ("the text given for entity '" ++ BC.unpack n ++ "' in optExtraEntities is not valid UTF-8")
            | envLaxUndeclared env -> pure (B.empty, True)
        Just ExternalEntity -> failAt ("reference to external entity '" ++ BC.unpack n ++ "' (external entities are not loaded)")
        Just UnparsedEntity -> failAt ("reference to unparsed entity '" ++ BC.unpack n ++ "'")
        Nothing -> failAt ("undeclared entity '" ++ BC.unpack n ++ "'")

{- | Run a parser over an entity's replacement text, with recursion, depth and
expansion-size checks. The parser must consume the whole text.
-}
withEntityText :: B.ByteString -> B.ByteString -> P a -> P a
withEntityText ename txt p = do
    (env', n') <- enterEntity ename txt
    entityResult ename (runParser (p <* entityEnd) env' n' txt)

{- | The checks and environment for expanding an entity: returns the
environment and expansion counter to parse its replacement text with.
Shared by the pure and the 'ST'-based front ends.
-}
enterEntity :: B.ByteString -> B.ByteString -> P (Env, Int)
enterEntity ename txt = do
    env <- ask
    let active = envActive env
    when (ename `elem` active) $
        failAt ("recursive reference to entity '" ++ BC.unpack ename ++ "'")
    n' <- expansionBudget (B.length txt)
    pure (env{envActive = ename : active, envInEntity = True}, n')

-- | Replacement text must be consumed completely.
entityEnd :: FP.ParserT st Env PErr ()
entityEnd = eof <|> failAt "unexpected content"

-- | Propagate the result of parsing replacement text.
entityResult :: B.ByteString -> Result PErr a -> P a
entityResult ename = \case
    OK a n'' _ -> put n'' >> pure a
    Fail -> failAt ("malformed replacement text in entity '" ++ BC.unpack ename ++ "'")
    Err (PErr _ msg) -> failAt ("in entity '" ++ BC.unpack ename ++ "': " ++ msg)

{- | Count the replacement text of an entity inserted verbatim (one without
markup or references) against the limits. Like 'enterEntity', but there
is no text to parse, so it cannot recurse.
-}
countExpansion :: Int -> P ()
countExpansion k = expansionBudget k >>= put
{-# INLINE countExpansion #-}

{- | Count the attributes added from defaults to one start tag, @k@ bytes,
against the same limit as entity expansion: a few declarations could
otherwise add many attributes to each of many elements.
-}
countDefaults :: Int -> P ()
countDefaults k = do
    env <- ask
    n <- get
    let n' = n + k
    when (n' > envExpansionLimit env) $
        failAt "attributes added from defaults exceed the expansion limit"
    put n'

{- | The limits on expanding one more entity, of @k@ bytes, at the current
nesting: its depth ('optEntityDepthLimit') and the total bytes expanded
('envExpansionLimit'). Returns the new byte count. Both kinds of
expansion go through here, so the two cannot drift apart.
-}
expansionBudget :: Int -> P Int
expansionBudget k = do
    env <- ask
    let opts = envOpts env
    when (length (envActive env) >= optEntityDepthLimit opts) $
        failAt "entity references nested too deeply"
    n <- get
    let n' = n + k
    when (n' > envExpansionLimit env) $
        failAt "entity expansion limit exceeded"
    pure n'
{-# INLINE expansionBudget #-}
