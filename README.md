# fast-xml

A fast, **complete** non-validating XML 1.0 parser for Haskell, built on
[flatparse](https://hackage.haskell.org/package/flatparse).

Most fast Haskell XML parsers get their speed by skipping work: they don't
decode entities, check well-formedness or handle DTDs. fast-xml does all of
that and passes the whole applicable W3C XML Conformance Test Suite. Even
so, its array-backed compact DOM builds a tree faster than xeno, which does
none of that checking, on every input we benchmark, and with a walk of the
tree it is level with or ahead of hexml's C parser. Its ordinary DOM is
20–28× faster than `xml-conduit`.

```haskell
import qualified Data.ByteString as B
import qualified Text.XML.Fast as X

main :: IO ()
main = do
  input <- B.readFile "catalog.xml"
  case X.parse input of
    Left err  -> putStrLn (X.renderError err)        -- "12:7: mismatched end tag: ..."
    Right doc -> mapM_ (B.putStr . X.textContent)
                       (X.descendantsNamed "title" (X.docRoot doc))
```

## Features

* **DOM** (`Text.XML.Fast.Parser`): strict tree of `Element`s and `Node`s.
  Names, attribute values and text are UTF-8 `ByteString`s, and **zero-copy
  slices of the input** whenever no decoding was needed (see
  [Keeping strings after parsing](#keeping-strings-after-parsing)).
* **Compact DOM** (`Text.XML.Fast.Compact`): the whole tree in one unboxed
  `Int` array of offsets into the input, navigated through cheap cursors.
  The garbage collector has almost nothing to trace, which makes this the
  fastest way to get a tree out of a large document. `textT` and
  `textContentT` return `Text` without validating the UTF-8 again, and
  `toElement` converts to the ordinary DOM.
* **SAX fold** (`Text.XML.Fast.SAX`): stream events into an accumulator
  without building a tree. Runs the same checks as the DOM parser. Also with
  callbacks in IO (`Text.XML.Fast.SAX.IO`), and as a fold over selected
  elements, each parsed into an `Element`.
* **Huge files** (`Text.XML.Fast.File`): `mapFile` maps a file into memory
  instead of reading it, so with SAX or `forEachElement` a document of any
  size is parsed in a small, constant heap (see [Huge files](#huge-files)).
* **Full well-formedness checking**: valid UTF-8, legal XML characters
  (including U+FFFE/U+FFFF), XML 1.0 5th-edition `Name` rules (Unicode), tag
  matching, unique attributes, `--` in comments, `]]>` in text, XML
  declaration syntax, DTD syntax.
* **References and entities**: predefined and character references; general
  entities declared in the internal DTD subset, including entities whose
  replacement text contains markup; internal parameter entities; entity
  values with nested references; correct handling of `&#38;#38;`-style
  double escaping.
* **Attribute normalisation** (§3.3.3), including `<!ATTLIST>` **default
  values** and whitespace collapsing for non-CDATA attribute types.
* **Line-ending normalisation** (`\r\n` and `\r` → `\n`).
* **Safe by default**: external entities are never fetched (no XXE), and
  entity expansion is capped in nesting depth and in total bytes, in
  proportion to the size of the input (at least 10 MiB, plus five bytes per
  byte of input), with attributes added from defaults counted too: billion
  laughs and quadratic blowup are rejected. The limits are configurable
  through `ParseOptions`.
* **Encodings**: UTF-8 (with or without BOM), UTF-16 LE/BE (with BOM),
  US-ASCII and ISO-8859-1. A BOM that contradicts the declaration is an error.
* **Namespaces** (`Text.XML.Fast.Namespace`): a separate resolution pass to
  expanded names, checking every Namespaces-in-XML-1.0 constraint. Documents
  that don't use namespaces pay nothing for it.
* **Rendering** (`Text.XML.Fast.Render`): `parse . render == Right`
  (property-tested).
* **Query helpers** (`Text.XML.Fast.Query`): `children`, `child`,
  `descendantsNamed`, `attr`, `textContent`, `stripWhitespace`, `toText`, ...
* **Errors** with line, column and byte offset (into the input as given,
  also after a byte order mark or transcoding).

### Compact DOM example

```haskell
import qualified Text.XML.Fast.Compact as C

prices :: B.ByteString -> Either X.XmlError [B.ByteString]
prices input = do
  doc <- C.parse input
  pure [ C.textContent p | b <- C.childElements (C.root doc), Just p <- [C.child "price" b] ]
```

Nodes can also be taken apart with read-only pattern synonyms. Their
fields are lazy, and in optimised builds a walk written with them
allocates the same as one written with the accessors:

```haskell
bookPrices :: C.Node -> [B.ByteString]
bookPrices (C.Elem "book" _ es) = [t | C.Element "price" _ [C.Text t] <- es]
bookPrices _ = []
```

`Element` binds all children and `Elem` only the child elements; use one
of the two throughout a match. The other patterns are `Text`, `CData`,
`Comment` and `Instruction`.

### SAX example

```haskell
import qualified Text.XML.Fast.SAX as SAX

countElements :: B.ByteString -> Either X.XmlError Int
countElements = SAX.fold SAX.defaultHandler { SAX.onStartElement = \n _ _ -> n + 1 } 0
```

### Huge files

Map the file with `mapFile` rather than reading it: the operating system
loads its pages as the parser reaches them and can drop them again, so the
file costs address space, not memory. Then use an interface that builds no
tree for the whole document: SAX, or `forEachElement`, which hands you one
record at a time as an ordinary `Element`:

```haskell
import Text.XML.Fast
import Text.XML.Fast.File (mapFile)
import qualified Text.XML.Fast.SAX.IO as SAXIO

main :: IO ()
main = do
    input <- mapFile "orders.xml"
    r <- SAXIO.forEachElement (\depth n -> depth == 1 && n == "order") store input
    either (fail . renderError) pure r
  where
    store order = ... -- one <order> element, with everything inside it
```

On a 6.7 GB file of 40 million records, the heap stayed under 50 KB with
each of these. The pure SAX fold took 19 s, `SAXIO.fold` 22 s, and
`forEachElement` (building each record as an `Element`) 31 s.

Things to know:

* The callbacks run while the document is parsed, so they may already have
  run for the start of a document that turns out to be malformed later.
  Throw an exception from a callback to stop early.
* The elements and strings point into the mapped file
  (see [below](#keeping-strings-after-parsing)): use `copyElement` on what
  you keep.
* The whole input is checked to be valid UTF-8 before parsing starts, an
  extra fast pass over the file. A UTF-16 or ISO-8859-1 file is transcoded
  to UTF-8 in memory first, which needs memory the size of the file.
* The entity expansion limit grows with the input (five bytes of expansion
  per byte, and at least 10 MiB), so a large file may use entities
  throughout. Attributes added from `<!ATTLIST>` defaults count too.
* The file must not be truncated while it is mapped (the program would stop
  with a bus error). Pipes are read into memory, and on Windows `mapFile` is
  `readFile`.

### Keeping strings after parsing

Strings that needed no decoding point into the input buffer, and the
garbage collector frees whole buffers, never parts of one. So any such
string you keep keeps the **entire input** alive: ten titles kept from a
20 MB file hold on to all 20 MB. While you still hold the document that
costs nothing. If you keep a few strings after you're done with it, copy
them:

```haskell
-- each title holds only its own bytes; the input can be freed
titles doc = map (B.copy . X.textContent) (X.descendantsNamed "title" (X.docRoot doc))

-- keep one subtree: all of its strings are copied into one new buffer
config doc = X.copyElement <$> X.child "config" (X.docRoot doc)
```

Don't copy what you only use while the document is around. The same goes
for the compact DOM and SAX callbacks. The
[`Text.XML.Fast`](src/Text/XML/Fast.hs) module documentation lists which
strings share the input.

### What "non-validating" leaves out

The XML spec lets a non-validating processor skip the external DTD subset
and external entities, and fast-xml does. An undeclared entity is still an
error, except where §4.1 says it isn't (the DTD has an external subset or
parameter-entity references, and `standalone` isn't `yes`). In that case the
reference is skipped, as expat does. XML 1.1 is not supported.

## Conformance

The test suite runs the [W3C XML Conformance Test
Suite](https://www.w3.org/XML/Test/) (fetch it with `scripts/fetch-xmlts.sh`;
without it the tests are skipped). The test catalogues are themselves read
with fast-xml.

All **1727** applicable tests pass (and for each one the compact DOM must
produce exactly the same document as the regular DOM): every standalone `valid`, `invalid` and
`not-wf` test for XML 1.0 5th edition from the James Clark, Sun, OASIS/NIST,
IBM, Fuji Xerox and Edinburgh suites, plus the Namespaces 1.0 tests (checked
through `resolve`). Tests that need external entities, and XML 1.1 tests, are
skipped. 236 further unit, regression and QuickCheck tests cover the rest of
the API.

```bash
./scripts/fetch-xmlts.sh
cabal test
```

## Performance

`cabal bench`, GHC 9.14.1 `-O2`, `+RTS -A64m`, aarch64, one core used. The
machine is a shared VM, so compare columns rather than absolute times;
differences under about 5% are noise.

**Parse only** (build the tree, don't look at it):

| input | fast-xml compact | xeno DOM |
|---|---|---|
| small, 4 KB | **4.77 µs** | 7.06 µs |
| records, 8.7 MB | **8.71 ms** | 15.2 ms |
| prose, 5 MB (entities, CDATA, comments) | **5.01 ms** | 5.13 ms |
| deep, 5000 levels | **220 µs** | 345 µs |

**Parse, then visit every element and attribute** (with `childElements`
for the compact DOM, which like xeno's and hexml's `children` lists
elements only). fast-xml's ordinary DOM is forced completely instead:

| input | fast-xml DOM | fast-xml compact | xeno DOM | hexml |
|---|---|---|---|---|
| small, 4 KB | **5.49 µs** | 6.18 µs | 9.42 µs | 7.38 µs |
| records, 8.7 MB | 20.1 ms | **11.2 ms** | 17.8 ms | 13.6 ms |
| prose, 5 MB | 13.6 ms | 6.02 ms | 7.60 ms | **5.85 ms** |
| deep, 5000 levels | **365 µs** | 366 µs | 559 µs | 550 µs |

**Event parsers:**

| input | fast-xml SAX (count elements) | xeno SAX (`validate`) |
|---|---|---|
| small, 4 KB | 5.43 µs | **3.49 µs** |
| records, 8.7 MB | 10.6 ms | **5.40 ms** |
| prose, 5 MB | 5.74 ms | **1.74 ms** |
| deep, 5000 levels | 329 µs | **107 µs** |

The complete parser `xml-conduit` took 117 µs, 402 ms, 378 ms and 9.88 ms
on the same four inputs in a run just before, so it is left out of the
tables. `xml` was slower
still in an earlier run, at over 120 s on prose.

**Not equal work.** xeno and hexml do not decode entity or character
references, normalise attributes or line endings, or check characters or
names. hexml also skips much of the syntax, and neither knows anything about
DTDs. xeno's `validate` checks only that tags balance. That is why it beats
fast-xml's SAX, which does all of the checking. `xml-conduit` and `xml` are
complete parsers, like fast-xml.

On large documents the ordinary DOM pays for garbage collection of its
heap-allocated tree. The compact DOM avoids that the same way xeno does,
with a flat array of offsets. Text with references is decoded straight into
a side buffer, without intermediate chunks.

### How

* Hand-written scanning primitives on flatparse's internal `Addr#`
  representation: a 256-entry byte-class table embedded as a primitive string
  literal, and a SWAR loop that tests character data 8 bytes at a time.
* UTF-8 is validated once, up front, with `bytestring`'s SIMD validator. The
  name scanner can then decode multi-byte characters without checking them.
* Fast paths everywhere: text without `&` or CR, and attribute values without
  `&` or whitespace, are returned as slices of the input. Lists of chunks are
  only built on the slow path.
* Strict, unpacked tree (`StrictData` plus `UNPACK`ed `ByteString` fields),
  built in document order by recursion: no reversed accumulators and no
  thunks in the hot loops.

## Module overview

| module | contents |
|---|---|
| `Text.XML.Fast` | re-exports the four modules below |
| `Text.XML.Fast.Types` | `Document`, `Element`, `Node`, `Attribute`, `XmlError`, `ParseOptions`, `copyElement` |
| `Text.XML.Fast.Parser` | `parse`, `parseWith`, `parseElement` |
| `Text.XML.Fast.Render` | `render`, `renderBuilder`, `renderElement`, escaping |
| `Text.XML.Fast.Query` | navigation helpers |
| `Text.XML.Fast.Compact` | array-backed DOM: `parse`, `root`, `children`, `name`, `attr`, `textContent`, `textT`, `toElement`, patterns `Element`/`Elem`/`Text`/..., ... |
| `Text.XML.Fast.SAX` | `Handler`, `fold`, `foldWith`, `foldElements` |
| `Text.XML.Fast.SAX.IO` | the same with callbacks in IO, and `forEachElement` |
| `Text.XML.Fast.File` | `mapFile`: a file mapped into memory, for huge documents |
| `Text.XML.Fast.Namespace` | `QName`, `resolve`, `resolveWith`, `resolveElement` |

## License

BSD-3-Clause
