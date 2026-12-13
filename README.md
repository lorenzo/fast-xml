# fast-xml

A fast, **complete** non-validating XML 1.0 parser for Haskell, built on
[flatparse](https://hackage.haskell.org/package/flatparse).

Most fast Haskell XML parsers get their speed by skipping work: they don't
decode entities, check well-formedness or handle DTDs. fast-xml does all of
that and passes the whole applicable W3C XML Conformance Test Suite. Even
so, it is as fast as the fastest unchecked parsers (xeno, hexml) on small
documents, its array-backed compact DOM beats xeno on large record-style
documents, and it is 15–30× faster than `xml-conduit` across the board.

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
  slices of the input** whenever no decoding was needed.
* **Compact DOM** (`Text.XML.Fast.Compact`): the whole tree in one unboxed
  `Int` array of offsets into the input, navigated through cheap cursors.
  The garbage collector has almost nothing to trace, which makes this the
  fastest way to get a tree out of a large document. `toElement` converts to
  the ordinary DOM.
* **SAX fold** (`Text.XML.Fast.SAX`): stream events into an accumulator
  without building a tree. Runs the same checks as the DOM parser.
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
  entity expansion is capped in total bytes and nesting depth (billion laughs
  and quadratic blowup are rejected). Both limits are configurable through
  `ParseOptions`.
* **Encodings**: UTF-8 (with or without BOM), UTF-16 LE/BE (with BOM),
  US-ASCII and ISO-8859-1. A BOM that contradicts the declaration is an error.
* **Namespaces** (`Text.XML.Fast.Namespace`): a separate resolution pass to
  expanded names, checking every Namespaces-in-XML-1.0 constraint. Documents
  that don't use namespaces pay nothing for it.
* **Rendering** (`Text.XML.Fast.Render`): `parse . render == Right`
  (property-tested).
* **Query helpers** (`Text.XML.Fast.Query`): `children`, `child`,
  `descendantsNamed`, `attr`, `textContent`, `stripWhitespace`, `toText`, ...
* **Errors** with byte offset, line and column.

### Compact DOM example

```haskell
import qualified Text.XML.Fast.Compact as C

prices :: B.ByteString -> Either X.XmlError [B.ByteString]
prices input = do
  doc <- C.parse input
  pure [ C.textContent p | b <- C.childElements (C.root doc), Just p <- [C.child "price" b] ]
```

### SAX example

```haskell
import qualified Text.XML.Fast.SAX as SAX

countElements :: B.ByteString -> Either X.XmlError Int
countElements = SAX.fold SAX.defaultHandler { SAX.onStartElement = \n _ _ -> n + 1 } 0
```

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
skipped. 86 further unit and QuickCheck tests cover the rest of the API.

```bash
./scripts/fetch-xmlts.sh
cabal test
```

## Performance

`cabal bench`, GHC 9.14.1 `-O2`, `+RTS -A64m`, aarch64 (10 cores, one used).
Every parser's result is forced completely.

| input | fast-xml DOM | fast-xml compact | fast-xml SAX | xeno DOM | hexml | xml-conduit | xml |
|---|---|---|---|---|---|---|---|
| small, 4 KB | **8.2 µs** | 11.5 µs | 7.6 µs | 11.3 µs | 8.9 µs | 150 µs | 361 µs |
| records, 8.7 MB | 31.5 ms | 21.2 ms | 13.5 ms | 22.0 ms | **15.4 ms** | 501 ms | 2.62 s |
| prose, 5 MB (entities, CDATA, comments) | 22.9 ms | 16.8 ms | 10.6 ms | 7.9 ms | **6.8 ms** | 482 ms | timed out (>120 s) |
| deep, 5000 levels | 633 µs | 708 µs | 480 µs | 657 µs | **589 µs** | 13.7 ms | — |

Bold marks the fastest tree-building parser. The DOM columns include a full
walk of the resulting tree. Measuring the parse alone, the compact DOM against
xeno's DOM is 8.3 vs 8.5 µs, 16.3 vs 17.5 ms, 13.5 vs 6.4 ms and 553 vs
389 µs.

**Not equal work.** xeno and hexml do not decode entity or character
references, do not normalise attributes or line endings, do not check
characters, names or (in hexml's case) much of the syntax, and know nothing
about DTDs. xeno's `validate` (a SAX pass that checks only tag balance) is
2–5× faster than fast-xml's SAX for the same reason. `xml-conduit` and `xml`
are complete parsers, like fast-xml.

On large documents the ordinary DOM pays for garbage collection of its
heap-allocated tree. The compact DOM avoids that the same way xeno does,
with a flat array of offsets. What remains on the prose input is the
decoding of entity and character references, which xeno and hexml skip.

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
| `Text.XML.Fast.Types` | `Document`, `Element`, `Node`, `Attribute`, `XmlError`, `ParseOptions` |
| `Text.XML.Fast.Parser` | `parse`, `parseWith`, `parseElement` |
| `Text.XML.Fast.Render` | `render`, `renderBuilder`, `renderElement`, escaping |
| `Text.XML.Fast.Query` | navigation helpers |
| `Text.XML.Fast.Compact` | array-backed DOM: `parse`, `root`, `children`, `name`, `attr`, `textContent`, `toElement`, ... |
| `Text.XML.Fast.SAX` | `Handler`, `fold`, `foldWith` |
| `Text.XML.Fast.Namespace` | `QName`, `resolve`, `resolveElement` |

## License

BSD-3-Clause
