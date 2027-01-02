# Changelog

## 0.3.1.1

The code of the library is unchanged.

* What `fast-html` uses of `Text.XML.Fast.Internal.Compact` and
  `Text.XML.Fast.Internal.Prim` changes only in major releases from now on. The
  modules say what that is.

## 0.3.1.0

* New module `Text.XML.Fast.XHTML`. `xhtmlParseOptions` parses documents
  that use the named entities of HTML, such as `&nbsp;`, and `htmlEntities`
  is the table of them. `renderHtml` writes a document as HTML to serve as
  `text/html`, where browsers misread `<script/>` and `<div/>`. It uses the
  package `text-builder-linear`, a new dependency.
* `Text.XML.Fast.Internal.Compact` and `Text.XML.Fast.Internal.Prim` are
  exposed for the package `fast-html`. They can change in any minor release:
  who imports them should depend on `fast-xml >= 0.3.1 && < 0.3.2`.

## 0.3.0.0

* Breaking: the texts in `optExtraEntities` have the type `EntityText`,
  made from `Text` with `entityText`, so that they are always valid UTF-8.
  Write `entityText t` for `encodeUtf8 t`, and `entityText "\xA0"` for the
  bytes `"\xC2\xA0"`. Parsing no longer fails for invalid text there.

## 0.2.0.4

* `Text.XML.Fast.Stream` is faster: in 64 KB chunks it now takes about 1.1
  times as long as SAX when every string is read, down from 1.3 to 1.4. The
  content loop goes straight from one piece of markup to the next, and a
  new chunk is no longer copied to join it to what the last one left over.
* `foldHandle` takes about half the time: the function runs in the parser
  as it reaches each event, instead of on a list of the events of a chunk.
* `Text.XML.Fast.SAX.IO.fold` is about three times as fast, as fast as the
  pure fold: the parser was not specialised to the callbacks.
* A stream reports the events of an entity that come before an error later
  in the same run of text, as `Text.XML.Fast.SAX.IO` does.
* The text of an entity in `optExtraEntities` must be valid UTF-8 where a
  document uses it: otherwise parsing fails. Before, the compact DOM made
  an invalid `Text` from it, and reading that could go out of bounds.

## 0.2.0.3

* The test suite passes when run from the Hackage package: one test wrote
  to `dist-newstyle/`, which need not exist, and now uses a temporary file
  ([#1](https://github.com/lorenzo/fast-xml/issues/1)). The library is
  unchanged.

## 0.2.0.2

* Build with GHC 9.6 and 9.8: `Text.XML.Fast.Stream` used `foldl'` from
  the Prelude, which only exports it from base 4.20 (GHC 9.10).

## 0.2.0.1

* Builds with GHC's wasm32-wasi backend. The text scan now uses 64-bit
  words on 32-bit targets too: before, on wasm32, it checked 4 bytes and
  skipped 8, missing markup and references. On 64-bit machines the
  compiled code is unchanged.
* The text scan jumps straight to the first byte its word test flags,
  instead of classifying the bytes one by one, and keeps its constants in
  registers: 5-10% fewer instructions per parse.
* `Text.XML.Fast.File.mapFile` reads the file with `B.readFile` on WASI,
  as on Windows, and the `unix` dependency is left out there.

## 0.2.0.0

* New `ParseOptions` field `optExtraEntities`: replacement text for
  general entities a document uses without declaring them, such as the
  HTML entities. The text is inserted as character data; declared and
  predefined entities take precedence, and expansions count towards the
  expansion limit. A new field of an exported record, hence the major
  version.

## 0.1.0.1

Documentation only. The README warns up front that strings kept from a
parse keep the whole input in memory, with a typical case and how to copy
them; the package description is laid out properly on Hackage.

## 0.1.0.0

First release.
