# Changelog

## Unreleased

* New module `Text.HTML.Fast.Foreign`: the names of elements and attributes in
  SVG and MathML that are not in lower case, for programs that write tokens out
  again.
* New options, all off by default:
  * `optXhtml` reads `<title/>` and `<a id="x"/>` as elements without content, and
    CDATA sections as text, as XHTML has them.
  * `optOmitImplied` leaves out the `head`, `body`, `colgroup`, `tbody` and `tr`
    that HTML adds where the page has no tag for them.
  * `optStrayCells` keeps `td`, `tr` and the other parts of a table where there is
    no table.
  * `optMaxCopied` limits how often formatting elements are repeated, for pages
    that are made to have a huge tree.
* `Text.HTML.Fast.Compact.parseWithOffsets` also gives where the tag of each
  element is in the page.
* Pages parse a little faster.
* It works with all versions of `fast-xml` from 0.3.1 up to 0.4, which keep what it
  uses of their internal modules as it is.
* Breaking: `ParseOptions` has more fields. Write
  `defaultParseOptions{optScripting = True}` for `ParseOptions True`.

## 0.1.0.2

The README and the benchmark compare rendering with `blaze-markup`. The library
is unchanged.

## 0.1.0.1

The README has examples. The library is unchanged.

## 0.1.0.0

First version: `Text.HTML.Fast`, the same with the compact tree of `fast-xml`,
`Text.HTML.Fast.Compact`, and the tokenizer, `Text.HTML.Fast.Tokenizer`.
