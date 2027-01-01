# Changelog

## Unreleased

* New module `Text.HTML.Fast.Foreign`: the names of elements and attributes in
  SVG and MathML that are not in lower case, for programs that write tokens out
  again.
* New options, both off by default:
  * `optXhtml` reads `<title/>` and `<a id="x"/>` as elements without content, and
    CDATA sections as text, as XHTML has them.
  * `optOmitImplied` leaves out the `head`, `body`, `colgroup`, `tbody` and `tr`
    that HTML adds where the page has no tag for them.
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
