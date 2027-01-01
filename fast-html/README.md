# fast-html

A fast parser for HTML5. It makes the tree that browsers make of any page, however malformed, by
the rules of the [HTML standard](https://html.spec.whatwg.org/multipage/parsing.html). There are
no errors.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Data.ByteString as B
import qualified Text.HTML.Fast as H

links :: B.ByteString -> [B.ByteString]
links page =
    [ href
    | a <- H.descendantsNamed "a" (H.docRoot (H.parse page))
    , Just href <- [H.attr "href" a]
    ]
```

The tree is that of [`fast-xml`](https://github.com/lorenzo/fast-xml), with the same functions for
queries. For XHTML that is well-formed XML, use `fast-xml` itself.

| To | Use |
|---|---|
| parse a page | `parse` |
| parse a piece of HTML, such as a comment from a form | `parseFragment (InHtml "body")` |
| read `noscript` as browsers with scripting do | `parseWith`, with `optScripting` |
| write a page as HTML again, without `<?...>` and the text in an `iframe` | `renderHtml` in `Text.XML.Fast.XHTML` |
| get the tags and text, without a tree | `tokenize` in `Text.HTML.Fast.Tokenizer` |

## What to know

* **There is always an `html` with a `head` and a `body`** (or `frameset`), even for an empty page.
  Elements that are out of place move, as they do in browsers: text right in a `table` ends up
  before it.
* **There are no namespaces.** Whether an element is of SVG or MathML follows from where it is. What
  is in a `template` are its children.
* **Strings keep the input alive.** They are UTF-8 slices of it where nothing had to change. Use
  `copyElement` or `Data.ByteString.copy` on what you keep for long.
* **The input is taken to be UTF-8.** What is not valid becomes U+FFFD. `<meta charset>` is not
  looked at: convert pages in other encodings first.
* **Limit the size of pages you do not trust.** The standard repeats formatting elements that were
  not closed, so a page made for it gets a tree far larger than itself, 2 million elements from
  31 KB, or takes seconds to parse.
* **It is no sanitiser.** Scripts are in the tree like anything else.
* `<?target data>` is a processing instruction, a recent addition to HTML. Older browsers
  read a comment there.

## Conformance

| Tests | Pass | Left out |
|---|---|---|
| [html5lib](https://github.com/html5lib/html5lib-tests), tokenizer | 6820 | |
| [web platform tests](https://github.com/web-platform-tests/wpt/tree/master/html/syntax/parsing), tree construction | 1963 | 10: 6 run scripts, 4 need `<selectedcontent>` to copy an option |

Parse errors, which the tests list too, are not reported. A `<template>` with `shadowrootmode` or
`for` stays an ordinary template.

```bash
./scripts/fetch-tests.sh   # without it, those tests are skipped
cabal test
```

## Performance

`cabal bench`, GHC 9.14.1, aarch64, one core, on a shared VM: compare columns, not absolute
times. zenacy-html builds a tree by the same standard; tagsoup makes only tokens, by fewer of the
rules.

| input | tree | zenacy-html | tokens | tagsoup |
|---|---|---|---|---|
| table rows with attributes, 448 KB | 9.8 ms | 45 ms | 3.3 ms | 32 ms |
| prose, 384 KB | 2.6 ms | 53 ms | 0.9 ms | 22 ms |
| the page of the standard linked above, 883 KB | 11 ms | 98 ms | 3.2 ms | 61 ms |

## License

BSD-3-Clause
