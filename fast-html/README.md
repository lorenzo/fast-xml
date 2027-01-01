# fast-html

A fast tokenizer for HTML5. It splits any page, however malformed, into tags, text and
comments, by the rules of the
[HTML standard](https://html.spec.whatwg.org/multipage/parsing.html#tokenization) that
browsers follow. There are no errors.

```haskell
{-# LANGUAGE OverloadedStrings #-}
import qualified Data.ByteString as B
import Text.HTML.Fast.Tokenizer

links :: B.ByteString -> [B.ByteString]
links page = [attrValue a | StartTag "a" as _ <- tokenize page, a <- as, attrName a == "href"]
```

```haskell
>>> tokenize "<P class=x hidden>fish &amp chips<br>1 < 2"
[ StartTag "p" [Attribute "class" "x", Attribute "hidden" ""] False
, Text "fish & chips", StartTag "br" [] False, Text "1 < 2" ]
```

## What to know

* **It builds no tree yet.** Tokens come as they are in the input: end tags can be missing or
  misplaced, and `<p>` does not close the `<p>` before it.
* **Strings keep the input alive.** They are UTF-8 slices of it where nothing had to change. Use
  `Data.ByteString.copy` on those you keep for long.
* **The input is taken to be UTF-8.** What is not valid becomes U+FFFD. `<meta charset>` is not
  looked at: convert pages in other encodings first.
* **Some rules depend on the tree,** which `tokenize` does not know. It goes by the names of tags:
  it reads a `<style>` in an `svg`, or one that a browser would ignore, like any other, and a
  CDATA section in an `svg` as a comment. A parser that builds a tree can use `nextToken`, and say
  how to read on.
* **`noscript`** is read as if scripting is off, so its content is markup.
* `<?target data>` is a processing instruction, a recent addition to HTML. Older browsers
  read a comment there.

## Conformance

It passes all 6820 tokenizer tests of
[html5lib-tests](https://github.com/html5lib/html5lib-tests), but does not report the parse errors
that they list.

```bash
./scripts/fetch-html5lib-tests.sh   # without it, those tests are skipped
cabal test
```

## Performance

`cabal bench`, GHC 9.14.1, aarch64, one core, on a shared VM: compare columns, not absolute
times. tagsoup follows fewer of the rules.

| input | fast-html | tagsoup |
|---|---|---|
| table rows with attributes, 448 KB | 2.9 ms | 28 ms |
| prose, 384 KB | 0.8 ms | 22 ms |
| the page of the standard linked above, 883 KB | 2.9 ms | 59 ms |

## License

BSD-3-Clause
