-- | The pages that both benchmarks parse.
module Pages (markup, prose, malformed) where

import Data.ByteString qualified as B

markup, prose, malformed :: B.ByteString
markup = "<table>" <> B.concat (replicate 4000 "<tr class=\"row odd\"><td id=c1><a href=\"/item?id=1&amp;p=2\" title='An item'>Item</a></td><td>12.50<br></td></tr>\n")
prose = B.concat (replicate 2000 "<p>It was the best of times, it was the worst of times, it was the age of wisdom&mdash;it was the age of <em>foolishness</em>, it was the epoch of belief, it was the epoch of incredulity.</p>\n")
-- end tags that are missing or in the wrong order, and text where there can be none
malformed = B.concat (replicate 1500 "<div><p><b>One<i>two</b>three</i><p>four<table>five<tr><td>six<td>seven</table><ul><li>eight<li>nine</ul></div></span>\n")
