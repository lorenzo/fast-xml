# Changelog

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
