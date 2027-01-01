# sml-xml

[![CI](https://github.com/sjqtentacles/sml-xml/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-xml/actions/workflows/ci.yml)

A pure-Standard-ML **XML toolkit**: a recursive-descent parser, an in-memory
DOM, and a well-formed serializer, with XML-namespace support. No FFI, no C —
just the Basis Library plus one vendored pure-SML dependency. Deterministic and
byte-identical across [MLton](http://mlton.org/) and
[Poly/ML](https://www.polyml.org/).

Numeric character references are decoded to UTF-8 using the vendored
[`sml-unicode`](https://github.com/sjqtentacles/sml-unicode) codec, so `&#955;`
and `&#x3bb;` both round-trip as the bytes for U+03BB (λ).

## Features

- Elements, attributes (single- **or** double-quoted), and mixed text content
- Comments `<!-- ... -->` and CDATA sections `<![CDATA[ ... ]]>`, preserved verbatim
- The five predefined entities (`&lt; &gt; &amp; &quot; &apos;`) and numeric
  character references (`&#nn;`, `&#xhh;`) decoded to UTF-8
- Empty / self-closing tags (`<a/>` parses the same as `<a></a>`)
- `xmlns` / `xmlns:prefix` namespace declarations with prefix resolution: an
  element's `name` is its local name, `ns` is the resolved namespace URI
- A leading XML declaration `<?xml ... ?>`, processing instructions, and
  DOCTYPE markup are skipped
- A leading UTF-8 byte order mark is skipped
- Input must be UTF-8, or ISO-8859-1 if its XML declaration says so (converted to
  UTF-8 unless it already is); other encodings are not converted (`parse` reads
  them as UTF-8; `parseDocument` refuses a declaration that names one)
- Line ends are read as LF, and white space in attribute values as spaces
  (XML 1.0, 2.11 and 3.3.3)
- Round-trip safe: `parse` → `render` → `parse` yields an equal DOM
- In a DOM you build yourself, CDATA containing `]]>` is rendered as adjacent
  sections with the same text, and a comment that contains `--` or ends in `-`
  makes `render` raise `Xml` (XML has no escape for it)
- Navigation, editing and builder helpers (`child`, `childText`, `setAttr`,
  `elem`, `normalize`, ...)
- Attribute and element lookup by namespace URI, whatever prefix the document
  uses (`getAttrNs`, `byNameNs`, `findAllNs`)
- Parse errors with line, column and byte offset (`parseResult`)
- A document model that keeps the XML declaration, DOCTYPE text, and the
  comments and processing instructions around the root (`parseDocument`,
  `renderDocument`)
- Indented output and an XML declaration on request (`renderWith`)
- `render` adds a namespace declaration to an element whose `ns` is not declared
  in scope. An element with `ns = NONE` is written without a prefix, so it takes
  the default namespace of any `xmlns` you gave an ancestor in `attrs`

## Installation

With [`smlpkg`](https://github.com/diku-dk/smlpkg):

```sh
smlpkg add github.com/sjqtentacles/sml-xml
smlpkg sync
```

Then reference `lib/github.com/sjqtentacles/sml-xml/...` from your `.mlb` (or
build directly from `src/xml.mlb`, which already pulls in the vendored
`sml-unicode`).

## The DOM type

```sml
datatype node =
    Element of { name     : string                 (* local element name *)
               , ns       : string option           (* resolved namespace URI *)
               , attrs    : (string * string) list  (* raw name, unescaped value *)
               , children : node list }
  | Text of string        (* character data, already unescaped *)
  | Comment of string     (* the text between <!-- and --> *)
  | CData of string        (* the text between <![CDATA[ and ]]> *)
```

## API

```sml
exception Xml of string

val parse    : string -> node          (* root element; raises Xml on malformed input *)
val parseOpt : string -> node option   (* NONE instead of raising *)
val render   : node -> string          (* well-formed, escaped, prefixes reconstructed *)

val findAll  : (node -> bool) -> node -> node list   (* pre-order, root included *)

(* DOM helpers *)
val byName      : string -> node -> node list  (* descendants with given local name *)
val children    : node -> node list
val getAttr     : node -> string -> string option
val localName   : node -> string option
val nsOf        : node -> string option
val textContent : node -> string               (* concatenated Text + CData *)

(* navigation *)
val childElements : node -> node list            (* immediate children that are elements *)
val childrenNamed : string -> node -> node list  (* immediate child elements, by local name *)
val child         : string -> node -> node option          (* the first of those *)
val childText     : string -> node -> string option        (* its textContent *)
val attrs         : node -> (string * string) list
val fold          : (node * 'a -> 'a) -> 'a -> node -> 'a  (* document order *)

(* editing and building *)
val setAttr     : string * string -> node -> node   (* replace in place, or add last *)
val removeAttr  : string -> node -> node
val mapChildren : (node -> node) -> node -> node
val elem        : string -> (string * string) list -> node list -> node   (* no namespace *)
val elemNs      : string -> string -> (string * string) list -> node list -> node  (* uri, name *)
val text        : string -> node
val normalize   : node -> node   (* join neighbouring Text, drop empty Text *)

(* namespace-aware lookups: a scope is the set of declarations in force *)
type scope
val emptyScope   : scope
val enter        : scope -> node -> scope          (* add an element's xmlns attributes *)
val defaultNs    : scope -> string option
val lookupPrefix : scope -> string -> string option
val attrName     : scope -> string -> { ns : string option, name : string }   (* raises Xml for an *)
val elementName  : scope -> string -> { ns : string option, name : string }   (* unbound prefix or a bad name *)
val attrsNs      : scope -> node -> ({ ns : string option, name : string } * string) list
val getAttrNs    : scope -> node -> string option * string -> string option
val findAllNs    : (scope * node -> bool) -> node -> (scope * node) list
val byNameNs     : string option * string -> node -> node list

(* errors with a position *)
type error = { line : int, col : int, offset : int, msg : string }
datatype 'a result = Ok of 'a | Error of error
val parseResult   : string -> node result
val errorToString : error -> string             (* "line:col: msg" *)

(* whole documents *)
datatype misc = MiscComment of string | MiscPI of string * string   (* target, data *)
type document =
  { decl    : { version : string, encoding : string option, standalone : bool option } option
  , doctype : string option      (* the text between <!DOCTYPE and its closing > *)
  , before  : misc list          (* comments and PIs before the root *)
  , root    : node
  , after   : misc list }
val parseDocument       : string -> document
val parseDocumentResult : string -> document result
val renderDocument      : document -> string

(* serializer options *)
val renderWith : { indent : int option, declaration : bool } -> node -> string

(* escaping primitives *)
val escapeText : string -> string   (* & < > CR            *)
val escapeAttr : string -> string   (* & < > " tab LF CR   *)
val unescape   : string -> string   (* the inverse of both; raises Xml *)
```

Malformed input (mismatched/unclosed tags, bad entities, unbound namespace
prefixes, duplicate attributes, malformed names, `--` in a comment, `]]>` in
text, invalid UTF-8 or control characters, unterminated comments/CDATA, a missing
root, trailing junk) raises `Xml msg`.

## Example

```sml
val dom = Xml.parse "<a xmlns:x=\"urn:foo\"><x:b>hi</x:b></a>"

val b = hd (Xml.byName "b" dom)
val () = print (Xml.textContent b)          (* "hi" *)
val () = print (valOf (Xml.nsOf b))         (* "urn:foo" *)

(* round-trips to an equal DOM *)
val same = (Xml.parse (Xml.render dom) = dom)   (* true *)
```

### Finding an attribute by namespace

`attrs` holds names as written (`r:id`), and the prefix is the producer's
choice. `findAllNs` pairs each node with the declarations in force there, and
`getAttrNs` looks an attribute up by namespace URI and local name:

```sml
val rel = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
val wb  = Xml.parse ("<workbook xmlns:x=\"" ^ rel ^ "\"><sheet x:id=\"rId1\"/></workbook>")

val ids = List.mapPartial (fn (scope, n) => Xml.getAttrNs scope n (SOME rel, "id"))
            (Xml.findAllNs (fn (_, n) => Xml.localName n = SOME "sheet") wb)
(* ["rId1"] *)
```

An attribute without a prefix is in no namespace; the default namespace applies
to element names only.

### Building and pretty-printing

```sml
val doc = Xml.elem "config" [("version", "2")]
            [ Xml.elem "name" [] [Xml.text "demo"]
            , Xml.elem "paths" [] [Xml.elem "path" [("dir", "a")] []] ]

val () = print (Xml.renderWith { indent = SOME 2, declaration = true } doc)
(* <?xml version="1.0" encoding="UTF-8"?>
   <config version="2">
     <name>demo</name>
     <paths>
       <path dir="a"/>
     </paths>
   </config> *)
```

Line breaks go only inside elements whose children are elements, comments and
white-space-only text. An element with other text or CDATA among its children
is written exactly as `render` writes it, descendants included, and so is an
element with `xml:space="preserve"`. Nothing inside either is indented, whatever
`xml:space` it carries itself (`xml:space="default"` does not turn indenting
back on), so the output reads back as the same tree apart from the
white-space-only text that was replaced.

### Errors with a position

```sml
val () =
  case Xml.parseResult "<a>\n  <b>\n</a>" of
      Xml.Ok _ => ()
    | Xml.Error e => print (Xml.errorToString e)
(* 3:4: mismatched closing tag </a> for <b> *)
```

`line` and `col` count from 1 (`col` in characters), `offset` is a byte offset
into the string you passed. All three describe that string as given: a CRLF
pair, a CR on its own and an LF each end one line, and the offset counts the
bytes of the original, before line ends are normalised or ISO-8859-1 is
converted. `parse` raises the same `msg` in `Xml`.

### Whole documents

`parse` returns the root element. `parseDocument` also keeps the XML
declaration, the text of the DOCTYPE, and the comments and processing
instructions before and after the root; `renderDocument` writes them back.
Processing instructions inside the root element are still dropped, because
`node` has no constructor for them. `parseDocument` reads the declaration, so
unlike `parse` it raises `Xml` for a malformed one and for an encoding other
than UTF-8, ISO-8859-1 or US-ASCII.

```sml
val d = Xml.parseDocument
  "<?xml version=\"1.0\"?><?xml-stylesheet href=\"s.xsl\"?><!DOCTYPE note><note/>"
(* #decl d    = SOME { version = "1.0", encoding = NONE, standalone = NONE }
   #doctype d = SOME "note"
   #before d  = [MiscPI ("xml-stylesheet", "href=\"s.xsl\"")] *)
```

`renderDocument` always writes UTF-8 and says so: a declaration that named any
encoding comes out with `encoding="UTF-8"` (the record keeps the name that was
read). Nothing outside the root can be escaped, so it raises `Xml` for a
DOCTYPE text, processing instruction or comment that would not read back as
given (`?>` in the data, a `>` that closes the DOCTYPE early, a CR, a
character XML forbids). The round trip is exact up to two things:

```sml
(* for d = Xml.parseDocument s *)
Xml.parseDocument (Xml.renderDocument d)
  = { decl = (* d's, with SOME "UTF-8" as the encoding if it had one *)
    , doctype = #doctype d, before = #before d, after = #after d
    , root = Xml.normalize (#root d) }
```

`normalize` is there because `parse` returns two `Text` nodes where a processing
instruction stood between them (`<a>x<?p?>y</a>`).

See [`examples/demo.sml`](examples/demo.sml) (`make example`) for a fuller tour
that parses a namespaced catalog, queries it, re-renders it, and then uses
the helpers above.

## Building & testing

```sh
make test        # build + run under MLton
make test-poly   # run under Poly/ML
make all-tests   # both compilers
make example     # build + run examples/demo.sml
```

Both compilers run the same strict-TDD suite under `test/`, covering: DOM shape
and the parse/render/parse fixed point; entity escaping/unescaping (named +
numeric, decimal and hex); namespace resolution (prefixed, default, nested
overrides, unbound-prefix errors); comments, CDATA, and self-closing
equivalence; `findAll` / `byName` traversal at depth; the navigation, editing
and namespace-aware helpers; error positions; the document model and
`renderWith`; and a table of well-formed and not-well-formed documents arranged
by the XML 1.0 and Namespaces productions they exercise, together with
generated trees and damaged input (`parse` raises nothing but `Xml`); and
generated checks of error positions over mixed line ends, of `renderWith`
and `renderDocument` reading back, and of the serializer and `normalize` on
20,000 levels and 200,000 nodes.

## License

[MIT](LICENSE).
