(* test_conformance.sml -- well-formedness cases arranged by the production
   or constraint of XML 1.0 (Fifth Edition) and Namespaces in XML 1.0 (Third
   Edition) that each one exercises, plus generated documents.

   The cases were written for this library from the text of the two
   recommendations. They follow the plan of the W3C conformance suite (not
   well-formed input must be refused, well-formed input must be accepted and
   survive a round trip) but none of its files is reproduced here. *)

structure ConformanceTests =
struct
  structure X = Xml
  open Support
  open Support2

  (* (label, document): each must make `parse` raise `Xml`. *)
  val notWellFormed =
    [ (* [1] document, [39] element *)
      ("[1] empty document", "")
    , ("[1] white space only", " \n\t ")
    , ("[1] character data only", "text")
    , ("[1] two root elements", "<a/><b/>")
    , ("[1] text after the root", "<a/>x")
    , ("[1] text before the root", "x<a/>")
    , ("[1] end tag only", "</a>")
    , ("[1] reference after the root", "<a/>&amp;")
    , ("[1] CDATA after the root", "<a/><![CDATA[x]]>")
    , ("[1] CDATA before the root", "<![CDATA[x]]><a/>")
    , ("[39] no end tag", "<a>")
    , ("[39] wrong end tag", "<a></b>")
    , ("[39] end tags crossed", "<a><b></a></b>")
    , ("[39] names differ in case", "<A></a>")
    , ("[39] end tag written with another prefix for the same namespace",
       "<p:a xmlns:p='u' xmlns:q='u'></q:a>")
    , ("[39] one end tag too many", "<a></a></a>")
      (* [40] STag, [41] Attribute, [42] ETag, [44] EmptyElemTag *)
    , ("[40] tag cut off after the name", "<a")
    , ("[40] tag cut off after the slash", "<a/")
    , ("[40] space before the name", "< a/>")
    , ("[40] no name", "<>")
    , ("[40] no name, empty-element form", "</>")
    , ("[44] space between slash and bracket", "<a/ >")
    , ("[42] end tag cut off", "<a></a")
    , ("[42] space before the name in an end tag", "<a></ a>")
    , ("[42] attribute in an end tag", "<a></a b='c'>")
    , ("[42] slash at the end of an end tag", "<a></a/>")
    , ("[41] attribute without a value", "<a b/>")
    , ("[41] attribute with = and nothing else", "<a b=/>")
    , ("[41] unquoted value", "<a b=c/>")
    , ("[41] value without a name", "<a ='c'/>")
    , ("[41] two = signs", "<a b=='c'/>")
    , ("[40] no white space between attributes", "<a b='1'c='2'/>")
    , ("[40] no white space between name and attribute value start", "<a'b'/>")
    , ("[40] WFC unique attribute", "<a b='1' b='2'/>")
    , ("[40] WFC unique attribute, other quotes", "<a b='1' c='3' b=\"2\"/>")
      (* [10] AttValue *)
    , ("[10] value not closed", "<a b='c/>")
    , ("[10] value closed by the other quote", "<a b='c\"/>")
    , ("[10] < in a value", "<a b='<'/>")
    , ("[10] < in a value after text", "<a b=\"x<y\"/>")
    , ("[10] bare & in a value", "<a b='&'/>")
    , ("[10] unknown entity in a value", "<a b='&nope;'/>")
    , ("[10] forbidden character reference in a value", "<a b='&#1;'/>")
      (* [4] NameStartChar, [4a] NameChar, [5] Name *)
    , ("[5] name starting with a digit", "<1a/>")
    , ("[5] name starting with a hyphen", "<-a/>")
    , ("[5] name starting with a full stop", "<.a/>")
    , ("[5] name with an exclamation mark", "<a!b/>")
    , ("[5] name with a comma", "<a,b/>")
    , ("[5] name with a percent sign", "<a%/>")
    , ("[5] name starting with U+00B7", "<\194\183a/>")
    , ("[5] name starting with a combining mark", "<\204\128a/>")
    , ("[5] name with U+00D7", "<a\195\151/>")
    , ("[5] attribute name starting with a digit", "<a 1b='c'/>")
    , ("[5] attribute name with a semicolon", "<a b;='c'/>")
      (* [2] Char *)
    , ("[2] NUL", "<a>\000</a>")
    , ("[2] U+0001", "<a>\001</a>")
    , ("[2] U+0008 in an attribute value", "<a b='\008'/>")
    , ("[2] form feed", "<a>\012</a>")
    , ("[2] U+001F in a comment", "<a><!--\031--></a>")
    , ("[2] escape character in CDATA", "<a><![CDATA[\027]]></a>")
    , ("[2] U+FFFE", "<a>\239\191\190</a>")
    , ("[2] U+FFFF", "<a>\239\191\191</a>")
    , ("[2] an encoded surrogate", "<a>\237\160\128</a>")
    , ("[2] byte that is never valid UTF-8", "<a>\255</a>")
    , ("[2] overlong encoding", "<a>\192\128</a>")
    , ("[2] sequence cut short", "<a>\226\130</a>")
    , ("[2] continuation byte alone", "<a>\128</a>")
    , ("[2] code point above U+10FFFF", "<a>\244\144\128\128</a>")
    , ("[2] forbidden character after the root", "<a/>\000")
      (* [66] CharRef, [68] EntityRef *)
    , ("[68] bare &", "<a>&</a>")
    , ("[68] & and ;", "<a>&;</a>")
    , ("[68] reference not closed", "<a>&amp</a>")
    , ("[68] space inside a reference", "<a>& amp;</a>")
    , ("[68] WFC entity declared", "<a>&nbsp;</a>")
    , ("[68] predefined name in capitals", "<a>&LT;</a>")
    , ("[66] no digits", "<a>&#;</a>")
    , ("[66] no hex digits", "<a>&#x;</a>")
    , ("[66] capital X", "<a>&#X41;</a>")
    , ("[66] letter among decimal digits", "<a>&#6a;</a>")
    , ("[66] bad hex digit", "<a>&#xg;</a>")
    , ("[66] space inside", "<a>&# 65;</a>")
    , ("[66] sign", "<a>&#-65;</a>")
    , ("[66] WFC legal character: zero", "<a>&#0;</a>")
    , ("[66] WFC legal character: U+0008", "<a>&#8;</a>")
    , ("[66] WFC legal character: U+FFFE", "<a>&#xFFFE;</a>")
    , ("[66] WFC legal character: surrogate", "<a>&#xD800;</a>")
    , ("[66] WFC legal character: above U+10FFFF", "<a>&#x110000;</a>")
    , ("[66] WFC legal character: far above", "<a>&#99999999999999999999999;</a>")
      (* [14] CharData *)
    , ("[14] ]]> in character data", "<a>]]></a>")
    , ("[14] ]]> after text", "<a>x]]>y</a>")
    , ("[14] < in character data", "<a>1 < 2</a>")
      (* [15] Comment *)
    , ("[15] -- in a comment", "<a><!-- a -- b --></a>")
    , ("[15] comment ending in --->", "<a><!-- a ---></a>")
    , ("[15] comment not closed", "<a><!-- a </a>")
    , ("[15] comment opened with one hyphen", "<a><!- a --></a>")
    , ("[15] comment not closed, in the prolog", "<!-- a <a/>")
    , ("[15] comment inside a tag", "<a <!-- c --> />")
      (* [16] PI, [17] PITarget *)
    , ("[16] processing instruction not closed", "<a><?p x></a>")
    , ("[16] no target", "<a><? x?></a>")
    , ("[16] no target at all", "<a><??></a>")
    , ("[17] target starting with a digit", "<a><?1p?></a>")
    , ("[17] target xml inside the root", "<a><?xml version='1.0'?></a>")
    , ("[17] target XML in capitals", "<a><?XML x?></a>")
    , ("[17] target xMl in the prolog", "<?p?><?xMl x?><a/>")
    , ("[17] target xml after the root", "<a/><?xml version='1.0'?>")
      (* [18] CDSect *)
    , ("[18] CDATA not closed", "<a><![CDATA[x</a>")
    , ("[18] CDATA in lower case", "<a><![cdata[x]]></a>")
    , ("[18] space inside the CDATA opening", "<a><![CDATA [x]]></a>")
    , ("[18] CDATA closed with a space", "<a><![CDATA[x]] ></a>")
      (* [22] prolog, [23] XMLDecl, [28] doctypedecl *)
    , ("[23] white space before the XML declaration", " <?xml version='1.0'?><a/>")
    , ("[23] comment before the XML declaration", "<!--c--><?xml version='1.0'?><a/>")
    , ("[23] two XML declarations", "<?xml version='1.0'?><?xml version='1.0'?><a/>")
    , ("[28] two document type declarations", "<!DOCTYPE a><!DOCTYPE a><a/>")
    , ("[28] document type declaration after the root", "<a/><!DOCTYPE a>")
    , ("[28] document type declaration inside the root", "<a><!DOCTYPE a></a>")
    , ("[28] internal subset not closed", "<!DOCTYPE a [<!ELEMENT a EMPTY><a/>")
    , ("[28] literal not closed in the internal subset", "<!DOCTYPE a [<!ENTITY e \"x]><a/>")
    , ("[28] comment not closed in the internal subset", "<!DOCTYPE a [<!-- x ]><a/>")
    , ("[28] document type declaration with no root after it", "<!DOCTYPE a>")
    , ("[29] markup declaration in content", "<a><!ELEMENT b EMPTY></a>")
    , ("[29] markup declaration in the prolog, outside a DOCTYPE", "<!ELEMENT a EMPTY><a/>")
      (* Namespaces in XML 1.0 *)
    , ("NS [7] two colons", "<a:b:c xmlns:a='u'/>")
    , ("NS [7] empty prefix", "<:a/>")
    , ("NS [7] empty local part", "<a: xmlns:a='u'/>")
    , ("NS [7] local part starting with a digit", "<a:1 xmlns:a='u'/>")
    , ("NS [7] attribute with two colons", "<a xmlns:b='u' b:c:d='1'/>")
    , ("NSC prefix declared: element", "<p:a/>")
    , ("NSC prefix declared: nested element", "<a><p:b/></a>")
    , ("NSC prefix declared: attribute", "<a p:b='1'/>")
    , ("NSC prefix declared: declared on a sibling only", "<a><b xmlns:p='u'/><p:c/></a>")
    , ("NSC prefix declared: declared on a child only", "<p:a><b xmlns:p='u'/></p:a>")
    , ("NSC no prefix undeclaring", "<a xmlns:p=''/>")
    , ("NSC reserved: xml bound to another name", "<a xmlns:xml='urn:x'/>")
    , ("NSC reserved: another prefix bound to the xml namespace",
       "<a xmlns:p='http://www.w3.org/XML/1998/namespace'/>")
    , ("NSC reserved: the xml namespace as default",
       "<a xmlns='http://www.w3.org/XML/1998/namespace'/>")
    , ("NSC reserved: xmlns declared", "<a xmlns:xmlns='urn:x'/>")
    , ("NSC reserved: xmlns declared with its own name",
       "<a xmlns:xmlns='http://www.w3.org/2000/xmlns/'/>")
    , ("NSC reserved: a prefix bound to the xmlns namespace",
       "<a xmlns:p='http://www.w3.org/2000/xmlns/'/>")
    , ("NSC reserved: the xmlns namespace as default", "<a xmlns='http://www.w3.org/2000/xmlns/'/>")
    , ("NSC reserved: element with the xmlns prefix", "<xmlns:a/>")
    , ("NSC attributes unique: two prefixes, one namespace",
       "<a xmlns:p='u' xmlns:q='u' p:b='1' q:b='2'/>")
    , ("NSC attributes unique: the same declaration twice", "<a xmlns:p='u' xmlns:p='u'/>")
    , ("NSC attributes unique: default declared twice", "<a xmlns='u' xmlns='v'/>") ]

  (* (label, document, what `render` must write for it). *)
  val wellFormed =
    [ ("[44] empty-element tag", "<a/>", "<a/>")
    , ("[39] start and end tag", "<a></a>", "<a/>")
    , ("[40] white space before > in both tags", "<a >x</a\n>", "<a>x</a>")
    , ("[44] white space before />", "<a\t/>", "<a/>")
    , ("[41] white space around =", "<a\n b = 'c'\t/>", "<a b=\"c\"/>")
    , ("[10] each quote inside the other", "<a b=\"'\" c='\"'/>", "<a b=\"'\" c=\"&quot;\"/>")
    , ("[10] > in a value", "<a b='>'/>", "<a b=\"&gt;\"/>")
    , ("[10] empty value", "<a b=''/>", "<a b=\"\"/>")
    , ("[10] references in a value", "<a b='&lt;&amp;&#65;&#x42;'/>", "<a b=\"&lt;&amp;AB\"/>")
    , ("[68] the five predefined entities", "<a>&lt;&gt;&amp;&quot;&apos;</a>", "<a>&lt;&gt;&amp;\"'</a>")
    , ("[66] decimal and hex references", "<a>&#65;&#x42;&#x63;&#x4A;&#x4a;</a>", "<a>ABcJJ</a>")
    , ("[66] leading zeros", "<a>&#0000000000065;&#x0000041;</a>", "<a>AA</a>")
    , ("[66] the last code point", "<a>&#x10FFFF;</a>", "<a>\244\143\191\191</a>")
    , ("[66] U+FFFD, the last before the excluded pair", "<a>&#xFFFD;</a>", "<a>\239\191\189</a>")
    , ("[66] U+E000, the first after the surrogates", "<a>&#xE000;</a>", "<a>\238\128\128</a>")
    , ("[66] U+D7FF, the last before the surrogates", "<a>&#xD7FF;</a>", "<a>\237\159\191</a>")
    , ("[66] a reference to <", "<a>&#60;b&#62;</a>", "<a>&lt;b&gt;</a>")
    , ("[66] a reference to &", "<a>&#38;amp;</a>", "<a>&amp;amp;</a>")
    , ("[2] tab and line feed", "<a>\t\n</a>", "<a>\t\n</a>")
    , ("[2] U+007F", "<a>\127</a>", "<a>\127</a>")
    , ("[2] U+0085 and U+2028 are ordinary characters", "<a>\194\133\226\128\168</a>",
       "<a>\194\133\226\128\168</a>")
    , ("[2] four-byte character", "<a>\240\159\152\128</a>", "<a>\240\159\152\128</a>")
    , ("2.11 CRLF and CR become LF", "<a>x\r\ny\rz\r\n\r\n</a>", "<a>x\ny\nz\n\n</a>")
    , ("2.11 a CR given as a reference stays", "<a>&#13;</a>", "<a>&#13;</a>")
    , ("2.11 CRLF inside a tag", "<a\r\nb='1'\r\n/>", "<a b=\"1\"/>")
    , ("3.3.3 white space in a value becomes spaces", "<a b='x\ty\nz\r\nw'/>", "<a b=\"x y z w\"/>")
    , ("3.3.3 referenced white space stays", "<a b='&#9;&#10;&#13;&#32;'/>", "<a b=\"&#9;&#10;&#13; \"/>")
    , ("[14] > in character data", "<a>></a>", "<a>&gt;</a>")
    , ("[14] ]] in character data", "<a>]]</a>", "<a>]]</a>")
    , ("[14] ]> in character data", "<a>]></a>", "<a>]&gt;</a>")
    , ("[14] ] ]> in character data", "<a>] ]></a>", "<a>] ]&gt;</a>")
    , ("[14] quotes in character data", "<a>\"'</a>", "<a>\"'</a>")
    , ("[15] empty comment", "<a><!----></a>", "<a><!----></a>")
    , ("[15] single hyphens in a comment", "<a><!-- a - b -c --></a>", "<a><!-- a - b -c --></a>")
    , ("[15] markup in a comment is not markup", "<a><!-- <b> &nope; ]]> <?p?> --></a>",
       "<a><!-- <b> &nope; ]]> <?p?> --></a>")
    , ("[18] empty CDATA", "<a><![CDATA[]]></a>", "<a><![CDATA[]]></a>")
    , ("[18] markup in CDATA is not markup", "<a><![CDATA[<b>&amp;<!-- -->]]></a>",
       "<a><![CDATA[<b>&amp;<!-- -->]]></a>")
    , ("[18] ] and ]] in CDATA", "<a><![CDATA[]]]]]></a>", "<a><![CDATA[]]]]]></a>")
    , ("[18] ]> and > in CDATA", "<a><![CDATA[]>>]]></a>", "<a><![CDATA[]>>]]></a>")
    , ("[18] <![CDATA[ inside CDATA", "<a><![CDATA[<![CDATA[]]></a>", "<a><![CDATA[<![CDATA[]]></a>")
    , ("[16] processing instructions in content are skipped", "<a><?p?><b/><?q a ?></a>",
       "<a><b/></a>")
    , ("[16] a target that merely starts with xml", "<a><?xml-stylesheet x?><?xmlfoo?></a>", "<a/>")
    , ("[16] ? and > inside a processing instruction", "<a><?p a?b>c ?></a>", "<a/>")
    , ("[5] underscore, hyphen, full stop, digit", "<_a.b-c1/>", "<_a.b-c1/>")
    , ("[5] non-ASCII letters", "<\195\169l\195\169ment \206\177='1'/>", "<\195\169l\195\169ment \206\177=\"1\"/>")
    , ("[5] U+00B7 and a combining mark after the first character", "<a\194\183\204\128/>",
       "<a\194\183\204\128/>")
    , ("[5] CJK name", "<\228\184\173\230\150\135/>", "<\228\184\173\230\150\135/>")
    , ("[5] a name from the supplementary planes", "<\240\144\128\128/>", "<\240\144\128\128/>")
    , ("[43] mixed content", "<a>x<b>y</b>z<c/>w</a>", "<a>x<b>y</b>z<c/>w</a>")
    , ("[43] white space is kept", "<a> <b> </b> </a>", "<a> <b> </b> </a>")
    , ("[22] XML declaration", "<?xml version='1.0'?><a/>", "<a/>")
    , ("[22] XML declaration after a byte order mark", "\239\187\191<?xml version='1.0'?><a/>", "<a/>")
    , ("[22] byte order mark alone", "\239\187\191<a/>", "<a/>")
    , ("[27] comments and processing instructions around the root",
       "<!-- a --><?p?>\n<a/>\n<!-- b --><?q?>\n", "<a/>")
    , ("[28] document type declaration, name only", "<!DOCTYPE a><a/>", "<a/>")
    , ("[28] system identifier", "<!DOCTYPE a SYSTEM \"a.dtd\"><a/>", "<a/>")
    , ("[28] public identifier with > in a literal", "<!DOCTYPE a PUBLIC '-//X//Y>' \"a>b.dtd\"><a/>", "<a/>")
    , ("[28] internal subset", "<!DOCTYPE a [\n<!ELEMENT a (b*)>\n<!ATTLIST a x CDATA #IMPLIED>\n]>\n<a/>", "<a/>")
    , ("[28] ]> inside a literal in the internal subset", "<!DOCTYPE a [<!ENTITY e \"]>\">]><a/>", "<a/>")
    , ("[28] ]> inside a single-quoted literal", "<!DOCTYPE a [<!ENTITY e ']>'>]><a/>", "<a/>")
    , ("[28] ]> inside a comment in the internal subset", "<!DOCTYPE a [<!-- ]> -->]><a/>", "<a/>")
    , ("[28] ]> inside a processing instruction in the internal subset", "<!DOCTYPE a [<?p ]> ?>]><a/>", "<a/>")
    , ("[28] quote inside a comment in the internal subset", "<!DOCTYPE a [<!-- it's -->]><a/>", "<a/>")
    , ("[28] comments on both sides of the declaration", "<!--a--><!DOCTYPE a><!--b--><a/>", "<a/>")
    , ("NS prefixed element", "<p:a xmlns:p='u'/>", "<p:a xmlns:p=\"u\"/>")
    , ("NS default namespace", "<a xmlns='u'><b/></a>", "<a xmlns=\"u\"><b/></a>")
    , ("NS default namespace undeclared", "<a xmlns='u'><b xmlns=''/></a>", "<a xmlns=\"u\"><b xmlns=\"\"/></a>")
    , ("NS default namespace overridden by a child", "<a xmlns='u'><b xmlns='v'><c/></b></a>",
       "<a xmlns=\"u\"><b xmlns=\"v\"><c/></b></a>")
    , ("NS prefix rebound by a child", "<p:a xmlns:p='u'><p:b xmlns:p='v'/></p:a>",
       "<p:a xmlns:p=\"u\"><p:b xmlns:p=\"v\"/></p:a>")
    , ("NS declaration after its use in the same tag", "<p:a p:b='1' xmlns:p='u'/>",
       "<p:a p:b=\"1\" xmlns:p=\"u\"/>")
    , ("NS the xml prefix needs no declaration", "<a xml:lang='en' xml:space='preserve'/>",
       "<a xml:lang=\"en\" xml:space=\"preserve\"/>")
    , ("NS the xml prefix declared with its own name",
       "<a xmlns:xml='http://www.w3.org/XML/1998/namespace' xml:lang='en'/>",
       "<a xmlns:xml=\"http://www.w3.org/XML/1998/namespace\" xml:lang=\"en\"/>")
    , ("NS same local name, prefixed and not", "<a xmlns:p='u' b='1' p:b='2'/>",
       "<a xmlns:p=\"u\" b=\"1\" p:b=\"2\"/>")
    , ("NS same local name in two namespaces", "<a xmlns:p='u' xmlns:q='v' p:b='1' q:b='2'/>",
       "<a xmlns:p=\"u\" xmlns:q=\"v\" p:b=\"1\" q:b=\"2\"/>")
    , ("NS default namespace does not apply to attributes", "<a xmlns='u' xmlns:p='u' b='1' p:b='2'/>",
       "<a xmlns=\"u\" xmlns:p=\"u\" b=\"1\" p:b=\"2\"/>")
    , ("NS two prefixes for one namespace: the later declaration is written", "<p:a xmlns:p='u' xmlns:q='u'><q:b></q:b></p:a>",
       "<q:a xmlns:p=\"u\" xmlns:q=\"u\"><q:b/></q:a>") ]

  (* ---- generated documents ---- *)

  val names = ["a", "b", "item", "x-y", "_n", "\195\169"]
  val pieces = ["t", "x y", "<", ">", "&", "\"", "'", "]]", "\r", "\n", "\t", " ", "\206\187",
                "\240\159\152\128", "-", "&amp;", "1"]

  fun chars r alphabet n = String.concat (List.tabulate (n, fn _ => pick r alphabet))

  (* A tree as `parse` would return it: namespace declarations in `attrs`,
     every `ns` the one its name resolves to, no empty or neighbouring text.
     `solid` keeps text from being white space only. *)
  fun genElement (r, solid, depth, dflt, bound) =
    let
      val declare = next r 6
      val attrsNs =
        if declare = 0 then [("xmlns", "urn:" ^ Int.toString (next r 2))]
        else if declare = 1 then [("xmlns:p" ^ Int.toString (next r 2), "urn:" ^ Int.toString (next r 3))]
        else if declare = 2 andalso Option.isSome dflt then [("xmlns", "")]
        else []
      val dflt = case attrsNs of
                     [("xmlns", "")] => NONE
                   | [("xmlns", u)] => SOME u
                   | _ => dflt
      val bound = case attrsNs of
                      [(k, u)] => if k = "xmlns" then bound
                                  else (String.extract (k, 6, NONE), u)
                                       :: List.filter (fn (p, _) => "xmlns:" ^ p <> k) bound
                    | _ => bound
      val ns = if List.null bound orelse next r 3 > 0 then dflt
               else SOME (#2 (pick r bound))
      val plainAttrs =
        List.map (fn k => (k, chars r pieces (next r 4)))
          (List.filter (fn _ => next r 3 = 0) ["id", "k", "\206\177"])
      val prefixed =
        if List.null bound orelse next r 3 > 0 then []
        else [(#1 (hd bound) ^ ":q", chars r pieces (next r 3))]
      fun kid prevText =
        case next r 6 of
            0 => if prevText then NONE
                 else SOME (X.Text ((if solid then "t" else "") ^ chars r pieces (1 + next r 4)))
          | 1 => SOME (X.Comment (chars r ["c", " ", "<", "&", "]]>", "\206\187"] (next r 4)))
          | 2 => SOME (X.CData (chars r ["d", " ", "<", "&", "]", "]]", "\n", "-->"] (next r 4)))
          | _ => if depth >= 4 then NONE else SOME (genElement (r, solid, depth + 1, dflt, bound))
      fun kids (0, _, acc) = List.rev acc
        | kids (k, prevText, acc) =
            (case kid prevText of
                 NONE => kids (k - 1, prevText, acc)
               | SOME n => kids (k - 1, case n of X.Text _ => true | _ => false, n :: acc))
    in
      X.Element { name = pick r names, ns = ns, attrs = attrsNs @ plainAttrs @ prefixed
                , children = kids (next r 5, false, []) }
    end

  fun gen (r, solid) = genElement (r, solid, 0, NONE, [])

  fun stripBlank (X.Element { name, ns, attrs, children }) =
        X.Element { name = name, ns = ns, attrs = attrs
                  , children = List.map stripBlank
                      (List.filter (fn X.Text t => not (CharVector.all Char.isSpace t) | _ => true)
                                   children) }
    | stripBlank n = n

  (* Count how many of `n` generated cases satisfy `ok`, reporting the first
     that does not. *)
  fun forAll name (n, seed) ok =
    let
      val r = rng seed
      fun loop (i, failed) =
        if i >= n then failed
        else
          let val good = ok r handle _ => false
          in loop (i + 1, if good then failed else failed + 1) end
    in
      Harness.checkInt name (0, loop (0, 0))
    end

  fun run () =
    let
      val _ = Harness.section "not well-formed documents are refused with Xml"
      val () = List.app (fn (label, src) => raisesXml label (fn () => X.parse src)) notWellFormed
      val () = Harness.check "parseOpt returns NONE for each"
                 (List.all (fn (_, src) => X.parseOpt src = NONE) notWellFormed)
      val () = Harness.check "parseResult reports each with a position inside it"
                 (List.all (fn (_, src) =>
                              case X.parseResult src of
                                  X.Error { offset, line, col, ... } =>
                                    offset >= 0 andalso offset <= String.size src
                                    andalso line >= 1 andalso col >= 1
                                | X.Ok _ => false)
                           notWellFormed)
      val () = Harness.check "parseDocument refuses each as well"
                 (List.all (fn (_, src) =>
                              (ignore (X.parseDocument src); false) handle X.Xml _ => true | _ => false)
                           notWellFormed)

      val _ = Harness.section "well-formed documents are read, and written in one form"
      val () = List.app
                 (fn (label, src, out) =>
                    Harness.checkString label
                      (out, X.render (X.parse src) handle X.Xml m => "Xml: " ^ m))
                 wellFormed
      val () = Harness.check "each output reads back as the same tree"
                 (List.all (fn (_, src, _) =>
                              let val d = X.parse src in X.parse (X.render d) = d end
                              handle _ => false)
                           wellFormed)
      val () = Harness.check "each output is a fixed point of parse and render"
                 (List.all (fn (_, _, out) => (X.render (X.parse out) = out) handle _ => false)
                           wellFormed)
      val () = Harness.check "parseDocument finds the same root"
                 (List.all (fn (_, src, _) =>
                              (#root (X.parseDocument src) = X.parse src) handle _ => false)
                           wellFormed)

      val _ = Harness.section "depth and size"
      fun nest k = String.concat (List.tabulate (k, fn _ => "<d>"))
                   ^ String.concat (List.tabulate (k, fn _ => "</d>"))
      val deep = X.parse (nest 3000)
      val () = Harness.checkInt "3000 levels of nesting" (3000, List.length (X.byName "d" deep))
      val () = Harness.check "and back out again"
                 (X.render deep = String.concat (List.tabulate (2999, fn _ => "<d>")) ^ "<d/>"
                                  ^ String.concat (List.tabulate (2999, fn _ => "</d>")))
      val wide = X.parse ("<r>" ^ String.concat (List.tabulate (20000, fn i => "<i n='" ^ Int.toString i ^ "'/>")) ^ "</r>")
      val () = Harness.checkInt "20000 siblings" (20000, List.length (X.children wide))
      val () = checkOpt "the last sibling" (SOME "19999", X.getAttr (List.last (X.children wide)) "n")

      val _ = Harness.section "generated trees"
      val () = Harness.check "the generator makes trees of some size"
                 (let val r = rng 11
                  in List.foldl (fn (_, k) => X.fold (fn (_, j) => j + 1) k (gen (r, false))) 0
                                (List.tabulate (50, fn i => i)) > 300
                  end)
      val () = forAll "parse (render d) = d for 400 generated trees" (400, 1)
                 (fn r => let val d = gen (r, false) in X.parse (X.render d) = d end)
      val () = forAll "render is a fixed point after one round" (200, 2)
                 (fn r => let val s = X.render (gen (r, false)) in X.render (X.parse s) = s end)
      val () = forAll "normalize leaves a generated tree alone" (200, 3)
                 (fn r => let val d = gen (r, false) in X.normalize d = d end)
      val () = forAll "indented output reads back equal, white space aside" (300, 4)
                 (fn r => let val d = gen (r, true)
                          in stripBlank (X.parse (X.renderWith { indent = SOME 2, declaration = true } d)) = d end)
      val () = forAll "renderDocument round trip with generated roots" (200, 5)
                 (fn r =>
                    let val d = { decl = SOME { version = "1.0", encoding = SOME "UTF-8", standalone = NONE }
                                , doctype = SOME "a", before = [X.MiscComment "b", X.MiscPI ("p", "d")]
                                , root = gen (r, false), after = [X.MiscPI ("q", "")] }
                    in X.parseDocument (X.renderDocument d) = d end)
      val () = forAll "findAllNs scopes resolve every generated element name" (200, 6)
                 (fn r =>
                    List.all (fn (sc, X.Element { ns, attrs, ... }) =>
                                 (* the namespace is the default or bound to some prefix in scope *)
                                 (ns = X.defaultNs sc
                                  orelse List.exists (fn p => X.lookupPrefix sc p = ns) ["p0", "p1"])
                                 andalso List.length (X.attrsNs sc (X.elem "e" attrs [])) = List.length attrs
                               | _ => true)
                             (X.findAllNs (fn _ => true) (gen (r, false))))

      val _ = Harness.section "arbitrary input raises nothing but Xml"
      val soup = ["<", ">", "/", "a", "b", " ", "=", "'", "\"", "&", ";", "#", "x", "!", "-", "[", "]",
                  "?", ":", "xmlns", "CDATA", "DOCTYPE", "\n", "\r", "\000", "\255", "\206\187", "\237\160\128",
                  "<a>", "</a>", "<!--", "-->", "<![CDATA[", "]]>", "<?", "?>", "&#", "&amp;", "1"]
      val () = forAll "2000 strings of markup fragments" (2000, 7)
                 (fn r => outcome (chars r soup (next r 12)) <> "other")
      val () = forAll "1000 strings of arbitrary bytes" (1000, 8)
                 (fn r => outcome (String.implode (List.tabulate (next r 24, fn _ => chr (next r 256)))) <> "other")
      val () = forAll "1000 generated documents with one byte changed" (1000, 9)
                 (fn r =>
                    let
                      val s = X.render (gen (r, false))
                      val i = next r (String.size s)
                      val c = String.str (chr (next r 256))
                      val damaged = String.substring (s, 0, i) ^ c ^ String.extract (s, i + 1, NONE)
                    in
                      outcome damaged <> "other"
                      andalso (case X.parseResult damaged of
                                   X.Ok n => n = X.parse damaged
                                 | X.Error { offset, ... } => offset >= 0 andalso offset <= String.size damaged)
                    end)
      val () = forAll "1000 generated documents cut short" (1000, 10)
                 (fn r =>
                    let val s = X.render (gen (r, false))
                        val cut = String.substring (s, 0, next r (String.size s))
                    in outcome cut = "Xml" end)
    in
      ()
    end
end
