(* test_document.sml -- the document model and the serializer options. *)

structure DocumentTests =
struct
  structure X = Xml
  open Support
  open Support2

  fun showMisc (X.MiscComment c) = "comment[" ^ c ^ "]"
    | showMisc (X.MiscPI (t, d)) = "pi[" ^ t ^ "|" ^ d ^ "]"

  fun showDecl NONE = "none"
    | showDecl (SOME { version, encoding, standalone }) =
        version ^ "/" ^ (case encoding of NONE => "-" | SOME e => e)
        ^ "/" ^ (case standalone of NONE => "-" | SOME true => "yes" | SOME false => "no")

  fun declOf src = showDecl (#decl (X.parseDocument src))

  fun plain root : X.document =
    { decl = NONE, doctype = NONE, before = [], root = root, after = [] }

  fun run () =
    let
      val _ = Harness.section "parseDocument"

      val src =
        "<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n\
        \<!-- first -->\n\
        \<?xml-stylesheet href=\"a.xsl\" type=\"text/xsl\"?>\n\
        \<!DOCTYPE note [\n  <!ELEMENT note (#PCDATA)>\n  <!ENTITY e \"]>\">\n]>\n\
        \<!-- second -->\n\
        \<note>hi</note>\n\
        \<?end?>\n\
        \<!-- last -->\n"
      val doc = X.parseDocument src
      val () = Harness.checkString "declaration" ("1.0/UTF-8/yes", showDecl (#decl doc))
      val () = checkOpt "doctype text"
                 (SOME "note [\n  <!ELEMENT note (#PCDATA)>\n  <!ENTITY e \"]>\">\n]",
                  #doctype doc)
      val () = Harness.checkStringList "items before the root"
                 (["comment[ first ]", "pi[xml-stylesheet|href=\"a.xsl\" type=\"text/xsl\"]",
                   "comment[ second ]"],
                  List.map showMisc (#before doc))
      val () = Harness.checkStringList "items after the root"
                 (["pi[end|]", "comment[ last ]"], List.map showMisc (#after doc))
      val () = checkNode "root is what parse returns" (X.parse src, #root doc)

      val bare = X.parseDocument "<a/>"
      val () = Harness.check "a bare element: nothing around it"
                 (bare = plain (X.elem "a" [] []))
      val () = Harness.checkString "no declaration" ("none", declOf "<a/>")
      val () = Harness.checkString "version only" ("1.0/-/-", declOf "<?xml version='1.0'?><a/>")
      val () = Harness.checkString "version 1.1, spaces around =, standalone no"
                 ("1.1/utf-8/no",
                  declOf "<?xml version = '1.1' encoding = \"utf-8\" standalone = 'no' ?><a/>")
      val () = Harness.checkString "standalone without encoding"
                 ("1.0/-/yes", declOf "<?xml version=\"1.0\" standalone=\"yes\"?><a/>")
      val () = Harness.checkString "declaration after a byte order mark"
                 ("1.0/-/-", declOf "\239\187\191<?xml version=\"1.0\"?><a/>")
      val () = Harness.checkString "ISO-8859-1 is reported as declared"
                 ("1.0/ISO-8859-1/-", declOf "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a>\233</a>")
      val () = Harness.checkString "and its text is converted"
                 ("\195\169",
                  X.textContent (#root (X.parseDocument
                    "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a>\233</a>")))
      val () = checkOpt "doctype with an external id"
                 (SOME "html PUBLIC \"-//W3C//DTD XHTML 1.0 Strict//EN\" \"x>y.dtd\"",
                  #doctype (X.parseDocument
                    "<!DOCTYPE html PUBLIC \"-//W3C//DTD XHTML 1.0 Strict//EN\" \"x>y.dtd\"><html/>"))
      val () = checkOpt "doctype, name only" (SOME "a", #doctype (X.parseDocument "<!DOCTYPE   a><a/>"))
      val () = Harness.checkStringList "processing instruction data keeps inner spacing"
                 (["pi[p|a  b ]"], List.map showMisc (#before (X.parseDocument "<?p   a  b ?><a/>")))
      val () = Harness.checkStringList "comments inside the DOCTYPE are not listed"
                 ([], List.map showMisc (#before (X.parseDocument "<!DOCTYPE a [<!-- c --><?p?>]><a/>")))

      val _ = Harness.section "malformed XML declarations"

      val badDecls =
        [ ("no version", "<?xml encoding='UTF-8'?><a/>")
        , ("nothing in it", "<?xml ?><a/>")
        , ("version 2.0", "<?xml version='2.0'?><a/>")
        , ("version 1.", "<?xml version='1.'?><a/>")
        , ("version 1.x", "<?xml version='1.x'?><a/>")
        , ("unquoted version", "<?xml version=1.0?><a/>")
        , ("mismatched quotes", "<?xml version='1.0\"?><a/>")
        , ("encoding before version", "<?xml encoding='UTF-8' version='1.0'?><a/>")
        , ("standalone before encoding", "<?xml version='1.0' standalone='yes' encoding='UTF-8'?><a/>")
        , ("standalone maybe", "<?xml version='1.0' standalone='maybe'?><a/>")
        , ("standalone YES", "<?xml version='1.0' standalone='YES'?><a/>")
        , ("no space before encoding", "<?xml version='1.0'encoding='UTF-8'?><a/>")
        , ("encoding name starting with a digit", "<?xml version='1.0' encoding='8859'?><a/>")
        , ("empty encoding name", "<?xml version='1.0' encoding=''?><a/>")
        , ("encoding name with a space", "<?xml version='1.0' encoding='UTF 8'?><a/>")
        , ("unknown pseudo-attribute", "<?xml version='1.0' foo='bar'?><a/>")
        , ("version twice", "<?xml version='1.0' version='1.0'?><a/>") ]
      val () = List.app
                 (fn (name, s) =>
                    raisesXmlMsg ("parseDocument: " ^ name)
                      ("malformed XML declaration", fn () => X.parseDocument s))
                 badDecls
      val () = Harness.check "parse still skips all of them unread"
                 (List.all (fn (_, s) => X.parse s = X.elem "a" [] []) badDecls)
      val () = Harness.checkString "parseDocumentResult locates the declaration"
                 ("1:22: malformed XML declaration",
                  case X.parseDocumentResult "<?xml version='2.0'?>\n<a/>" of
                      X.Error e => X.errorToString e
                    | X.Ok _ => "ok")
      val () = Harness.check "parseDocumentResult Ok"
                 (case X.parseDocumentResult src of X.Ok d => d = doc | X.Error _ => false)
      val () = raisesXmlMsg "other errors are the ones parse raises"
                 ("missing root element", fn () => X.parseDocument "<?xml version='1.0'?>")

      val _ = Harness.section "renderDocument"

      val () = Harness.checkString "exact output"
                 ("<?xml version=\"1.0\" encoding=\"UTF-8\" standalone=\"yes\"?>\n\
                  \<!DOCTYPE note [\n  <!ELEMENT note (#PCDATA)>\n  <!ENTITY e \"]>\">\n]>\n\
                  \<!-- first -->\n\
                  \<?xml-stylesheet href=\"a.xsl\" type=\"text/xsl\"?>\n\
                  \<!-- second -->\n\
                  \<note>hi</note>\n\
                  \<?end?>\n\
                  \<!-- last -->",
                  X.renderDocument doc)
      val () = Harness.check "parseDocument (renderDocument d) = d"
                 (X.parseDocument (X.renderDocument doc) = doc)
      val () = Harness.checkString "a plain document renders as its root"
                 ("<a><b/></a>", X.renderDocument (plain (X.parse "<a><b/></a>")))
      val () = Harness.checkString "declaration without encoding"
                 ("<?xml version=\"1.1\" standalone=\"no\"?>\n<a/>",
                  X.renderDocument
                    { decl = SOME { version = "1.1", encoding = NONE, standalone = SOME false }
                    , doctype = NONE, before = [], root = X.elem "a" [] [], after = [] })
      val sources =
        [ "<a/>", "<?xml version='1.0'?><a/>", "<!DOCTYPE a SYSTEM 'a.dtd'><a/>"
        , "<?xml version=\"1.0\" encoding=\"us-ascii\"?><!--x--><a>t</a><!--y--><?z z?>"
        , "<?p?><?q  ?><a/><?r r r?>", "<!-- a --><!DOCTYPE a [ ]><!-- b --><a/>"
        , "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a>\233</a>" ]
      (* exact but for the encoding, which is always written as UTF-8 *)
      fun utf8 ({ decl, doctype, before = pre, root, after } : X.document) : X.document =
        { decl = Option.map (fn { version, encoding, standalone } =>
                               { version = version, encoding = Option.map (fn _ => "UTF-8") encoding
                               , standalone = standalone }) decl
        , doctype = doctype, before = pre, root = root, after = after }
      val () = Harness.check "round trip for a range of documents"
                 (List.all (fn s => let val d = X.parseDocument s
                                    in X.parseDocument (X.renderDocument d) = utf8 d end)
                           sources)
      fun withBefore m = { decl = NONE, doctype = NONE, before = [m], root = X.elem "a" [] [], after = [] }
      fun withDecl (v, e) =
        { decl = SOME { version = v, encoding = e, standalone = NONE }
        , doctype = NONE, before = [], root = X.elem "a" [] [], after = [] }
      val () = raisesXml "a comment with -- cannot be written"
                 (fn () => X.renderDocument (withBefore (X.MiscComment "a--b")))
      val () = raisesXml "a processing instruction containing ?>"
                 (fn () => X.renderDocument (withBefore (X.MiscPI ("p", "a?>b"))))
      val () = raisesXml "a processing instruction named xml"
                 (fn () => X.renderDocument (withBefore (X.MiscPI ("XML", ""))))
      val () = raisesXml "a processing instruction with a bad target"
                 (fn () => X.renderDocument (withBefore (X.MiscPI ("a b", ""))))
      val () = raisesXml "a bad version" (fn () => X.renderDocument (withDecl ("one", NONE)))
      val () = raisesXml "a bad encoding name"
                 (fn () => X.renderDocument (withDecl ("1.0", SOME "\"?><evil/>")))

      val _ = Harness.section "renderWith"

      val tree = X.parse
        "<root a=\"1\"><empty/><item>text</item><group><x/><!-- c --><y>1</y></group>\
        \<p>mixed <b><i/><i/></b> content</p></root>"
      val off = { indent = NONE, declaration = false }
      val () = Harness.checkString "no options is render" (X.render tree, X.renderWith off tree)
      val () = Harness.checkString "declaration only"
                 ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n" ^ X.render tree,
                  X.renderWith { indent = NONE, declaration = true } tree)
      val () = Harness.checkString "indent by two"
                 ("<root a=\"1\">\n\
                  \  <empty/>\n\
                  \  <item>text</item>\n\
                  \  <group>\n\
                  \    <x/>\n\
                  \    <!-- c -->\n\
                  \    <y>1</y>\n\
                  \  </group>\n\
                  \  <p>mixed <b><i/><i/></b> content</p>\n\
                  \</root>",
                  X.renderWith { indent = SOME 2, declaration = false } tree)
      val () = Harness.checkString "indent by zero breaks lines only"
                 ("<a>\n<b>\n<c/>\n</b>\n</a>",
                  X.renderWith { indent = SOME 0, declaration = false } (X.parse "<a><b><c/></b></a>"))
      val () = Harness.checkString "a negative indent is zero"
                 ("<a>\n<b/>\n</a>",
                  X.renderWith { indent = SOME ~3, declaration = false } (X.parse "<a><b/></a>"))
      val () = Harness.checkString "indent and declaration"
                 ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<a>\n    <b/>\n</a>",
                  X.renderWith { indent = SOME 4, declaration = true } (X.parse "<a><b/></a>"))
      val two = { indent = SOME 2, declaration = false }
      val () = Harness.checkString "existing white space between elements is replaced"
                 ("<a>\n  <b/>\n  <c/>\n</a>", X.renderWith two (X.parse "<a>\n\n      <b/> <c/>\t</a>"))
      val () = Harness.checkString "indenting twice changes nothing more"
                 (X.renderWith two tree, X.renderWith two (X.parse (X.renderWith two tree)))
      val () = Harness.checkString "white-space-only text alone is content"
                 ("<a>\n  <b>  </b>\n</a>", X.renderWith two (X.parse "<a><b>  </b></a>"))
      val () = Harness.checkString "CDATA makes its parent mixed"
                 ("<a><b/><![CDATA[x]]></a>", X.renderWith two (X.parse "<a><b/><![CDATA[x]]></a>"))
      val () = Harness.checkString "xml:space=\"preserve\" is left alone"
                 ("<a>\n  <pre xml:space=\"preserve\"><b/> <c><d/></c></pre>\n  <e/>\n</a>",
                  X.renderWith two (X.parse "<a><pre xml:space=\"preserve\"><b/> <c><d/></c></pre><e/></a>"))
      val () = Harness.checkString "xml:space=\"default\" below it does not turn indenting back on"
                 ("<a xml:space=\"preserve\"><b xml:space=\"default\"><c/></b></a>",
                  X.renderWith two
                    (X.parse "<a xml:space=\"preserve\"><b xml:space=\"default\"><c/></b></a>"))
      val () = Harness.checkString "a leaf renders alone" ("<a/>", X.renderWith two (X.parse "<a/>"))
      val () = Harness.checkString "a text node renders escaped" ("a&amp;b", X.renderWith two (X.Text "a&b"))
      val () = Harness.checkString "namespaces are declared as render declares them"
                 ("<s xmlns=\"urn:s\">\n  <g>\n    <h xmlns=\"\"/>\n  </g>\n</s>",
                  X.renderWith two
                    (X.elemNs "urn:s" "s" [] [X.elemNs "urn:s" "g" [] [X.elem "h" [] []]]))
      fun stripBlank (X.Element { name, ns, attrs, children }) =
            X.Element { name = name, ns = ns, attrs = attrs
                      , children = List.map stripBlank
                          (List.filter (fn X.Text t => not (CharVector.all Char.isSpace t) | _ => true)
                                       children) }
        | stripBlank n = n
      val () = checkNode "indented output reads back as the same tree, white space aside"
                 (tree, stripBlank (X.parse (X.renderWith two tree)))
      val () = Harness.checkString "mixed content is byte-for-byte what render writes"
                 (X.render (hd (X.byName "p" tree)),
                  X.renderWith two (hd (X.byName "p" tree)))
      val () = raisesXml "renderWith refuses the comments render refuses"
                 (fn () => X.renderWith two (X.elem "a" [] [X.Comment "x--y"]))
    in
      ()
    end
end
