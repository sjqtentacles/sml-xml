(* test_api.sml -- navigation, editing, builders, normalize, unescape. *)

structure ApiTests =
struct
  structure X = Xml
  open Support
  open Support2

  fun run () =
    let
      val _ = Harness.section "navigation helpers"

      val feed = X.parse
        "<feed><title>News</title><!-- c --><entry id=\"1\"><title>One</title></entry>\
        \ text <entry id=\"2\"><title>Two &amp; <b>bold</b></title></entry><![CDATA[x]]></feed>"

      val () = Harness.checkInt "children counts every node" (6, List.length (X.children feed))
      val () = Harness.checkStringList "childElements keeps only elements, in order"
                 (["title", "entry", "entry"],
                  List.mapPartial X.localName (X.childElements feed))
      val () = Harness.checkInt "childElements of a text node" (0, List.length (X.childElements (X.Text "x")))
      val () = Harness.checkInt "childrenNamed entry" (2, List.length (X.childrenNamed "entry" feed))
      val () = Harness.checkInt "childrenNamed does not descend"
                 (1, List.length (X.childrenNamed "title" feed))
      val () = Harness.checkInt "byName does descend" (3, List.length (X.byName "title" feed))
      val () = Harness.checkInt "childrenNamed with no match" (0, List.length (X.childrenNamed "nope" feed))
      val () = Harness.checkInt "childrenNamed of a comment" (0, List.length (X.childrenNamed "a" (X.Comment "a")))
      val () = checkOpt "child returns the first match"
                 (SOME "1", Option.mapPartial (fn e => X.getAttr e "id") (X.child "entry" feed))
      val () = Harness.check "child with no match" (X.child "nope" feed = NONE)
      val () = Harness.check "child of a CDATA node" (X.child "a" (X.CData "a") = NONE)
      val () = checkOpt "childText of the direct title" (SOME "News", X.childText "title" feed)
      val () = checkOpt "childText gathers nested text"
                 (SOME "Two & bold", X.childText "title" (List.nth (X.childrenNamed "entry" feed, 1)))
      val () = checkOpt "childText with no such child" (NONE, X.childText "summary" feed)
      val () = checkOpt "childText of an empty child" (SOME "", X.childText "e" (X.parse "<r><e/></r>"))

      val el = X.parse "<a x=\"1\" y=\"2\" xmlns:p=\"urn:p\" p:z=\"3\"/>"
      val () = Harness.check "attrs in document order"
                 (X.attrs el = [("x", "1"), ("y", "2"), ("xmlns:p", "urn:p"), ("p:z", "3")])
      val () = Harness.check "attrs of a non-element" (X.attrs (X.Text "x") = [])

      val _ = Harness.section "helpers on non-elements"

      val () = checkOpt "getAttr on Text" (NONE, X.getAttr (X.Text "t") "a")
      val () = checkOpt "getAttr on Comment" (NONE, X.getAttr (X.Comment "t") "a")
      val () = checkOpt "localName on Text" (NONE, X.localName (X.Text "t"))
      val () = checkOpt "localName on CData" (NONE, X.localName (X.CData "t"))
      val () = checkOpt "nsOf on Comment" (NONE, X.nsOf (X.Comment "t"))
      val () = Harness.checkString "textContent of a Comment is empty" ("", X.textContent (X.Comment "hidden"))
      val () = Harness.checkString "textContent of a CData" ("raw", X.textContent (X.CData "raw"))
      val () = Harness.checkString "textContent skips comments inside"
                 ("ab", X.textContent (X.parse "<a>a<!-- no -->b</a>"))

      val _ = Harness.section "fold"

      val tree = X.parse "<a><b>x</b><c><d/>y</c><!--z--></a>"
      fun label (X.Element { name, ... }) = name
        | label (X.Text s) = "T:" ^ s
        | label (X.Comment s) = "C:" ^ s
        | label (X.CData s) = "D:" ^ s
      val () = Harness.checkStringList "fold visits in document order"
                 (["a", "b", "T:x", "c", "d", "T:y", "C:z"],
                  List.rev (X.fold (fn (n, acc) => label n :: acc) [] tree))
      val () = Harness.checkInt "fold counts nodes" (7, X.fold (fn (_, k) => k + 1) 0 tree)
      val () = Harness.checkInt "fold on a leaf" (1, X.fold (fn (_, k) => k + 1) 0 (X.Text "x"))
      val () = Harness.checkInt "fold agrees with findAll"
                 (List.length (X.findAll (fn _ => true) feed), X.fold (fn (_, k) => k + 1) 0 feed)

      val _ = Harness.section "setAttr / removeAttr / mapChildren"

      val () = Harness.checkString "setAttr replaces in place"
                 ("<a x=\"9\" y=\"2\"/>", X.render (X.setAttr ("x", "9") (X.parse "<a x='1' y='2'/>")))
      val () = Harness.checkString "setAttr adds last"
                 ("<a x=\"1\" z=\"3\"/>", X.render (X.setAttr ("z", "3") (X.parse "<a x='1'/>")))
      val () = Harness.checkString "setAttr value is escaped on render"
                 ("<a t=\"&lt;&amp;&quot;\"/>", X.render (X.setAttr ("t", "<&\"") (X.elem "a" [] [])))
      val () = Harness.checkString "setAttr keeps children"
                 ("<a k=\"v\"><b/>t</a>", X.render (X.setAttr ("k", "v") (X.parse "<a><b/>t</a>")))
      val () = Harness.check "setAttr on a text node is the identity"
                 (X.setAttr ("k", "v") (X.Text "t") = X.Text "t")
      val () = Harness.checkString "setAttr twice keeps one attribute"
                 ("<a k=\"2\"/>", X.render (X.setAttr ("k", "2") (X.setAttr ("k", "1") (X.elem "a" [] []))))
      val () = Harness.checkString "removeAttr"
                 ("<a y=\"2\"/>", X.render (X.removeAttr "x" (X.parse "<a x='1' y='2'/>")))
      val () = Harness.checkString "removeAttr of a missing name"
                 ("<a x=\"1\"/>", X.render (X.removeAttr "q" (X.parse "<a x='1'/>")))
      val () = Harness.check "removeAttr on a comment is the identity"
                 (X.removeAttr "x" (X.Comment "c") = X.Comment "c")
      val () = checkOpt "getAttr after setAttr" (SOME "v", X.getAttr (X.setAttr ("k", "v") el) "k")
      val () = checkOpt "getAttr after removeAttr" (NONE, X.getAttr (X.removeAttr "x" el) "x")

      fun upper (X.Text s) = X.Text (String.map Char.toUpper s)
        | upper n = n
      val () = Harness.checkString "mapChildren touches immediate children only"
                 ("<a>HI<b>lo</b></a>", X.render (X.mapChildren upper (X.parse "<a>hi<b>lo</b></a>")))
      val () = Harness.check "mapChildren on a leaf is the identity"
                 (X.mapChildren upper (X.CData "x") = X.CData "x")
      val () = Harness.check "mapChildren with the identity"
                 (X.mapChildren (fn n => n) feed = feed)

      val _ = Harness.section "builders"

      val built = X.elem "p" [("class", "x")] [X.text "a < b", X.elem "br" [] []]
      val () = Harness.checkString "elem and text render"
                 ("<p class=\"x\">a &lt; b<br/></p>", X.render built)
      val () = Harness.check "elem is in no namespace" (X.nsOf built = NONE)
      val () = Harness.check "text is the Text constructor" (X.text "q" = X.Text "q")
      val () = checkNode "a built tree equals the parsed one"
                 (X.parse "<p class=\"x\">a &lt; b<br/></p>", built)
      val svg = X.elemNs "urn:svg" "svg" [] [X.elemNs "urn:svg" "g" [] []]
      val () = checkOpt "elemNs sets the namespace" (SOME "urn:svg", X.nsOf svg)
      val () = Harness.checkString "render declares an elemNs namespace once"
                 ("<svg xmlns=\"urn:svg\"><g/></svg>", X.render svg)
      val () = checkOpt "and it reads back in that namespace"
                 (SOME "urn:svg", X.nsOf (hd (X.byName "g" (X.parse (X.render svg)))))

      val _ = Harness.section "normalize"

      val messy = X.elem "a" []
                    [X.Text "", X.Text "x", X.Text "", X.Text "y", X.elem "b" [] [X.Text "", X.Text ""],
                     X.Text "z", X.Comment "c", X.Text "1", X.Text "2", X.Text "3"]
      val tidy = X.normalize messy
      val () = checkNode "adjacent text merged and empty text dropped"
                 (X.elem "a" [] [X.Text "xy", X.elem "b" [] [], X.Text "z", X.Comment "c", X.Text "123"],
                  tidy)
      val () = checkNode "normalize is idempotent" (tidy, X.normalize tidy)
      val () = Harness.check "the messy tree does not round-trip as built"
                 (X.parse (X.render messy) <> messy)
      val () = checkNode "the normalized one does" (tidy, X.parse (X.render tidy))
      val () = checkNode "normalize leaves a parsed tree alone" (feed, X.normalize feed)
      val () = checkNode "text on both sides of a skipped processing instruction is one run afterwards"
                 (X.elem "a" [] [X.Text "xy"], X.normalize (X.parse "<a>x<?p?>y</a>"))
      val () = Harness.check "normalize on leaves"
                 (X.normalize (X.Text "") = X.Text "" andalso X.normalize (X.CData "x") = X.CData "x")
      val () = checkNode "CDATA is not merged with text"
                 (X.elem "a" [] [X.Text "x", X.CData "y", X.Text "z"],
                  X.normalize (X.elem "a" [] [X.Text "x", X.CData "y", X.Text "z"]))

      val _ = Harness.section "unescape"

      val () = Harness.checkString "the five predefined entities"
                 ("<>&\"'", X.unescape "&lt;&gt;&amp;&quot;&apos;")
      val () = Harness.checkString "decimal and hex character references"
                 ("AB\206\187", X.unescape "&#65;&#x42;&#955;")
      val () = Harness.checkString "no references" ("plain text", X.unescape "plain text")
      val () = Harness.checkString "empty string" ("", X.unescape "")
      val () = Harness.checkString "an escaped ampersand is expanded once"
                 ("&lt;", X.unescape "&amp;lt;")
      val samples = ["a<b>&c", "\"q\" 'a'", "tab\there\nline\rcr", "\206\187x", "]]>", ""]
      val () = Harness.check "unescape inverts escapeText"
                 (List.all (fn s => X.unescape (X.escapeText s) = s) samples)
      val () = Harness.check "unescape inverts escapeAttr"
                 (List.all (fn s => X.unescape (X.escapeAttr s) = s) samples)
      val () = raisesXmlMsg "unknown entity" ("unknown entity: &nbsp;", fn () => X.unescape "a&nbsp;b")
      val () = raisesXmlMsg "bare ampersand"
                 ("unterminated entity reference", fn () => X.unescape "AT&T")
      val () = raisesXml "forbidden character reference" (fn () => X.unescape "&#0;")
      val () = raisesXml "huge character reference" (fn () => X.unescape "&#99999999999999999999;")
    in
      ()
    end
end
