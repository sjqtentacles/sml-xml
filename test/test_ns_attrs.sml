(* test_ns_attrs.sml -- scopes and namespace-aware attribute lookups. *)

structure NsAttrTests =
struct
  structure X = Xml
  open Support
  open Support2

  val relNs = "http://schemas.openxmlformats.org/officeDocument/2006/relationships"
  val xmlNs = "http://www.w3.org/XML/1998/namespace"
  val xmlnsNs = "http://www.w3.org/2000/xmlns/"

  fun showName { ns, name } = optToString ns ^ " " ^ name

  fun run () =
    let
      val _ = Harness.section "scope"

      val root = X.parse
        "<r xmlns=\"urn:d\" xmlns:p=\"urn:p\" xmlns:q=\"urn:q\">\
        \<m xmlns:p=\"urn:p2\" xmlns=\"\" p:a=\"1\" q:a=\"2\" a=\"3\"/></r>"
      val m = hd (X.byName "m" root)
      val outer = X.enter X.emptyScope root
      val inner = X.enter outer m

      val () = checkOpt "no default namespace in the empty scope" (NONE, X.defaultNs X.emptyScope)
      val () = checkOpt "no prefix in the empty scope" (NONE, X.lookupPrefix X.emptyScope "p")
      val () = checkOpt "xml is always bound" (SOME xmlNs, X.lookupPrefix X.emptyScope "xml")
      val () = checkOpt "xmlns is always bound" (SOME xmlnsNs, X.lookupPrefix X.emptyScope "xmlns")
      val () = checkOpt "default namespace after enter" (SOME "urn:d", X.defaultNs outer)
      val () = checkOpt "prefix after enter" (SOME "urn:p", X.lookupPrefix outer "p")
      val () = checkOpt "second prefix" (SOME "urn:q", X.lookupPrefix outer "q")
      val () = checkOpt "unknown prefix" (NONE, X.lookupPrefix outer "z")
      val () = checkOpt "inner rebinding wins" (SOME "urn:p2", X.lookupPrefix inner "p")
      val () = checkOpt "outer binding still visible inside" (SOME "urn:q", X.lookupPrefix inner "q")
      val () = checkOpt "xmlns=\"\" removes the default" (NONE, X.defaultNs inner)
      val () = checkOpt "the outer scope is not changed" (SOME "urn:p", X.lookupPrefix outer "p")
      val () = checkOpt "entering twice changes nothing"
                 (SOME "urn:p2", X.lookupPrefix (X.enter inner m) "p")
      val () = checkOpt "entering a text node changes nothing"
                 (SOME "urn:d", X.defaultNs (X.enter outer (X.Text "xmlns")))

      val _ = Harness.section "attrName / elementName"

      val () = Harness.checkString "unprefixed attribute has no namespace"
                 ("NONE a", showName (X.attrName outer "a"))
      val () = Harness.checkString "prefixed attribute"
                 ("SOME \"urn:p\" a", showName (X.attrName outer "p:a"))
      val () = Harness.checkString "prefixed attribute in the inner scope"
                 ("SOME \"urn:p2\" a", showName (X.attrName inner "p:a"))
      val () = Harness.checkString "xml:lang"
                 ("SOME \"" ^ xmlNs ^ "\" lang", showName (X.attrName X.emptyScope "xml:lang"))
      val () = Harness.checkString "a prefix declaration is in the xmlns namespace"
                 ("SOME \"" ^ xmlnsNs ^ "\" p", showName (X.attrName X.emptyScope "xmlns:p"))
      val () = Harness.checkString "the default declaration is an unprefixed attribute"
                 ("NONE xmlns", showName (X.attrName outer "xmlns"))
      val () = raisesXmlMsg "unbound attribute prefix"
                 ("unbound namespace prefix: z", fn () => X.attrName outer "z:a")
      val () = Harness.checkString "unprefixed element name takes the default"
                 ("SOME \"urn:d\" item", showName (X.elementName outer "item"))
      val () = Harness.checkString "unprefixed element name without a default"
                 ("NONE item", showName (X.elementName inner "item"))
      val () = Harness.checkString "prefixed element name"
                 ("SOME \"urn:q\" item", showName (X.elementName inner "q:item"))
      val () = raisesXml "unbound element prefix" (fn () => X.elementName X.emptyScope "p:item")
      val () = Harness.check "elementName agrees with what parse resolved"
                 (List.all (fn (sc, X.Element { name, ns, ... }) =>
                               (* m is unprefixed in the source, r too *)
                               X.elementName sc name = { ns = ns, name = name }
                             | _ => true)
                           (X.findAllNs (fn _ => true) root))

      val _ = Harness.section "attrsNs / getAttrNs"

      fun showAttr (n, v) = showName n ^ "=" ^ v
      val expected =
        [ "SOME \"" ^ xmlnsNs ^ "\" p=urn:p2", "NONE xmlns=", "SOME \"urn:p2\" a=1"
        , "SOME \"urn:q\" a=2", "NONE a=3" ]
      val () = Harness.checkStringList "attrsNs from the scope around the element"
                 (expected, List.map showAttr (X.attrsNs outer m))
      val () = Harness.checkStringList "attrsNs from the scope inside it"
                 (expected, List.map showAttr (X.attrsNs inner m))
      val () = Harness.check "attrsNs of a non-element" (X.attrsNs outer (X.Text "t") = [])
      val () = raisesXml "attrsNs with an unbound prefix"
                 (fn () => X.attrsNs X.emptyScope (X.elem "a" [("z:k", "v")] []))

      val () = checkOpt "getAttrNs by the inner binding" (SOME "1", X.getAttrNs outer m (SOME "urn:p2", "a"))
      val () = checkOpt "getAttrNs by the inherited binding" (SOME "2", X.getAttrNs outer m (SOME "urn:q", "a"))
      val () = checkOpt "getAttrNs for the attribute in no namespace" (SOME "3", X.getAttrNs outer m (NONE, "a"))
      val () = checkOpt "getAttrNs with the outer URI of a rebound prefix"
                 (NONE, X.getAttrNs outer m (SOME "urn:p", "a"))
      val () = checkOpt "getAttrNs with the wrong local name" (NONE, X.getAttrNs outer m (SOME "urn:q", "b"))
      val () = checkOpt "getAttrNs given the inner scope" (SOME "1", X.getAttrNs inner m (SOME "urn:p2", "a"))
      val () = checkOpt "getAttrNs on a non-element" (NONE, X.getAttrNs outer (X.Comment "c") (NONE, "a"))
      val () = checkOpt "getAttrNs skips an attribute whose prefix is unbound"
                 (SOME "v", X.getAttrNs X.emptyScope (X.elem "a" [("z:k", "no"), ("k", "v")] []) (NONE, "k"))
      val () = checkOpt "the default namespace does not apply to attributes"
                 (NONE, X.getAttrNs X.emptyScope (X.parse "<a xmlns=\"urn:d\" k=\"v\"/>") (SOME "urn:d", "k"))

      (* the sml-xlsx case: the relationships prefix is the producer's choice *)
      fun sheetIds src =
        List.mapPartial (fn (sc, n) => X.getAttrNs sc n (SOME relNs, "id"))
          (X.findAllNs (fn (_, n) => X.localName n = SOME "sheet") (X.parse src))
      val () = Harness.checkStringList "r:id found under the usual prefix"
                 (["rId1", "rId2"],
                  sheetIds ("<workbook xmlns:r=\"" ^ relNs ^ "\"><sheets>\
                            \<sheet r:id=\"rId1\"/><sheet r:id=\"rId2\"/></sheets></workbook>"))
      val () = Harness.checkStringList "and under any other prefix"
                 (["rId1", "rId2"],
                  sheetIds ("<workbook xmlns:rel=\"" ^ relNs ^ "\"><sheets>\
                            \<sheet rel:id=\"rId1\"/><sheet xmlns:x=\"" ^ relNs ^ "\" x:id=\"rId2\"/>\
                            \</sheets></workbook>"))
      val () = Harness.checkStringList "an id in another namespace is not taken"
                 ([], sheetIds "<workbook xmlns:r=\"urn:other\"><sheet r:id=\"rId1\" id=\"x\"/></workbook>")
      val () = checkOpt "the literal name finds nothing under another prefix"
                 (NONE, X.getAttr (X.parse ("<sheet xmlns:rel=\"" ^ relNs ^ "\" rel:id=\"rId1\"/>")) "r:id")
      val () = checkOpt "xml:lang by namespace"
                 (SOME "en", X.getAttrNs X.emptyScope (X.parse "<a xml:lang=\"en\"/>") (SOME xmlNs, "lang"))

      val _ = Harness.section "findAllNs / byNameNs"

      val all = X.findAllNs (fn _ => true) root
      val () = Harness.checkInt "findAllNs visits every node" (2, List.length all)
      val () = Harness.check "findAllNs is in document order"
                 (List.map (fn (_, n) => X.localName n) all = [SOME "r", SOME "m"])
      val () = checkOpt "the root is paired with its own scope"
                 (SOME "urn:d", X.defaultNs (#1 (hd all)))
      val () = checkOpt "a child is paired with the scope inside it"
                 (SOME "urn:p2", X.lookupPrefix (#1 (List.nth (all, 1))) "p")
      val mixed = X.parse "<a xmlns:p=\"urn:p\">t<!--c--><b/><![CDATA[d]]></a>"
      val () = Harness.check "non-elements get their parent's scope"
                 (List.all (fn (sc, _) => X.lookupPrefix sc "p" = SOME "urn:p")
                           (X.findAllNs (fn _ => true) mixed))
      val () = Harness.checkInt "findAllNs counts as findAll does"
                 (List.length (X.findAll (fn _ => true) mixed),
                  List.length (X.findAllNs (fn _ => true) mixed))
      val () = Harness.checkInt "findAllNs predicate sees the scope"
                 (1, List.length (X.findAllNs (fn (sc, _) => X.lookupPrefix sc "p" = SOME "urn:p2") root))

      val doc = X.parse
        "<a xmlns=\"urn:one\" xmlns:t=\"urn:two\"><item/><t:item/><item xmlns=\"\"/>\
        \<g xmlns=\"urn:two\"><item/></g></a>"
      val () = Harness.checkInt "byName ignores the namespace" (4, List.length (X.byName "item" doc))
      val () = Harness.checkInt "byNameNs urn:one" (1, List.length (X.byNameNs (SOME "urn:one", "item") doc))
      val () = Harness.checkInt "byNameNs urn:two finds both spellings"
                 (2, List.length (X.byNameNs (SOME "urn:two", "item") doc))
      val () = Harness.checkInt "byNameNs in no namespace" (1, List.length (X.byNameNs (NONE, "item") doc))
      val () = Harness.checkInt "byNameNs with an unknown URI" (0, List.length (X.byNameNs (SOME "urn:x", "item") doc))
      val () = Harness.checkInt "byNameNs includes the node itself" (1, List.length (X.byNameNs (SOME "urn:one", "a") doc))
    in
      ()
    end
end
