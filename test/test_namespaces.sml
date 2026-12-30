(* test_namespaces.sml -- xmlns / xmlns:prefix declarations and resolution. *)

structure NamespaceTests =
struct
  structure X = Xml
  open Support

  fun run () =
    let
      val _ = Harness.section "prefixed namespace resolution"

      val dom = X.parse "<a xmlns:x=\"urn:foo\"><x:b/></a>"
      (* root <a> has no prefix and no default ns *)
      val () = Harness.check "root <a> has no namespace" (X.nsOf dom = NONE)
      val () = Harness.check "root local name is a" (X.localName dom = SOME "a")
      val () = Harness.check "xmlns:x declaration kept in attrs"
                 (X.getAttr dom "xmlns:x" = SOME "urn:foo")

      val bs = X.byName "b" dom
      val () = Harness.checkInt "found one <b>" (1, List.length bs)
      val () = Harness.check "b's local name is b (prefix stripped)"
                 (X.localName (hd bs) = SOME "b")
      val () = Harness.check "b's namespace resolves to urn:foo"
                 (X.nsOf (hd bs) = SOME "urn:foo")

      val _ = Harness.section "default namespace resolution"

      val dom2 = X.parse "<a xmlns=\"urn:def\"><b><c/></b></a>"
      val () = Harness.check "root inherits default ns"
                 (X.nsOf dom2 = SOME "urn:def")
      val () = Harness.check "child b inherits default ns"
                 (X.nsOf (hd (X.byName "b" dom2)) = SOME "urn:def")
      val () = Harness.check "grandchild c inherits default ns"
                 (X.nsOf (hd (X.byName "c" dom2)) = SOME "urn:def")

      val _ = Harness.section "nested / overriding declarations"

      val dom3 = X.parse
        "<r xmlns:p=\"urn:one\"><p:a><q:b xmlns:q=\"urn:two\"/></p:a></r>"
      val () = Harness.check "p:a resolves to urn:one"
                 (X.nsOf (hd (X.byName "a" dom3)) = SOME "urn:one")
      val () = Harness.check "q:b resolves to urn:two (declared inline)"
                 (X.nsOf (hd (X.byName "b" dom3)) = SOME "urn:two")

      val _ = Harness.section "unbound prefix is malformed"

      val () = Harness.checkRaises "unbound prefix raises"
                 (fn () => X.parse "<a><z:b/></a>")

      val _ = Harness.section "namespaces survive a round trip"

      val () = roundTrip "round-trip: prefixed ns"
                 "<a xmlns:x=\"urn:foo\"><x:b><x:c/></x:b></a>"
      val () = roundTrip "round-trip: default ns"
                 "<a xmlns=\"urn:def\"><b><c/></b></a>"
      val () = roundTrip "round-trip: nested overriding ns"
                 "<r xmlns:p=\"urn:one\"><p:a><q:b xmlns:q=\"urn:two\"/></p:a></r>"
      val () = roundTrip "round-trip: one of two prefixes for a URI is rebound"
                 ("<r xmlns:p=\"urn:one\" xmlns:q=\"urn:one\">"
                  ^ "<m xmlns:q=\"urn:two\"><p:a/><q:b/></m><q:c/></r>")
      val () = roundTrip "round-trip: prefix rebound and bound back"
                 ("<r xmlns:p=\"urn:one\"><m xmlns:p=\"urn:two\">"
                  ^ "<n xmlns:p=\"urn:one\"><p:a/></n><p:b/></m></r>")

      val _ = Harness.section "render declares a namespace that is not in scope"

      fun el (name, ns, attrs, children) =
        X.Element { name = name, ns = ns, attrs = attrs, children = children }
      fun renders name (expected, node) = Harness.checkString name (expected, X.render node)
      val () = renders "default declaration added"
                 ("<b xmlns=\"urn:x\"/>", el ("b", SOME "urn:x", [], []))
      val () = renders "children in the same namespace need none"
                 ( "<b xmlns=\"urn:x\"><c/></b>"
                 , el ("b", SOME "urn:x", [], [el ("c", SOME "urn:x", [], [])]) )
      val () = renders "a child in no namespace undoes the added one"
                 ( "<b xmlns=\"urn:x\"><c xmlns=\"\"><d/><e xmlns=\"urn:x\"/></c></b>"
                 , el ("b", SOME "urn:x", [],
                       [el ("c", NONE, [], [ el ("d", NONE, [], [])
                                           , el ("e", SOME "urn:x", [], [])])]) )
      val () = renders "a new prefix when attrs declare another default"
                 ( "<ns2:b xmlns:ns2=\"urn:x\" xmlns=\"urn:y\" xmlns:ns1=\"urn:z\"/>"
                 , el ("b", SOME "urn:x", [("xmlns", "urn:y"), ("xmlns:ns1", "urn:z")], []) )
      (* callers build whole documents with ns = NONE under one declaration *)
      val () = renders "ns = NONE under xmlns in attrs is written as is"
                 ( "<a xmlns=\"urn:x\"><b/></a>"
                 , el ("a", NONE, [("xmlns", "urn:x")], [el ("b", NONE, [], [])]) )
      val () = renders "the xml namespace needs no declaration"
                 ("<xml:b/>", el ("b", SOME "http://www.w3.org/XML/1998/namespace", [], []))
      val sub = hd (X.children (X.parse "<p:a xmlns:p=\"urn:p\"><p:b><c/></p:b></p:a>"))
      val () = checkNode "a subtree rendered alone keeps its namespaces"
                 ( el ("b", SOME "urn:p", [("xmlns", "urn:p")],
                       [el ("c", NONE, [("xmlns", "")], [])])
                 , X.parse (X.render sub) )

      val _ = Harness.section "illegal declarations and attribute prefixes"

      fun bad s = Harness.check ("rejects " ^ s) (not (Option.isSome (X.parseOpt s)))
      fun good s = Harness.check ("accepts " ^ s) (Option.isSome (X.parseOpt s))
      val xmlUri = "http://www.w3.org/XML/1998/namespace"
      val () = List.app bad
        [ "<a p:x=\"1\"/>", "<a xmlns:p=\"\"/>", "<a xmlns:xml=\"u\"/>"
        , "<a xmlns:xmlns=\"u\"/>", "<xmlns:a/>"
        , "<a xmlns:p=\"" ^ xmlUri ^ "\"/>", "<a xmlns=\"" ^ xmlUri ^ "\"/>"
        , "<a xmlns:p=\"u\" xmlns:q=\"u\" p:x=\"1\" q:x=\"2\"/>" ]
      val () = List.app good
        [ "<a xml:lang=\"en\"/>", "<a xmlns:xml=\"" ^ xmlUri ^ "\"/>"
        , "<a p:x=\"1\" xmlns:p=\"u\"/>", "<a xmlns=\"\"/>"
        , "<a xmlns:p=\"u\" xmlns=\"u\" p:x=\"1\" x=\"2\"/>" ]
    in
      ()
    end
end
