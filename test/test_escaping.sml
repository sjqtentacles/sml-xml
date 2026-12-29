(* test_escaping.sml -- entity decoding on parse, escaping on render. *)

structure EscapingTests =
struct
  structure X = Xml
  open Support

  (* UTF-8 byte string for codepoint, via the vendored unicode codec, so the
     expected values match exactly what the parser emits. *)
  fun utf8 cp = Unicode.encodeUtf8 [cp]

  fun textOf src =
    case X.parse src of
        X.Element { children = [X.Text s], ... } => s
      | _ => "<<unexpected>>"

  fun run () =
    let
      val _ = Harness.section "named entity decoding (parse)"

      val () = Harness.checkString "&lt; -> <" ("<", textOf "<a>&lt;</a>")
      val () = Harness.checkString "&gt; -> >" (">", textOf "<a>&gt;</a>")
      val () = Harness.checkString "&amp; -> &" ("&", textOf "<a>&amp;</a>")
      val () = Harness.checkString "&quot; -> dquote" ("\"", textOf "<a>&quot;</a>")
      val () = Harness.checkString "&apos; -> squote" ("'", textOf "<a>&apos;</a>")
      val () = Harness.checkString "mixed entities"
                 ("a<b>c&d", textOf "<a>a&lt;b&gt;c&amp;d</a>")

      val _ = Harness.section "numeric character references (parse)"

      (* U+0041 'A' decimal and hex *)
      val () = Harness.checkString "&#65; -> A" ("A", textOf "<a>&#65;</a>")
      val () = Harness.checkString "&#x41; -> A" ("A", textOf "<a>&#x41;</a>")
      (* U+03BB GREEK SMALL LETTER LAMBDA -> 2-byte UTF-8 *)
      val () = Harness.checkString "&#955; -> lambda" (utf8 0x3BB, textOf "<a>&#955;</a>")
      val () = Harness.checkString "&#x3bb; -> lambda" (utf8 0x3BB, textOf "<a>&#x3bb;</a>")
      val () = Harness.checkString "&#x3BB; uppercase hex" (utf8 0x3BB, textOf "<a>&#x3BB;</a>")
      (* U+1F600 GRINNING FACE -> 4-byte UTF-8 (supplementary plane) *)
      val () = Harness.checkString "&#128512; -> emoji" (utf8 0x1F600, textOf "<a>&#128512;</a>")

      val _ = Harness.section "character reference range"

      fun outcome src = textOf src handle X.Xml m => "Xml: " ^ m
                                        | Overflow => "Overflow"
      val range = "Xml: character reference out of range"
      val () = Harness.checkString "&#1114111; is the last code point"
                 (utf8 0x10FFFF, outcome "<a>&#1114111;</a>")
      val () = Harness.checkString "&#1114112; is out of range"
                 (range, outcome "<a>&#1114112;</a>")
      val () = Harness.checkString "10 decimal digits" (range, outcome "<a>&#9999999999;</a>")
      val () = Harness.checkString "10 hex digits" (range, outcome "<a>&#xFFFFFFFFFF;</a>")
      val () = Harness.checkString "leading zeros do not count"
                 ("A", outcome "<a>&#000000000000065;</a>")

      val () = Harness.checkString "&#X41; needs a lower-case x"
                 ("Xml: malformed character reference", outcome "<a>&#X41;</a>")

      val _ = Harness.section "characters XML forbids"

      val forbidden = "Xml: character reference to a character XML forbids"
      val () = List.app
                 (fn r => Harness.checkString r (forbidden, outcome ("<a>" ^ r ^ "</a>")))
                 ["&#0;", "&#8;", "&#x1F;", "&#xD800;", "&#xDFFF;", "&#xFFFE;", "&#xFFFF;"]
      val () = List.app
                 (fn (r, cp) => Harness.checkString r (utf8 cp, outcome ("<a>" ^ r ^ "</a>")))
                 [ ("&#9;", 9), ("&#10;", 10), ("&#13;", 13), ("&#32;", 32)
                 , ("&#xD7FF;", 0xD7FF), ("&#xE000;", 0xE000), ("&#xFFFD;", 0xFFFD)
                 , ("&#x10000;", 0x10000) ]
      fun bad name s = Harness.check name (not (Option.isSome (X.parseOpt s)))
      val () = bad "a NUL byte" "<a>\000</a>"
      val () = bad "a control byte in an attribute" "<a t=\"\031\"/>"
      val () = bad "U+FFFF" ("<a>" ^ utf8 0xFFFF ^ "</a>")
      val () = bad "a byte that is not UTF-8" "<a>\255</a>"
      val () = bad "a truncated UTF-8 sequence" "<a>\206</a>"

      val _ = Harness.section "line ends and white space in attributes"

      val () = Harness.checkString "CRLF and CR are read as LF"
                 ("x\ny\nz\n\n", outcome "<a>x\r\ny\rz\r\r\n</a>")
      val () = Harness.check "CRLF in CDATA is read as LF"
                 (X.textContent (X.parse "<a><![CDATA[x\r\ny]]></a>") = "x\ny")
      fun attr src = Option.getOpt (X.getAttr (X.parse src) "t", "<<none>>")
      val () = Harness.checkString "literal white space in an attribute"
                 ("x y z w ", attr "<a t=\"x\ny\tz\r\nw\r\"/>")
      val () = Harness.checkString "white space given as references is kept"
                 ("x\ny\tz\rw", attr "<a t=\"x&#10;y&#9;z&#13;w\"/>")
      val () = Harness.checkString "escapeText CR" ("a&#13;\n\tb", X.escapeText "a\r\n\tb")
      val () = Harness.checkString "escapeAttr white space"
                 ("a&#13;&#10;&#9; b", X.escapeAttr "a\r\n\t b")
      val ws = "a\r\nb\rc\nd\te"
      fun trip children =
        X.parse (X.render (X.Element { name = "a", ns = NONE, attrs = [("t", ws)]
                                     , children = children }))
      val () = Harness.check "attribute white space survives a round trip"
                 (X.getAttr (trip []) "t" = SOME ws)
      val () = Harness.check "text white space survives a round trip"
                 (X.textContent (trip [X.Text ws]) = ws)
      val () = Harness.check "CDATA white space survives a round trip"
                 (X.textContent (trip [X.CData (ws ^ "]]>\r")]) = ws ^ "]]>\r")

      val _ = Harness.section "ISO-8859-1 input"

      fun doc (enc, body) = "<?xml version='1.0' encoding=" ^ enc ^ " ?><a>" ^ body ^ "</a>"
      fun text s = Option.map X.textContent (X.parseOpt s)
      val () = Harness.check "declared ISO-8859-1 is converted"
                 (text (doc ("\"ISO-8859-1\"", "caf\233 \255")) = SOME ("caf" ^ utf8 233 ^ " " ^ utf8 255))
      val () = Harness.check "the encoding name ignores case"
                 (text (doc ("'iso-8859-1'", "\233")) = SOME (utf8 233))
      val () = Harness.check "text that is UTF-8 already is not converted again"
                 (text (doc ("\"ISO-8859-1\"", utf8 233)) = SOME (utf8 233))
      val () = Harness.check "declared UTF-8 is not converted"
                 (text (doc ("\"UTF-8\"", "\233")) = NONE)
      val () = Harness.check "no declaration, not converted" (text "<a>\233</a>" = NONE)
      val () = Harness.check "encoding outside the declaration does not count"
                 (text "<a encoding=\"iso-8859-1\">\233</a>" = NONE)

      val _ = Harness.section "attribute value entity decoding (parse)"

      val () = Harness.check "attr &amp; / &lt; / &quot; decode"
                 (X.getAttr (X.parse "<a t=\"x &amp; y &lt; z &quot;q&quot;\"/>") "t"
                  = SOME "x & y < z \"q\"")
      val () = Harness.check "single-quoted attr can hold dquote"
                 (X.getAttr (X.parse "<a t='say \"hi\"'/>") "t" = SOME "say \"hi\"")

      val _ = Harness.section "escaping on render"

      val () = Harness.checkString "render escapes text specials"
                 ( "<a>&lt;&gt;&amp;</a>"
                 , X.render (X.Element { name = "a", ns = NONE, attrs = [],
                                         children = [X.Text "<>&"] }) )
      val () = Harness.checkString "render escapes attribute specials"
                 ( "<a t=\"&lt;&amp;&quot;&gt;\"/>"
                 , X.render (X.Element { name = "a", ns = NONE,
                                         attrs = [("t", "<&\">")], children = [] }) )

      val _ = Harness.section "escape primitives"

      val () = Harness.checkString "escapeText" ("a&amp;b&lt;c&gt;d", X.escapeText "a&b<c>d")
      val () = Harness.checkString "escapeAttr" ("&quot;&amp;&lt;&gt;", X.escapeAttr "\"&<>")

      val _ = Harness.section "escaping survives a round trip"

      val () = roundTrip "round-trip: text with all specials"
                 "<a>&lt;tag&gt; &amp; \"quote\" 'apos'</a>"
      val () = roundTrip "round-trip: attribute with specials"
                 "<a t=\"&lt;x&gt; &amp; &quot;q&quot;\"/>"
    in
      ()
    end
end
