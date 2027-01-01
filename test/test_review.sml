(* test_review.sml -- regression tests for the findings of the independent
   review of the navigation / position / document / serializer-options work:
   error positions in the caller's bytes, `renderWith` inside mixed content,
   the cost of `renderWith` and `normalize`, the exact round-trip law of
   `renderDocument`, the encoding it declares, and what it refuses. *)

structure ReviewTests =
struct
  structure X = Xml
  open Support
  open Support2

  val forAll = ConformanceTests.forAll
  val gen = ConformanceTests.gen
  val chars = ConformanceTests.chars

  (* ---- positions -------------------------------------------------------- *)

  fun showErr ({ line, col, offset, msg } : X.error) =
    Int.toString line ^ ":" ^ Int.toString col ^ "@" ^ Int.toString offset ^ " " ^ msg

  fun at src =
    case X.parseResult src of
        X.Ok _ => "ok"
      | X.Error e => showErr e

  (* line:col@offset only *)
  fun pos src =
    case X.parseResult src of
        X.Ok _ => "ok"
      | X.Error { line, col, offset, ... } =>
          Int.toString line ^ ":" ^ Int.toString col ^ "@" ^ Int.toString offset

  (* The position of byte `offset` of `s`, worked out the plain way from the
     definition (XML 1.0, 2.11): take what comes before it, turn every CRLF
     and then every remaining CR into LF, count the lines and the characters
     on the last one. `bytes` says every byte is a character (ISO-8859-1);
     otherwise UTF-8 continuation bytes are not counted. A leading byte order
     mark is not counted either. *)
  fun foldEol s =
    let
      fun go (cs, acc) =
        case cs of
            #"\r" :: #"\n" :: rest => go (rest, #"\n" :: acc)
          | #"\r" :: rest => go (rest, #"\n" :: acc)
          | c :: rest => go (rest, c :: acc)
          | [] => String.implode (List.rev acc)
    in
      go (String.explode s, [])
    end

  fun expectedPos (bytes, s, offset) =
    let
      val skip = if String.isPrefix "\239\187\191" s then 3 else 0
      val lines = String.fields (fn c => c = #"\n")
                    (foldEol (String.substring (s, skip, offset - skip)))
      val last = List.last lines
      val width =
        if bytes then String.size last
        else List.length (List.filter (fn c => ord c < 0x80 orelse ord c >= 0xC0)
                                      (String.explode last))
    in
      Int.toString (List.length lines) ^ ":" ^ Int.toString (width + 1) ^ "@" ^ Int.toString offset
    end

  val eols = ["\r", "\r\n", "\n", "\n\r", "\r\r\n"]
  val utf8Filler = eols @ ["x", " ", "\t", "\195\169", "\226\130\172", "\240\159\152\128", "ab"]
  val latin1Filler = eols @ ["x", " ", "\233", "\255", "\128", "ab"]
  (* NUL, a control character, a byte that is never UTF-8, an overlong form,
     an encoded surrogate, U+FFFE, a lone continuation byte, a cut-off lead. *)
  val badUtf8 = ["\000", "\001", "\255", "\192\128", "\237\160\128", "\239\191\190", "\128", "\226\130"]
  val latin1Decl = "<?xml version='1.0' encoding='ISO-8859-1'?>"

  (* ---- trees for renderWith --------------------------------------------- *)

  fun blank t = CharVector.all (fn c => Char.contains " \t\n\r" c) t

  (* The tree with the white space that `renderWith` may replace taken out,
     written from the documented rule rather than from the serializer: text
     that is only white space goes, unless its parent has other text or CDATA
     among its children, has nothing but text, is inside such an element, or
     is at or under `xml:space="preserve"`. *)
  fun significant (kept, node) =
    case node of
        X.Element { name, ns, attrs, children } =>
          let
            val preserve = List.exists (fn a => a = ("xml:space", "preserve")) attrs
            val mixed = List.exists (fn X.CData _ => true
                                      | X.Text t => not (blank t)
                                      | _ => false) children
            val onlyText = List.all (fn X.Text _ => true | _ => false) children
            val kept = kept orelse preserve orelse mixed orelse onlyText
            val kids = if kept then children
                       else List.filter (fn X.Text _ => false | _ => true) children
          in
            X.Element { name = name, ns = ns, attrs = attrs
                      , children = List.map (fn c => significant (kept, c)) kids }
          end
      | _ => node

  (* Put `xml:space` on some elements, and break some text into neighbouring
     pieces with an empty one between, as a tree built by hand may have it. *)
  fun decorate r node =
    case node of
        X.Element { name, ns, attrs, children } =>
          let
            val space = case next r 6 of
                            0 => [("xml:space", "default")]
                          | 1 => [("xml:space", "preserve")]
                          | _ => []
            val kids = List.concat (List.map (fn c => pieces r (decorate r c)) children)
          in
            X.Element { name = name, ns = ns, attrs = attrs @ space, children = kids }
          end
      | _ => node

  and pieces r node =
    case node of
        X.Text t =>
          if String.size t >= 2 andalso next r 3 = 0
          then [X.Text (String.substring (t, 0, 1)), X.Text "", X.Text (String.extract (t, 1, NONE))]
          else [node]
      | _ => [node]

  fun rereads (opts, d) =
    significant (false, X.normalize (X.parse (X.renderWith opts d)))
    = significant (false, X.normalize d)

  (* ---- document sources for the round-trip law -------------------------- *)

  fun genContent (r, depth) =
    let
      fun item () =
        case next r 8 of
            0 => "<?p " ^ chars r ["d", " ", "?", ">", "<", "&"] (next r 3) ^ "?>"
          | 1 => "<?q?>"
          | 2 => "<!--" ^ chars r ["c", " ", "<", "&"] (next r 3) ^ "-->"
          | 3 => "<![CDATA[" ^ chars r ["d", " ", "<", "]"] (next r 3) ^ "]]>"
          | 4 => if depth >= 3 then "" else genElementSrc (r, depth + 1)
          | _ => pick r ["t", "x y", " ", "\n", "\r\n", "&amp;", "&#13;", "&#x20;", "\195\169", "]"]
    in
      String.concat (List.tabulate (next r 7, fn _ => item ()))
    end

  and genElementSrc (r, depth) =
    let
      val name = pick r ["a", "b", "p:c"]
      val attrs = pick r ["", " k='v'", " k=\"a&lt;b\" j='\195\169'"]
      val decl = if name = "p:c" then " xmlns:p='urn:p'" else ""
      val body = genContent (r, depth)
    in
      if body = "" andalso next r 2 = 0 then "<" ^ name ^ decl ^ attrs ^ "/>"
      else "<" ^ name ^ decl ^ attrs ^ ">" ^ body ^ "</" ^ name ^ ">"
    end

  (* \195\169 is the UTF-8 form of U+00E9; as ISO-8859-1 it is the byte 233. *)
  fun toLatin1 s =
    let
      fun go (cs, acc) =
        case cs of
            #"\195" :: #"\169" :: rest => go (rest, #"\233" :: acc)
          | c :: rest => go (rest, c :: acc)
          | [] => String.implode (List.rev acc)
    in
      go (String.explode s, [])
    end

  fun isAscii s = CharVector.all (fn c => ord c < 0x80) s

  fun genDocumentSrc r =
    let
      fun miscs () =
        chars r ["<!-- m -->", "<?s a='b'?>", "<?t?>", "\n", " ", "\r\n", "<!---->"] (next r 4)
      val doctype = pick r ["", "", "<!DOCTYPE r>", "<!DOCTYPE  r SYSTEM \"r>.dtd\" >",
                            "<!DOCTYPE r [ <!ELEMENT r ANY> <!-- ]> --> <?x ]>?> ]>\r\n"]
      val pre = miscs ()
      val between = miscs ()
      val root = genElementSrc (r, 0)
      val after = miscs ()
      val rest = pre ^ doctype ^ between ^ root ^ after
    in
      case next r 6 of
          0 => "<?xml version=\"1.0\"?>" ^ rest
        | 1 => "<?xml version='1.1' encoding='utf-8' standalone='no'?>" ^ rest
        | 2 => "<?xml version=\"1.0\" encoding=\"ISO-8859-1\" standalone=\"yes\"?>" ^ toLatin1 rest
        | 3 => if isAscii rest then "<?xml version=\"1.0\" encoding=\"US-ASCII\"?>" ^ rest else rest
        | 4 => "\239\187\191" ^ rest
        | _ => rest
    end

  (* What `parseDocument (renderDocument d)` is documented to be. *)
  fun afterRoundTrip ({ decl, doctype, before = pre, root, after } : X.document) : X.document =
    { decl = Option.map (fn { version, encoding, standalone } =>
                           { version = version, encoding = Option.map (fn _ => "UTF-8") encoding
                           , standalone = standalone }) decl
    , doctype = doctype, before = pre, root = X.normalize root, after = after }

  fun lawHolds d = X.parseDocument (X.renderDocument d) = afterRoundTrip d

  (* Count the generated cases, out of `n`, for which `f` holds. *)
  fun countOf (n, seed) f =
    let
      val r = rng seed
      fun loop (i, k) = if i >= n then k else loop (i + 1, if f r then k + 1 else k)
    in
      loop (0, 0)
    end

  fun nest k = String.concat (List.tabulate (k, fn _ => "<d>"))
               ^ String.concat (List.tabulate (k, fn _ => "</d>"))

  fun run () =
    let
      (* ================================================================== *)
      val _ = Harness.section "review M1: positions of errors found before parsing"

      val () = Harness.checkString "forbidden character after LF"
                 ("2:1@4 input contains a character XML forbids", at "<a>\n\001</a>")
      val () = Harness.checkString "forbidden character after CRLF"
                 ("2:1@5 input contains a character XML forbids", at "<a>\r\n\001</a>")
      val () = Harness.checkString "invalid UTF-8 after three CRLF" ("4:1@9", pos "<a>\r\n\r\n\r\n\255</a>")
      val () = Harness.checkString "forbidden character after a lone CR" ("2:1@4", pos "<a>\r\001</a>")
      val () = Harness.checkString "after two lone CRs" ("3:1@5", pos "<a>\r\r\001</a>")
      val () = Harness.checkString "ISO-8859-1 input with CRLF"
                 ("3:1@51", pos (latin1Decl ^ "\r\n<a>\233\r\n\001</a>"))
      val () = Harness.checkString "CR, CRLF, LF, LF and CR: five line ends" ("6:2@10", pos "<a>\r\r\n\n\n\rx\001</a>")
      val () = Harness.checkString "LF then CR is two line ends" ("3:1@5", pos "<a>\n\r\001</a>")
      val () = Harness.checkString "multi-byte characters before it on the line"
                 ("2:4@14", pos "<a>\r\n\195\169\226\130\172\240\159\152\128\000</a>")
      val () = Harness.checkString "a byte order mark is not a column, but is in the offset"
                 ("2:2@9", pos "\239\187\191<a>\r\nx\001</a>")
      val () = Harness.checkString "the bad byte first on the first line" ("1:1@0", pos "\001<a/>")
      val () = Harness.checkString "CR as the last byte before it" ("2:1@5", pos "<a/>\r\255")
      val () = Harness.checkString "errors the parser finds are placed as before: CRLF"
                 ("2:6@10 unknown entity: &bad;", at "<a>\r\n&bad;</a>")
      val () = Harness.checkString "errors the parser finds are placed as before: lone CR"
                 ("2:6@9 unknown entity: &bad;", at "<a>\r&bad;</a>")
      val () = Harness.checkString "parseDocumentResult uses the same positions"
                 ("2:1@5 input contains a character XML forbids",
                  case X.parseDocumentResult "<a>\r\n\001</a>" of
                      X.Error e => showErr e
                    | X.Ok _ => "ok")

      val () = forAll "600 inputs with a bad byte after mixed line ends: the offset is the bad byte" (600, 21)
                 (fn r =>
                    let
                      val bom = if next r 5 = 0 then "\239\187\191" else ""
                      val head = bom ^ "<a>" ^ chars r utf8Filler (next r 9)
                      val src = head ^ pick r badUtf8 ^ chars r utf8Filler (next r 4) ^ "</a>"
                    in
                      pos src = expectedPos (false, src, String.size head)
                    end)
      val () = forAll "400 ISO-8859-1 inputs with a forbidden character" (400, 22)
                 (fn r =>
                    let
                      (* \233 then x is not UTF-8, so the input is converted *)
                      val head = latin1Decl ^ chars r eols (next r 2) ^ "<a>\233x"
                                 ^ chars r latin1Filler (next r 9)
                      val src = head ^ pick r ["\000", "\001", "\031"] ^ chars r latin1Filler (next r 4) ^ "</a>"
                    in
                      pos src = expectedPos (true, src, String.size head)
                    end)
      val () = forAll "600 inputs with a wrong closing tag after mixed line ends" (600, 23)
                 (fn r =>
                    let
                      val bom = if next r 5 = 0 then "\239\187\191" else ""
                      val head = bom ^ "<a>" ^ chars r utf8Filler (next r 9) ^ "</b"
                      val src = head ^ ">" ^ chars r utf8Filler (next r 4)
                    in
                      pos src = expectedPos (false, src, String.size head)
                    end)
      val () = forAll "400 inputs with an unknown entity: reported at the next tag" (400, 24)
                 (fn r =>
                    let
                      val head = "<a>" ^ chars r utf8Filler (next r 6) ^ "&bad;" ^ chars r utf8Filler (next r 6)
                      val src = head ^ "</a>" ^ chars r eols (next r 2)
                    in
                      pos src = expectedPos (false, src, String.size head)
                    end)
      val () = forAll "400 ISO-8859-1 inputs with a wrong closing tag" (400, 25)
                 (fn r =>
                    let
                      val head = latin1Decl ^ chars r eols (next r 2) ^ "<a>\233x"
                                 ^ chars r latin1Filler (next r 9) ^ "</b"
                      val src = head ^ ">"
                    in
                      pos src = expectedPos (true, src, String.size head)
                    end)
      val () = forAll "1000 damaged documents: line and column follow from the offset" (1000, 26)
                 (fn r =>
                    let
                      val s = X.render (gen (r, false))
                      val i = next r (String.size s)
                      val damaged = String.substring (s, 0, i)
                                    ^ pick r (badUtf8 @ eols @ ["<", "&", "\"", ">", "/"])
                                    ^ String.extract (s, i + 1, NONE)
                    in
                      case X.parseResult damaged of
                          X.Ok _ => true
                        | X.Error { offset, ... } =>
                            pos damaged = expectedPos (false, damaged, offset)
                    end)

      (* ================================================================== *)
      val _ = Harness.section "review S1: renderWith never indents inside mixed content"

      val two = { indent = SOME 2, declaration = false }
      val mixedDefault = "<p>text<b xml:space=\"default\"><i/><i/></b></p>"
      val () = Harness.checkString "xml:space=\"default\" under mixed content"
                 (mixedDefault, X.renderWith two (X.parse mixedDefault))
      val () = checkNode "and the output reads back as the same tree"
                 (X.parse mixedDefault, X.parse (X.renderWith two (X.parse mixedDefault)))
      val underPreserve = "<a xml:space=\"preserve\"><b xml:space=\"default\"><c/><d><e/></d></b></a>"
      val () = Harness.checkString "xml:space=\"default\" under xml:space=\"preserve\""
                 (underPreserve, X.renderWith two (X.parse underPreserve))
      val () = Harness.checkString "xml:space=\"default\" alone changes nothing"
                 ("<a xml:space=\"default\">\n  <b/>\n</a>",
                  X.renderWith two (X.parse "<a xml:space=\"default\"><b/></a>"))
      val () = Harness.checkString "deeper descendants of mixed content stay as they are"
                 ("<r>\n  <p>t<b><c><d/><d/></c></b></p>\n  <q>\n    <d/>\n  </q>\n</r>",
                  X.renderWith two (X.parse "<r><p>t<b><c><d/><d/></c></b></p><q><d/></q></r>"))
      val () = Harness.checkString "CDATA counts as text for its descendants too"
                 ("<p><![CDATA[x]]><b xml:space=\"default\"><i/><i/></b></p>",
                  X.renderWith two (X.parse "<p><![CDATA[x]]><b xml:space=\"default\"><i/><i/></b></p>"))

      fun opts r = { indent = SOME (pick r [0, 1, 2, 5, ~3]), declaration = next r 2 = 0 }
      val () = forAll "1500 generated trees with xml:space: the output reads back equal, replaceable white space aside"
                 (1500, 31)
                 (fn r => let val d = decorate r (gen (r, false)) in rereads (opts r, d) end)
      val () = forAll "500 generated trees without white-space-only text: the same" (500, 32)
                 (fn r => let val d = decorate r (gen (r, true)) in rereads (opts r, d) end)
      val () = forAll "800 generated trees under mixed content are written as render writes them" (800, 33)
                 (fn r =>
                    let val d = X.elem "w" [] [X.Text "t", decorate r (gen (r, false))]
                    in X.renderWith { indent = SOME (pick r [0, 2, 5]), declaration = false } d = X.render d end)
      val () = forAll "800 generated trees under xml:space=\"preserve\" likewise" (800, 34)
                 (fn r =>
                    let val d = X.elem "w" [("xml:space", "preserve")] [decorate r (gen (r, false))]
                    in X.renderWith { indent = SOME (pick r [0, 2, 5]), declaration = false } d = X.render d end)
      val () = Harness.check "the generator does put xml:space=\"default\" inside mixed content"
                 (countOf (300, 31)
                    (fn r =>
                       let
                         val d = decorate r (gen (r, false))
                         fun inside (X.Element { attrs, children, ... }, mixed) =
                               (mixed andalso List.exists (fn a => a = ("xml:space", "default")) attrs
                                andalso List.exists (fn X.Element _ => true | _ => false) children)
                               orelse
                               let val mixed = mixed orelse List.exists (fn X.Text t => not (blank t)
                                                                          | X.CData _ => true
                                                                          | _ => false) children
                               in List.exists (fn c => inside (c, mixed)) children end
                           | inside _ = false
                       in
                         inside (d, false)
                       end) >= 10)
      val () = forAll "with no indent the output is render's, whatever xml:space says" (300, 35)
                 (fn r => let val d = decorate r (gen (r, false))
                          in X.renderWith { indent = NONE, declaration = false } d = X.render d end)

      (* ================================================================== *)
      val _ = Harness.section "review S2: renderWith on deep documents"

      (* k levels of <d>: 9k - 5 bytes with line breaks alone, and 2 (k-1)^2
         spaces more at two per level. *)
      val deep4000 = X.parse (nest 4000)
      val out4000 = X.renderWith two deep4000
      val () = Harness.checkInt "4000 levels indented by two: size (32 MB)"
                 (9 * 4000 - 5 + 2 * 3999 * 3999, String.size out4000)
      val () = Harness.checkString "its first lines" ("<d>\n  <d>\n    <d>\n", String.substring (out4000, 0, 18))
      val () = Harness.check "reads back as the same tree, white space aside"
                 (significant (false, X.parse out4000) = deep4000)
      val deep = X.parse (nest 20000)
      val zero = X.renderWith { indent = SOME 0, declaration = false } deep
      val () = Harness.checkInt "20000 levels with line breaks only: size" (9 * 20000 - 5, String.size zero)
      val () = Harness.check "and it reads back" (significant (false, X.parse zero) = deep)
      val () = Harness.checkInt "render on 20000 levels" (7 * 20000 - 3, String.size (X.render deep))
      val () = Harness.checkInt "renderDocument on 20000 levels"
                 (7 * 20000 - 3,
                  String.size (X.renderDocument { decl = NONE, doctype = NONE, before = [], root = deep, after = [] }))
      val wideSrc = "<r>" ^ String.concat (List.tabulate (200000, fn _ => "<i/>")) ^ "</r>"
      val wide = X.parse wideSrc
      val () = Harness.checkInt "200000 siblings indented by two: size"
                 (String.size wideSrc + 200000 * 3 + 1, String.size (X.renderWith two wide))

      (* ================================================================== *)
      val _ = Harness.section "review S3: normalize and the other new functions at size"

      val texts = X.normalize (X.elem "a" [] (List.tabulate (1000000, fn _ => X.Text "x")))
      val () = Harness.checkInt "1000000 neighbouring Text nodes become one" (1, List.length (X.children texts))
      val () = Harness.checkInt "holding all of the text" (1000000, String.size (X.textContent texts))
      val chopped = X.parse ("<a>" ^ String.concat (List.tabulate (100000, fn _ => "x<?p?>")) ^ "</a>")
      val () = Harness.checkInt "parse leaves 100000 pieces around processing instructions"
                 (100000, List.length (X.children chopped))
      val () = Harness.check "and normalize joins them"
                 (X.normalize chopped
                  = X.elem "a" [] [X.Text (CharVector.tabulate (100000, fn _ => #"x"))])
      val () = Harness.check "normalize keeps other nodes, drops empty text, joins runs"
                 (X.normalize (X.elem "a" [] [X.Text "", X.Text "a", X.Text "", X.Text "b", X.Comment "c",
                                              X.Text "", X.CData "", X.Text "d", X.Text "e", X.Text "f",
                                              X.elem "g" [] [X.Text "h", X.Text "i"], X.Text ""])
                  = X.elem "a" [] [X.Text "ab", X.Comment "c", X.CData "", X.Text "def",
                                   X.elem "g" [] [X.Text "hi"]])
      val () = Harness.check "normalize on 20000 levels changes nothing" (X.normalize deep = deep)
      val () = Harness.checkInt "fold on 20000 levels" (20000, X.fold (fn (_, k) => k + 1) 0 deep)
      val () = Harness.checkInt "byNameNs on 20000 levels" (20000, List.length (X.byNameNs (NONE, "d") deep))
      val () = Harness.checkInt "findAllNs on 20000 levels" (20000, List.length (X.findAllNs (fn _ => true) deep))
      val () = Harness.checkInt "findAll on 20000 levels" (20000, List.length (X.findAll (fn _ => true) deep))
      val layered = List.foldl (fn (_, inner) => X.elem "d" [] [X.Text "t", inner, X.Text "u"])
                               (X.elem "d" [] []) (List.tabulate (20000, fn i => i))
      val () = Harness.checkInt "textContent through 20000 levels" (40000, String.size (X.textContent layered))
      val () = Harness.checkInt "childText through 20000 levels"
                 (39998, String.size (valOf (X.childText "d" layered)))
      val () = Harness.check "normalize on 200000 siblings changes nothing" (X.normalize wide = wide)
      val () = Harness.checkInt "fold on 200000 siblings" (200001, X.fold (fn (_, k) => k + 1) 0 wide)
      val () = Harness.checkInt "childElements on 200000 siblings" (200000, List.length (X.childElements wide))
      val () = Harness.checkInt "childrenNamed on 200000 siblings" (200000, List.length (X.childrenNamed "i" wide))
      val () = Harness.checkInt "findAllNs on 200000 siblings" (200001, List.length (X.findAllNs (fn _ => true) wide))
      val () = Harness.checkInt "byNameNs on 200000 siblings" (200000, List.length (X.byNameNs (NONE, "i") wide))
      val () = Harness.check "mapChildren on 200000 siblings"
                 (X.mapChildren (fn n => n) wide = wide)
      val () = Harness.checkInt "unescape on 200000 references"
                 (200000, String.size (X.unescape (String.concat (List.tabulate (200000, fn _ => "&amp;")))))
      val longSrc = "<a>" ^ String.concat (List.tabulate (200000, fn _ => "\195\169\r\n")) ^ "\001</a>"
      val () = Harness.checkString "an error on line 200001 is located"
                 ("200001:1@800003", pos longSrc)
      val () = Harness.check "findAll still calls the predicate in document order"
                 (let
                    val seen = ref []
                    val t = X.parse "<a><b><c/>t</b><!--x--><d/></a>"
                    val hits = X.findAll (fn n => (seen := n :: !seen; true)) t
                  in
                    hits = List.rev (!seen) andalso List.length hits = 6
                    andalso List.map X.localName hits
                            = [SOME "a", SOME "b", SOME "c", NONE, NONE, SOME "d"]
                  end)

      (* ================================================================== *)
      val _ = Harness.section "review S4: the round-trip law of renderDocument"

      val withPI = X.parseDocument "<a>x<?p?>y</a>"
      val again = X.parseDocument (X.renderDocument withPI)
      val () = checkNode "a processing instruction between text: parse keeps two pieces"
                 (X.elem "a" [] [X.Text "x", X.Text "y"], #root withPI)
      val () = checkNode "the round trip joins them" (X.elem "a" [] [X.Text "xy"], #root again)
      val () = Harness.check "which is the document with its root normalized" (again = afterRoundTrip withPI)
      val () = Harness.check "and from there on the round trip is exact"
                 (X.parseDocument (X.renderDocument again) = again)
      val () = forAll "1500 generated documents: parseDocument (renderDocument d) is d, root normalized, encoding UTF-8"
                 (1500, 41)
                 (fn r => lawHolds (X.parseDocument (genDocumentSrc r)))
      val () = forAll "a second round trip changes nothing" (500, 42)
                 (fn r => let val d = X.parseDocument (X.renderDocument (X.parseDocument (genDocumentSrc r)))
                          in X.parseDocument (X.renderDocument d) = d end)
      val () = Harness.check "the generator makes roots that normalize changes"
                 (countOf (1500, 41) (fn r => let val d = X.parseDocument (genDocumentSrc r)
                                              in X.normalize (#root d) <> #root d end) >= 100)
      val () = Harness.check "and declarations that name another encoding"
                 (countOf (1500, 41) (fn r => case #decl (X.parseDocument (genDocumentSrc r)) of
                                                  SOME { encoding = SOME e, ... } => e <> "UTF-8"
                                                | _ => false) >= 100)
      val () = Harness.check "and document type declarations, and items around the root"
                 (countOf (1500, 41) (fn r => let val d = X.parseDocument (genDocumentSrc r)
                                              in Option.isSome (#doctype d) andalso not (List.null (#before d))
                                                 andalso not (List.null (#after d)) end) >= 100)

      (* ================================================================== *)
      val _ = Harness.section "review S5: renderDocument declares the encoding it writes"

      val latin1 = X.parseDocument "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a>\233</a>"
      val () = Harness.checkString "ISO-8859-1 input is written as UTF-8 and says so"
                 ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<a>\195\169</a>", X.renderDocument latin1)
      val () = checkOpt "the record keeps the label that was read"
                 (SOME "ISO-8859-1", #encoding (valOf (#decl latin1)))
      val () = checkOpt "after a round trip the label is UTF-8"
                 (SOME "UTF-8", #encoding (valOf (#decl (X.parseDocument (X.renderDocument latin1)))))
      val () = checkNode "and the text is the same" (#root latin1, #root (X.parseDocument (X.renderDocument latin1)))
      fun withDecl (e, root) : X.document =
        { decl = SOME { version = "1.0", encoding = e, standalone = NONE }
        , doctype = NONE, before = [], root = root, after = [] }
      val () = Harness.checkString "a record built by hand with another label"
                 ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<a>\195\169</a>",
                  X.renderDocument (withDecl (SOME "UTF-16", X.elem "a" [] [X.Text "\195\169"])))
      val () = Harness.checkString "the label is written in one spelling"
                 ("<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n<a/>",
                  X.renderDocument (X.parseDocument "<?xml version='1.0' encoding='utf-8'?><a/>"))
      val () = Harness.checkString "no encoding in the record: none written"
                 ("<?xml version=\"1.0\"?>\n<a/>", X.renderDocument (withDecl (NONE, X.elem "a" [] [])))
      val () = raisesXmlMsg "a label that is not an encoding name is still refused"
                 ("malformed encoding name: UTF 8",
                  fn () => X.renderDocument (withDecl (SOME "UTF 8", X.elem "a" [] [])))

      (* ================================================================== *)
      val _ = Harness.section "review notes: what renderDocument refuses"

      fun doc (dt, pre, post) : X.document =
        { decl = NONE, doctype = dt, before = pre, root = X.elem "a" [] [], after = post }
      fun refuses name (msg, d) = raisesXmlMsg name (msg, fn () => X.renderDocument d)
      val dtMsg = "document type declaration cannot be written as given"
      val () = refuses "a DOCTYPE that closes itself and goes on" (dtMsg, doc (SOME "a><evil/><!--", [], []))
      val () = refuses "a DOCTYPE that closes itself and adds a comment" (dtMsg, doc (SOME "a><!--x--", [], []))
      val () = refuses "a DOCTYPE with an open literal" (dtMsg, doc (SOME "a SYSTEM \"x", [], []))
      val () = refuses "a DOCTYPE with an open subset" (dtMsg, doc (SOME "a [", [], []))
      val () = refuses "a DOCTYPE with a forbidden character" (dtMsg, doc (SOME "a\000", [], []))
      val () = refuses "a DOCTYPE with invalid UTF-8" (dtMsg, doc (SOME "a\255", [], []))
      val () = refuses "a DOCTYPE with a CR" (dtMsg, doc (SOME "a\r[]", [], []))
      val () = refuses "a DOCTYPE starting with white space" (dtMsg, doc (SOME " a", [], []))
      val () = Harness.checkString "a DOCTYPE with > inside a literal and a subset is written"
                 ("<!DOCTYPE a SYSTEM \">\" [<!ELEMENT a (b>]>\n<a/>",
                  X.renderDocument (doc (SOME "a SYSTEM \">\" [<!ELEMENT a (b>]", [], [])))
      val () = refuses "processing instruction data with a forbidden character"
                 ("processing instruction contains invalid UTF-8 or a character XML forbids",
                  doc (NONE, [X.MiscPI ("p", "x\000y")], []))
      val () = refuses "processing instruction data with invalid UTF-8"
                 ("processing instruction contains invalid UTF-8 or a character XML forbids",
                  doc (NONE, [], [X.MiscPI ("p", "x\255")]))
      val () = refuses "processing instruction data with a CR"
                 ("processing instruction contains a carriage return, which is read back as a line feed",
                  doc (NONE, [X.MiscPI ("p", "x\ry")], []))
      val () = refuses "processing instruction data starting with white space"
                 ("processing instruction data starts with white space",
                  doc (NONE, [X.MiscPI ("p", "  x")], []))
      val () = refuses "processing instruction data containing ?>"
                 ("processing instruction contains ?>", doc (NONE, [X.MiscPI ("p", "a?>b")], []))
      val () = refuses "a target that is not UTF-8 (Xml, not the decoder's exception)"
                 ("malformed processing instruction target: p\255", doc (NONE, [X.MiscPI ("p\255", "")], []))
      val () = refuses "a target with a colon"
                 ("malformed processing instruction target: p:q", doc (NONE, [X.MiscPI ("p:q", "")], []))
      val () = refuses "an empty target"
                 ("malformed processing instruction target: ", doc (NONE, [X.MiscPI ("", "x")], []))
      val () = refuses "a comment with a CR"
                 ("comment contains a carriage return, which is read back as a line feed",
                  doc (NONE, [X.MiscComment "x\ry"], []))
      val () = refuses "a comment with a forbidden character"
                 ("comment contains invalid UTF-8 or a character XML forbids",
                  doc (NONE, [], [X.MiscComment "x\011y"]))
      val () = Harness.checkString "data ending in ? is fine"
                 ("<?p a??>\n<a/>", X.renderDocument (doc (NONE, [X.MiscPI ("p", "a?")], [])))

      val hostile = ["a", " ", ">", "<", "[", "]", "\"", "'", "<!--", "-->", "--", "-", "<?", "?>", "?", "\r", "\n",
                     "\000", "\255", "\195\169", "<a/>", "x", "&", "]]>"]
      val targets = ["p", "p", "q-r", "xml", "XmL", "a b", "p:q", "", "1p", "\195\169", "p\255", "xml-x"]
      fun genHostile r : X.document =
        let
          fun str k = chars r hostile (next r k)
          fun item () = if next r 2 = 0 then X.MiscComment (str 4) else X.MiscPI (pick r targets, str 4)
          fun items () = List.tabulate (next r 3, fn _ => item ())
        in
          { decl = if next r 2 = 0 then NONE
                   else SOME { version = pick r ["1.0", "1.1", "1.0", "2.0"]
                             , encoding = pick r [NONE, SOME "UTF-8", SOME "ISO-8859-1", SOME "UTF-16", SOME "x y"]
                             , standalone = pick r [NONE, SOME true, SOME false] }
          , doctype = if next r 2 = 0 then NONE else SOME (str 5)
          , before = items (), root = X.elem "a" [] [X.Text "t"], after = items () }
        end
      (* "refused" (with Xml), "same" (reads back as the law says) or "differs"
         (anything else, another exception included) *)
      fun fate d =
        (case (SOME (X.renderDocument d) handle X.Xml _ => NONE) of
             NONE => "refused"
           | SOME s => if X.parseDocument s = afterRoundTrip d then "same" else "differs")
        handle _ => "differs"
      val () = forAll "4000 documents built from hostile strings: refused with Xml, or written so that they read back"
                 (4000, 51)
                 (fn r => fate (genHostile r) <> "differs")
      val () = Harness.check "a good share of them is written"
                 (countOf (4000, 51) (fn r => fate (genHostile r) = "same") >= 400)
      val () = Harness.check "and a good share refused"
                 (countOf (4000, 51) (fn r => fate (genHostile r) = "refused") >= 400)

      (* ================================================================== *)
      val _ = Harness.section "review notes: names given to attrName and elementName"

      val sc = X.enter X.emptyScope (X.elem "a" [("xmlns", "urn:d"), ("xmlns:p", "urn:p"), ("xmlns:q", "")] [])
      fun show { ns, name } = optToString ns ^ " " ^ name
      val () = Harness.checkString "a prefixed name" ("SOME \"urn:p\" b", show (X.attrName sc "p:b"))
      val () = Harness.checkString "a plain attribute name" ("NONE b", show (X.attrName sc "b"))
      val () = Harness.checkString "a plain element name" ("SOME \"urn:d\" b", show (X.elementName sc "b"))
      val malformed = ["p:a:b", "p:", ":a", "", ":", "1a", "a b", "p:1a", "a\255", "a<", "-a", "p::a", ".a",
                       "p:-a", "p:.a", "a:b:", "\195\169:", "\195\151", "a\000"]
      val () = List.app (fn raw =>
                           raisesXmlMsg ("attrName refuses \"" ^ String.toString raw ^ "\"")
                             ("malformed name: " ^ raw, fn () => X.attrName sc raw))
                        malformed
      val () = Harness.check "elementName refuses each of them with the same message"
                 (List.all (fn raw => ((ignore (X.elementName sc raw); false)
                                       handle X.Xml m => m = "malformed name: " ^ raw | _ => false))
                           malformed)
      val () = raisesXmlMsg "attrsNs refuses an element built with such a name"
                 ("malformed name: p:a:b", fn () => X.attrsNs sc (X.elem "e" [("p:a:b", "1")] []))
      val () = checkOpt "getAttrNs does not find it under a made-up local name"
                 (NONE, X.getAttrNs sc (X.elem "e" [("p:a:b", "1")] []) (SOME "urn:p", "a:b"))
      val () = checkOpt "xmlns:q=\"\" in a tree built by hand binds nothing" (NONE, X.lookupPrefix sc "q")
      val () = raisesXmlMsg "so q:a is an unbound prefix"
                 ("unbound namespace prefix: q", fn () => X.attrName sc "q:a")
      val () = checkOpt "and getAttrNs does not match it in the namespace \"\""
                 (NONE, X.getAttrNs sc (X.elem "e" [("q:a", "1")] []) (SOME "", "a"))
      val () = Harness.check "names the parser accepted are accepted here"
                 (List.all (fn raw => ((ignore (X.elementName sc raw); true) handle _ => false))
                           ["a", "p:a", "_a", "a-b.c", "\195\169", "p:\206\187", "xml:lang", "xmlns:p", "xmlns",
                            "a.", "A_1", "p:b-2.c", "p:_", "a\194\183"])

      (* ================================================================== *)
      val _ = Harness.section "review notes: encodings parseDocument does not read"

      fun enc e = "<?xml version='1.0' encoding='" ^ e ^ "'?><a/>"
      val unsupported = ["EBCDIC-x", "UTF-16", "tf-8", "latin1", "UTF8", "ISO-8859-2", "windows-1252", "ASCII"]
      val () = List.app (fn e =>
                           raisesXmlMsg ("parseDocument refuses " ^ e)
                             ("unsupported encoding: " ^ e, fn () => X.parseDocument (enc e)))
                        unsupported
      val () = Harness.check "parse still skips the declaration and reads them all"
                 (List.all (fn e => X.parse (enc e) = X.elem "a" [] []) unsupported)
      val () = Harness.check "parseResult too"
                 (List.all (fn e => X.parseResult (enc e) = X.Ok (X.elem "a" [] [])) unsupported)
      val () = Harness.check "UTF-8, ISO-8859-1 and US-ASCII are read, in any case"
                 (List.all (fn e => #root (X.parseDocument (enc e)) = X.elem "a" [] [])
                           ["UTF-8", "utf-8", "Utf-8", "ISO-8859-1", "iso-8859-1", "US-ASCII", "us-ascii"])
      val () = Harness.checkString "the error is placed at the end of the declaration"
                 ("1:40@39 unsupported encoding: UTF-16",
                  case X.parseDocumentResult (enc "UTF-16") of X.Error e => showErr e | X.Ok _ => "ok")
      val () = Harness.checkString "US-ASCII input with a byte above 0x7F: placed at that byte"
                 ("2:5@47 byte above 0x7F in US-ASCII input",
                  case X.parseDocumentResult "<?xml version='1.0' encoding='US-ASCII'?>\r\n<a>x\195\169</a>" of
                      X.Error e => showErr e
                    | X.Ok _ => "ok")
      val () = checkNode "which parse reads as UTF-8, as before"
                 (X.elem "a" [] [X.Text "x\195\169"],
                  X.parse "<?xml version='1.0' encoding='US-ASCII'?>\r\n<a>x\195\169</a>")
    in
      ()
    end
end
