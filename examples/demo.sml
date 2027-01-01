(* examples/demo.sml

   A small tour of `sml-xml`. Built and run by `make example`. Parses a tiny
   namespaced document, queries it with the DOM helpers, and re-renders it. *)

fun line s = print (s ^ "\n")

val doc =
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n\
  \<catalog xmlns=\"urn:store\" xmlns:m=\"urn:meta\">\n\
  \  <!-- two books -->\n\
  \  <book id=\"b1\"><title>SML &amp; You</title><m:tag>&#955;-calculus</m:tag></book>\n\
  \  <book id=\"b2\"><title>XML in &#x3bb;</title><note><![CDATA[raw <xml> ok]]></note></book>\n\
  \</catalog>"

val () = line "== sml-xml demo =="
val () = line ""

val dom = Xml.parse doc

(* ---- query ---- *)
val titles = List.map Xml.textContent (Xml.byName "title" dom)
val () = line ("titles      : " ^ String.concatWith " | " titles)

val books = Xml.byName "book" dom
val () = line ("book count  : " ^ Int.toString (List.length books))
val ids =
  List.mapPartial (fn b => Xml.getAttr b "id") books
val () = line ("book ids    : " ^ String.concatWith ", " ids)

val tags = Xml.byName "tag" dom
val () =
  List.app
    (fn t => line ("m:tag       : " ^ Xml.textContent t
                   ^ "  (ns=" ^ (case Xml.nsOf t of SOME u => u | NONE => "-") ^ ")"))
    tags

(* ---- round-trip ---- *)
val again = Xml.parse (Xml.render dom)
val () = line ("round-trips : " ^ Bool.toString (again = dom))

val () = line ""
val () = line "re-rendered:"
val () = line (Xml.render dom)

(* ---- navigation helpers ---- *)
val () = line ""
val first = valOf (Xml.child "book" dom)
val () = line ("first title : " ^ valOf (Xml.childText "title" first))
val () = line ("child elems : " ^ Int.toString (List.length (Xml.childElements dom))
               ^ " of " ^ Int.toString (List.length (Xml.children dom)) ^ " children")
val () = line ("node count  : " ^ Int.toString (Xml.fold (fn (_, k) => k + 1) 0 dom))

(* ---- namespace-aware lookups: find by URI, whatever the prefix ---- *)
val sheet = Xml.parse "<sheet xmlns:rel=\"urn:relationships\" rel:id=\"rId1\" id=\"7\"/>"
val () = line ("rel:id by ns: "
               ^ valOf (Xml.getAttrNs Xml.emptyScope sheet (SOME "urn:relationships", "id")))
val () = line ("m:tag by ns : "
               ^ Int.toString (List.length (Xml.byNameNs (SOME "urn:meta", "tag") dom)))

(* ---- building, editing and pretty-printing ---- *)
val built =
  Xml.setAttr ("version", "2")
    (Xml.elem "config" []
       [ Xml.elem "name" [] [Xml.text "demo & co"]
       , Xml.elem "paths" [] [Xml.elem "path" [("dir", "a/b")] [], Xml.elem "path" [("dir", "c")] []]
       , Xml.elem "note" [] [Xml.text "mixed ", Xml.elem "b" [] [Xml.text "content"], Xml.text " stays"] ])
val () = line ""
val () = line "built and indented:"
val () = line (Xml.renderWith { indent = SOME 2, declaration = true } built)

(* ---- errors with a position ---- *)
val () = line ""
val () =
  case Xml.parseResult "<a>\n  <b>\n</a>" of
      Xml.Ok _ => line "parsed"
    | Xml.Error e => line ("parse error : " ^ Xml.errorToString e)

(* ---- whole documents: declaration, DOCTYPE, comments, PIs ---- *)
val whole = Xml.parseDocument
  "<?xml version=\"1.0\" standalone=\"yes\"?>\n\
  \<?xml-stylesheet href=\"s.xsl\"?>\n<!DOCTYPE note>\n<note>hi</note>\n<!-- end -->"
val () = line ""
val () = line ("version     : " ^ #version (valOf (#decl whole)))
val () = line ("doctype     : " ^ valOf (#doctype whole))
val () = line ("before/after: " ^ Int.toString (List.length (#before whole)) ^ "/"
               ^ Int.toString (List.length (#after whole)))
val () = line "document again:"
val () = line (Xml.renderDocument whole)

(* ---- positions are in the bytes you passed; output is labelled UTF-8 ---- *)
val () =
  case Xml.parseResult "<a>\r\n<b>\r</a>" of
      Xml.Ok _ => line "parsed"
    | Xml.Error (e as { offset, ... }) =>
        line ("CRLF and CR  : " ^ Xml.errorToString e ^ " (byte " ^ Int.toString offset ^ ")")
val latin1 = Xml.parseDocument "<?xml version=\"1.0\" encoding=\"ISO-8859-1\"?><a>caf\233</a>"
val () = line ("read as     : " ^ valOf (#encoding (valOf (#decl latin1))))
val () = line "written as  :"
val () = line (Xml.renderDocument latin1)
val () = line ("refused     : "
               ^ ((ignore (Xml.renderDocument
                    { decl = NONE, doctype = SOME "a><b/", before = [], root = #root latin1, after = [] });
                   "no")
                  handle Xml.Xml m => m))
