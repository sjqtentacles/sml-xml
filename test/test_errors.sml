(* test_errors.sml -- positions of errors, and that every documented failure
   is an `Xml` and nothing else. *)

structure ErrorTests =
struct
  structure X = Xml
  open Support
  open Support2

  fun showErr ({ line, col, offset, msg } : X.error) =
    Int.toString line ^ ":" ^ Int.toString col ^ "@" ^ Int.toString offset ^ " " ^ msg

  fun at src =
    case X.parseResult src of
        X.Ok _ => "ok"
      | X.Error e => showErr e

  fun run () =
    let
      val _ = Harness.section "parseResult"

      val () = Harness.check "Ok carries what parse returns"
                 (case X.parseResult "<a><b/></a>" of
                      X.Ok n => n = X.parse "<a><b/></a>"
                    | X.Error _ => false)
      val () = Harness.checkString "empty input" ("1:1@0 missing root element", at "")
      val () = Harness.checkString "mismatched tag on the third line"
                 ("3:4@13 mismatched closing tag </a> for <b>", at "<a>\n  <b>\n</a>")
      val () = Harness.checkString "CRLF line ends: same line and column, offset into the input as given"
                 ("3:4@13 mismatched closing tag </a> for <b>", at "<a>\r\n<b>\r\n</a>")
      val () = Harness.checkString "a lone CR ends a line too"
                 ("3:4@11 mismatched closing tag </a> for <b>", at "<a>\r<b>\r</a>")
      val () = Harness.checkString "the column counts characters, the offset bytes"
                 ("1:11@12 unknown entity: &bad;", at "<a>\195\169\195\169&bad;</a>")
      val () = Harness.checkString "a forbidden character is located"
                 ("2:1@4 input contains a character XML forbids", at "<a>\n\001</a>")
      val () = Harness.checkString "invalid UTF-8 is located"
                 ("1:4@3", String.substring (at "<a>\255</a>", 0, 5))
      val () = Harness.check "and says so"
                 (String.isPrefix "1:4@3 invalid UTF-8" (at "<a>\255</a>"))
      val () = Harness.checkString "an encoded surrogate is located"
                 ("1:5@4", String.substring (at "<a>x\237\160\128</a>", 0, 5))
      val () = Harness.checkString "a byte order mark is not a column"
                 ("1:4@6 unexpected end of input; missing closing tag", at "\239\187\191<a>")
      val () = Harness.checkString "trailing content"
                 ("2:1@5 trailing content after root element", at "<a/>\nx")
      val () = Harness.checkString "unterminated comment stops at the end"
                 ("1:10@9 unterminated comment", at "<a><!-- x")
      val () = Harness.checkString "a duplicate attribute is reported at the end of its tag"
                 ("1:16@15 duplicate attribute: x", at "<a x='1' x='2' />")
      val decl = "<?xml version='1.0' encoding='ISO-8859-1'?>"
      val () = Harness.checkString "ISO-8859-1 input: offset into the bytes as given"
                 ("1:" ^ Int.toString (String.size decl + 6) ^ "@" ^ Int.toString (String.size decl + 5)
                  ^ " expected a name",
                  at (decl ^ "<a>\233<</a>"))
      val () = Harness.checkString "errorToString"
                 ("3:4: mismatched closing tag </a> for <b>",
                  case X.parseResult "<a>\n  <b>\n</a>" of
                      X.Error e => X.errorToString e
                    | X.Ok _ => "ok")
      val () = Harness.checkString "errorToString on a made-up error"
                 ("12:34: boom", X.errorToString { line = 12, col = 34, offset = 99, msg = "boom" })

      val bad = [ "", "<a>", "<a></b>", "<a>&x;</a>", "<a b='1' b='2'/>", "<a>\n\n<b>\n", "<a/>junk"
                , "<a>\000</a>", "<a xmlns:p=''/>", "\239\187\191", "<a>\r\n\r\n&#0;</a>" ]
      val () = Harness.check "parse raises the message parseResult reports"
                 (List.all (fn s =>
                              case X.parseResult s of
                                  X.Ok _ => false
                                | X.Error { msg, ... } =>
                                    ((ignore (X.parse s); false) handle X.Xml m => m = msg))
                           bad)
      val () = Harness.check "positions lie inside the input"
                 (List.all (fn s =>
                              case X.parseResult s of
                                  X.Ok _ => false
                                | X.Error { line, col, offset, ... } =>
                                    line >= 1 andalso col >= 1 andalso offset >= 0
                                    andalso offset <= String.size s)
                           bad)
      val () = Harness.check "parseOpt still returns NONE for them"
                 (List.all (fn s => X.parseOpt s = NONE) bad)

      val _ = Harness.section "every documented failure raises Xml"

      val cases =
        [ ("unterminated comment", "<a><!-- x</a>", "unterminated comment")
        , ("unterminated CDATA", "<a><![CDATA[x</a>", "unterminated CDATA section")
        , ("unterminated processing instruction", "<a><?p x</a>", "unterminated processing instruction")
        , ("unterminated attribute value", "<a b=\"c/>", "unterminated attribute value")
        , ("trailing content", "<a/><b/>", "trailing content after root element")
        , ("empty character reference", "<a>&#;</a>", "empty character reference")
        , ("empty hex character reference", "<a>&#x;</a>", "empty character reference")
        , ("out-of-range character reference", "<a>&#1114112;</a>", "character reference out of range")
        , ("very long character reference", "<a>&#9999999999;</a>", "character reference out of range")
        , ("malformed character reference", "<a>&#12z;</a>", "malformed character reference")
        , ("capital X in a character reference", "<a>&#X41;</a>", "malformed character reference")
        , ("forbidden character reference", "<a>&#0;</a>", "character reference to a character XML forbids")
        , ("unterminated entity", "<a>&amp</a>", "unterminated entity reference")
        , ("unknown entity", "<a>&nbsp;</a>", "unknown entity: &nbsp;")
        , ("missing =", "<a b/>", "expected '=' in attribute")
        , ("unquoted value", "<a b=c/>", "expected quote for attribute value")
        , ("missing value", "<a b=", "expected attribute value")
        , ("malformed closing tag", "<a></a b='1'>", "malformed closing tag")
        , ("mismatched closing tag", "<a></b>", "mismatched closing tag </b> for <a>")
        , ("missing closing tag", "<a><b></b>", "unexpected end of input; missing closing tag")
        , ("end of input inside a tag", "<a b='1'", "unexpected end of input inside a tag")
        , ("malformed start tag", "<a b='1'/ >", "malformed start tag")
        , ("missing root", "<!-- only a comment -->", "missing root element")
        , ("empty name", "<a>< b/></a>", "expected a name")
        , ("malformed name", "<1a/>", "malformed name: 1a")
        , ("two colons", "<a:b:c/>", "malformed name: a:b:c")
        , ("unbound element prefix", "<p:a/>", "unbound namespace prefix: p")
        , ("unbound attribute prefix", "<a p:b='1'/>", "unbound namespace prefix: p")
        , ("duplicate attribute", "<a b='1' b='2'/>", "duplicate attribute: b")
        , ("duplicate attribute after resolving", "<a xmlns:p='u' xmlns:q='u' p:b='1' q:b='2'/>",
           "duplicate attribute: q:b")
        , ("empty prefix binding", "<a xmlns:p=''/>", "illegal namespace declaration: xmlns:p")
        , ("rebinding xml", "<a xmlns:xml='urn:x'/>", "illegal namespace declaration: xmlns:xml")
        , ("binding xmlns", "<a xmlns:xmlns='urn:x'/>", "illegal namespace declaration: xmlns:xmlns")
        , ("xmlns-prefixed element", "<xmlns:a/>", "the xmlns prefix cannot name an element")
        , ("< in an attribute value", "<a b='<'/>", "'<' in an attribute value")
        , ("attributes run together", "<a b='1'c='2'/>", "expected white space before an attribute")
        , ("]]> in text", "<a>]]></a>", "']]>' in text")
        , ("-- in a comment", "<a><!-- a -- b --></a>", "'--' inside a comment")
        , ("declaration inside an element", "<a><!ELEMENT b EMPTY></a>", "markup declaration inside an element")
        , ("late XML declaration", "<!-- c --><?xml version='1.0'?><a/>",
           "XML declaration not at the start of the document")
        , ("bad processing instruction target", "<a><?1p?></a>", "malformed processing instruction target")
        , ("second DOCTYPE", "<!DOCTYPE a><!DOCTYPE a><a/>", "second DOCTYPE")
        , ("unterminated DOCTYPE", "<!DOCTYPE a [<!ELEMENT a EMPTY>", "unterminated markup declaration")
        , ("unterminated DOCTYPE literal", "<!DOCTYPE a SYSTEM \"x><a/>", "unterminated literal in DOCTYPE")
        , ("forbidden character", "<a>\011</a>", "input contains a character XML forbids") ]
      val () = List.app (fn (name, src, msg) => raisesXmlMsg name (msg, fn () => X.parse src)) cases
    in
      ()
    end
end
