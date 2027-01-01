(* support.sml -- shared helpers for the XML test suites. *)

structure Support =
struct
  structure X = Xml

  (* A debug rendering of the DOM, used only for failure messages. *)
  fun show node =
    case node of
        X.Text s => "Text " ^ quote s
      | X.Comment s => "Comment " ^ quote s
      | X.CData s => "CData " ^ quote s
      | X.Element { name, ns, attrs, children } =>
          "Element{name=" ^ quote name
          ^ ", ns=" ^ (case ns of NONE => "-" | SOME u => quote u)
          ^ ", attrs=[" ^ String.concatWith ", "
              (List.map (fn (k, v) => k ^ "=" ^ quote v) attrs) ^ "]"
          ^ ", children=[" ^ String.concatWith ", " (List.map show children) ^ "]}"

  and quote s = "\"" ^ s ^ "\""

  (* Compare two DOM nodes for structural equality (the datatype admits
     equality), printing both sides on failure. *)
  fun checkNode name (expected, actual) =
    if expected = actual then Harness.check name true
    else
      ( Harness.check name false
      ; print ("       expected: " ^ show expected ^ "\n")
      ; print ("       actual:   " ^ show actual ^ "\n") )

  (* parse |> render |> parse should be a fixed point on the DOM. *)
  fun roundTrip name src =
    let
      val dom1 = X.parse src
      val dom2 = X.parse (X.render dom1)
    in
      checkNode name (dom1, dom2)
    end
end

(* Helpers for the suites added with the navigation, namespace, position and
   document APIs. *)
structure Support2 =
struct
  structure X = Xml

  (* Passes only if the thunk raises `Xml`: `Harness.checkRaises` accepts any
     exception, which would hide an `Overflow` or `Subscript` escaping. *)
  fun raisesXml name thunk =
    let
      val outcome = (ignore (thunk ()); "returned") handle X.Xml _ => "Xml" | _ => "other exception"
    in
      if outcome = "Xml" then Harness.check name true
      else (Harness.check name false; print ("       " ^ outcome ^ "\n"))
    end

  (* Passes only if the thunk raises `Xml` with exactly this message. *)
  fun raisesXmlMsg name (msg, thunk) =
    Harness.checkString name
      (msg, (ignore (thunk ()); "<returned>") handle X.Xml m => m | _ => "<other exception>")

  (* Never raises: did `parse` accept the input, and if not was it with `Xml`? *)
  fun outcome src =
    (ignore (X.parse src); "ok") handle X.Xml _ => "Xml" | _ => "other"

  fun optToString NONE = "NONE"
    | optToString (SOME s) = "SOME \"" ^ s ^ "\""

  fun checkOpt name (expected : string option, actual) =
    Harness.checkString name (optToString expected, optToString actual)

  (* A small deterministic generator (Numerical Recipes' 32-bit linear
     congruential constants), so both compilers draw the same sequence. *)
  type rng = Word32.word ref
  fun rng seed : rng = ref (Word32.fromInt seed)
  fun next (r : rng) bound =
    ( r := Word32.+ (Word32.* (!r, 0w1664525), 0w1013904223)
    ; Word32.toInt (Word32.mod (Word32.>> (!r, 0w8), Word32.fromInt bound)) )
  fun pick r xs = List.nth (xs, next r (List.length xs))
end
