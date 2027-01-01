(* entry.sml -- runs every suite and exits with a status code. *)

fun runAllSuites () =
  ( Harness.reset ()
  ; RoundTripTests.run ()
  ; EscapingTests.run ()
  ; NamespaceTests.run ()
  ; CDataCommentTests.run ()
  ; FindAllTests.run ()
  ; ApiTests.run ()
  ; NsAttrTests.run ()
  ; ErrorTests.run ()
  ; DocumentTests.run ()
  ; ConformanceTests.run ()
  ; ReviewTests.run ()
  ; Harness.run () )

fun main () =
  OS.Process.exit
    (if runAllSuites () then OS.Process.success else OS.Process.failure)
