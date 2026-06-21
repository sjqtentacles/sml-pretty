structure Tests =
struct

  open Pretty
  infixr 6 <>
  infixr 6 <+>
  infixr 6 </>

  (* Join physical lines into one expected string (newline-separated). *)
  fun lines xs = String.concatWith "\n" xs

  (* ---- small builders reused across cases ---- *)

  fun commaSep [] = empty
    | commaSep [d] = d
    | commaSep (d :: ds) = d <> text "," <> line <> commaSep ds

  fun field (k, v) = text k <+> text "=" <+> text v

  (* A record/struct that breaks across lines when narrow. *)
  val record =
    group (text "{" <>
           nest 2 (line <>
                   field ("a", "1") <> text "," <> line <>
                   field ("b", "2") <> text "," <> line <>
                   field ("c", "3")) <>
           line <> text "}")

  (* A flat list literal: softline keeps no inner padding when flattened. *)
  val listDoc =
    group (text "[" <>
           nest 2 (softline <>
                   commaSep [text "100", text "200", text "300",
                             text "400", text "500"]) <>
           softline <> text "]")

  (* A reusable inner list, grouped so it can flatten independently. *)
  fun intList xs =
    group (text "[" <>
           nest 2 (softline <> commaSep (map text xs)) <>
           softline <> text "]")

  (* Deeply nested expression: list of lists; nested groups fit independently. *)
  val nested =
    group (text "[" <>
           nest 2 (softline <>
                   intList ["111", "222", "333", "444"] <> text "," <> line <>
                   intList ["555", "666", "777", "888"] <> text "," <> line <>
                   intList ["123", "456", "789", "100"]) <>
           softline <> text "]")

  fun runAll () =
    let
      (* ---- Record / struct golden layouts ---- *)
      val () = Harness.section "Record golden layouts"
      val () = Harness.checkString "record @ 80 (flat)"
                 ("{ a = 1, b = 2, c = 3 }", pretty 80 record)
      val () = Harness.checkString "record @ 40 (flat)"
                 ("{ a = 1, b = 2, c = 3 }", pretty 40 record)
      val () = Harness.checkString "record @ 20 (broken)"
                 (lines ["{", "  a = 1,", "  b = 2,", "  c = 3", "}"],
                  pretty 20 record)

      (* ---- List literal golden layouts ---- *)
      val () = Harness.section "List golden layouts"
      val () = Harness.checkString "list @ 80 (flat)"
                 ("[100, 200, 300, 400, 500]", pretty 80 listDoc)
      val () = Harness.checkString "list @ 40 (flat)"
                 ("[100, 200, 300, 400, 500]", pretty 40 listDoc)
      val () = Harness.checkString "list @ 20 (broken)"
                 (lines ["[", "  100,", "  200,", "  300,", "  400,",
                         "  500", "]"],
                  pretty 20 listDoc)

      (* ---- Deeply nested golden layouts ---- *)
      val () = Harness.section "Nested golden layouts"
      val () = Harness.checkString "nested @ 80 (fully flat)"
                 ("[[111, 222, 333, 444], [555, 666, 777, 888], " ^
                  "[123, 456, 789, 100]]",
                  pretty 80 nested)
      val () = Harness.checkString "nested @ 40 (outer breaks, inner flat)"
                 (lines ["[",
                         "  [111, 222, 333, 444],",
                         "  [555, 666, 777, 888],",
                         "  [123, 456, 789, 100]",
                         "]"],
                  pretty 40 nested)
      val () = Harness.checkString "nested @ 20 (all broken)"
                 (lines ["[",
                         "  [",
                         "    111,",
                         "    222,",
                         "    333,",
                         "    444",
                         "  ],",
                         "  [",
                         "    555,",
                         "    666,",
                         "    777,",
                         "    888",
                         "  ],",
                         "  [",
                         "    123,",
                         "    456,",
                         "    789,",
                         "    100",
                         "  ]",
                         "]"],
                  pretty 20 nested)

      (* ---- group flattening ---- *)
      val () = Harness.section "group flattening"
      val fitDoc =
        group (text "hello" <> line <> text "world" <> line <> text "again")
      val () = Harness.checkString "fits @ 80 -> flat"
                 ("hello world again", pretty 80 fitDoc)
      val () = Harness.checkString "too wide @ 10 -> broken"
                 (lines ["hello", "world", "again"], pretty 10 fitDoc)

      (* ---- nest indentation after line ---- *)
      val () = Harness.section "nest after line"
      val nestDoc =
        text "let" <> nest 4 (line <> text "x = 1" <> line <> text "y = 2")
      val () = Harness.checkString "ungrouped line always breaks; nest indents"
                 (lines ["let", "    x = 1", "    y = 2"], pretty 80 nestDoc)
      val gnestDoc = group (text "let" <> nest 4 (line <> text "x = 1"))
      val () = Harness.checkString "grouped nest flat @ 80"
                 ("let x = 1", pretty 80 gnestDoc)
      val () = Harness.checkString "grouped nest broken @ 5 indents by 4"
                 (lines ["let", "    x = 1"], pretty 5 gnestDoc)

      (* ---- softline / </> ---- *)
      val () = Harness.section "softline"
      val softDoc = group (text "a" </> text "b" </> text "c")
      val () = Harness.checkString "softline flat -> no separators"
                 ("abc", pretty 80 softDoc)
      val () = Harness.checkString "softline broken -> newlines"
                 (lines ["a", "b", "c"], pretty 1 softDoc)

      (* ---- hardline always breaks, even inside a fitting group ---- *)
      val () = Harness.section "hardline"
      val hardDoc = group (text "a" <> hardline <> text "b")
      val () = Harness.checkString "hardline breaks even when it would fit"
                 (lines ["a", "b"], pretty 80 hardDoc)

      (* ---- hsep / vsep ---- *)
      val () = Harness.section "hsep / vsep"
      val () = Harness.checkString "hsep joins with spaces"
                 ("a b c", pretty 80 (hsep [text "a", text "b", text "c"]))
      val () = Harness.checkString "vsep ungrouped breaks"
                 (lines ["a", "b", "c"],
                  pretty 80 (vsep [text "a", text "b", text "c"]))
      val () = Harness.checkString "grouped vsep flattens to spaces"
                 ("a b c",
                  pretty 80 (group (vsep [text "a", text "b", text "c"])))

      (* ---- identity / associativity ---- *)
      val () = Harness.section "identity / associativity"
      val d = text "abc"
      val () = Harness.checkString "empty <> d == d"
                 (pretty 80 d, pretty 80 (empty <> d))
      val () = Harness.checkString "d <> empty == d"
                 (pretty 80 d, pretty 80 (d <> empty))
      val a = text "a" and b = text "b" and c = text "c"
      val () = Harness.checkString "associativity of <>"
                 (pretty 80 ((a <> b) <> c), pretty 80 (a <> (b <> c)))

      (* ---- empty / text basics ---- *)
      val () = Harness.section "basics"
      val () = Harness.checkString "empty renders to nothing"
                 ("", pretty 80 empty)
      val () = Harness.checkString "text renders verbatim"
                 ("hello", pretty 80 (text "hello"))
    in
      ()
    end

  fun run () = (Harness.reset (); runAll (); Harness.run ())
end
