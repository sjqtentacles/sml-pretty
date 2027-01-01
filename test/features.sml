(* features.sml

   Tests for everything added after the first release: boundary cases of the
   original combinators, streaming output, column-aware layout, `flatAlt`,
   the list and enclosure helpers, render options, a differential test
   against a direct implementation of Wadler's definition on generated
   documents (every combinator; plain, ribbon and smart mode), and
   regression tests for the defects found in review.

   Expected strings marked "wl-pprint docs" are the example outputs printed
   in the documentation of Text.PrettyPrint.Leijen; the one marked
   "prettyprinter docs" is the `layoutSmart` example from the documentation
   of Haskell's prettyprinter. *)

structure FeatureTests =
struct

  open Pretty
  infixr 6 <>
  infixr 6 <+>
  infixr 6 </>

  fun lines xs = String.concatWith "\n" xs
  val t = text

  fun count c s =
    CharVector.foldl (fn (x, n) => if x = c then n + 1 else n) 0 s

  fun upto (a, b) = if a > b then [] else a :: upto (a + 1, b)

  (* ------------------------------------------------------------------ *)
  (* A document AST for the generated tests, with a translation to       *)
  (* `Pretty.doc` and an independent reference renderer.                 *)
  (* ------------------------------------------------------------------ *)

  datatype r =
      RNil
    | RText of string
    | RLine
    | RSoft
    | RHard
    | RCat of r * r
    | RNest of int * r
    | RGroup of r
    | RAlt of r * r               (* flatAlt (broken, flat) *)
    | RAlign of r
    | RHang of int * r
    | RIndent of int * r
    | RFill of int * r
    | RFillBreak of int * r
    | RWidth of r * int           (* width d f, f being function number n *)
    | RColumn of int              (* column f *)
    | RNesting of int             (* nesting f *)
    | RSep of r list
    | RCats of r list             (* cat *)
    | RFillSep of r list
    | RFillCat of r list
    | RList of r list             (* list *)

  fun pad n = CharVector.tabulate (Int.max (n, 0), fn _ => #" ")

  (* The functions handed to `width`, `column` and `nesting`, by number.
     1 is not monotone in its argument and 2 to 4 change shape with it. *)
  val fnKinds = 5
  fun fnDoc (kind, v) =
    case kind of
        0 => RText (Int.toString v)
      | 1 => if v mod 2 = 0 then RText "ee" else RNil
      | 2 => if v > 3 then RSoft else RText ".."
      | 3 => if v > 2 then RGroup (RCat (RLine, RText "w")) else RText (pad (3 - v))
      | _ => RAlt (RText "bbb", RText (if v > 4 then "" else "f"))

  fun toDoc RNil = empty
    | toDoc (RText s) = text s
    | toDoc RLine = line
    | toDoc RSoft = softline
    | toDoc RHard = hardline
    | toDoc (RCat (a, b)) = toDoc a <> toDoc b
    | toDoc (RNest (n, a)) = nest n (toDoc a)
    | toDoc (RGroup a) = group (toDoc a)
    | toDoc (RAlt (b, f)) = flatAlt (toDoc b, toDoc f)
    | toDoc (RAlign a) = align (toDoc a)
    | toDoc (RHang (n, a)) = hang n (toDoc a)
    | toDoc (RIndent (n, a)) = indent n (toDoc a)
    | toDoc (RFill (n, a)) = fill n (toDoc a)
    | toDoc (RFillBreak (n, a)) = fillBreak n (toDoc a)
    | toDoc (RWidth (a, kind)) = width (toDoc a) (fn v => toDoc (fnDoc (kind, v)))
    | toDoc (RColumn kind) = column (fn v => toDoc (fnDoc (kind, v)))
    | toDoc (RNesting kind) = nesting (fn v => toDoc (fnDoc (kind, v)))
    | toDoc (RSep ds) = sep (map toDoc ds)
    | toDoc (RCats ds) = cat (map toDoc ds)
    | toDoc (RFillSep ds) = fillSep (map toDoc ds)
    | toDoc (RFillCat ds) = fillCat (map toDoc ds)
    | toDoc (RList ds) = list (map toDoc ds)

  fun show d =
    let
      fun many (name, ds) = name ^ "[" ^ String.concatWith "," (map show ds) ^ "]"
      fun num (name, n, a) = name ^ Int.toString n ^ "(" ^ show a ^ ")"
    in
      case d of
          RNil => "Nil"
        | RText s => "T\"" ^ s ^ "\""
        | RLine => "L"
        | RSoft => "S"
        | RHard => "H"
        | RCat (a, b) => "(" ^ show a ^ " " ^ show b ^ ")"
        | RNest (n, a) => num ("N", n, a)
        | RGroup a => "G(" ^ show a ^ ")"
        | RAlt (b, f) => "A(" ^ show b ^ "|" ^ show f ^ ")"
        | RAlign a => "Al(" ^ show a ^ ")"
        | RHang (n, a) => num ("Hang", n, a)
        | RIndent (n, a) => num ("Ind", n, a)
        | RFill (n, a) => num ("Fill", n, a)
        | RFillBreak (n, a) => num ("FillBr", n, a)
        | RWidth (a, kind) => num ("Width", kind, a)
        | RColumn kind => "Col" ^ Int.toString kind
        | RNesting kind => "Nesting" ^ Int.toString kind
        | RSep ds => many ("Sep", ds)
        | RCats ds => many ("Cat", ds)
        | RFillSep ds => many ("FillSep", ds)
        | RFillCat ds => many ("FillCat", ds)
        | RList ds => many ("List", ds)
    end

  (* The direct sub-documents of a node. *)
  fun kids d =
    case d of
        RCat (a, b) => [a, b]
      | RNest (_, a) => [a]
      | RGroup a => [a]
      | RAlt (b, f) => [b, f]
      | RAlign a => [a]
      | RHang (_, a) => [a]
      | RIndent (_, a) => [a]
      | RFill (_, a) => [a]
      | RFillBreak (_, a) => [a]
      | RWidth (a, _) => [a]
      | RSep ds => ds
      | RCats ds => ds
      | RFillSep ds => ds
      | RFillCat ds => ds
      | RList ds => ds
      | _ => []

  (* Does some node of `d` satisfy `p`? *)
  fun anyNode p d = p d orelse List.exists (anyNode p) (kids d)

  val hasHard = anyNode (fn RHard => true | _ => false)

  fun stripNest (RCat (a, b)) = RCat (stripNest a, stripNest b)
    | stripNest (RNest (_, a)) = stripNest a
    | stripNest (RGroup a) = RGroup (stripNest a)
    | stripNest (RAlign a) = stripNest a
    | stripNest x = x

  (* Length of a string up to its first newline. *)
  fun firstLine s =
    let
      val n = size s
      fun go i = if i >= n orelse String.sub (s, i) = #"\n" then i else go (i + 1)
    in
      go 0
    end

  (* The reference renderer: Wadler's definition ("A prettier printer",
     section 2) written directly, sharing nothing with the library. It does
     not search or short-cut: to decide a group it builds the whole layout
     of "the group flat, then the best layout of everything after it" as a
     list of tokens and looks at its lines. Exponential, so only for small
     documents.

       plain rule   the group is flat iff that layout exists (a hardline
                    cannot be flat) and its first line, which starts at the
                    current column, ends within the limit of the line;
       smart rule   (`withSmart`) as the plain rule, and in addition every
                    following line of that layout, which is always built by
                    the plain rule, stays within its limit, up to the first
                    line whose indentation is at most that of the
                    current line;
       limit        of a line indented by n: the page width, and n + ribbon
                    if there is a ribbon.

     The column-aware combinators are interpreted from their definitions in
     the wl-pprint documentation: `align` sets the indentation to the
     current column, `hang j` to that plus j, `indent j` writes j spaces
     and hangs by j, `fill`/`fillBreak`/`width` look at how many columns
     their argument took (`After`), and the list combinators are spelled
     out with `group`. `n` is the indentation of the current line, `k` the
     current column, `i` the indentation a break inside the item leads to. *)
  exception Forced                 (* a hardline in a flat layout *)
  datatype tok = TS of string | TN of int      (* text; newline + indent *)
  datatype ritem =
      I of int * bool * r                      (* indentation, flat?, doc *)
    | After of int * int * bool * (int -> r)   (* start column, then as I *)

  fun joinR _ [] = RNil
    | joinR _ [d] = d
    | joinR s (d :: ds) = RCat (d, RCat (s, joinR s ds))

  fun layout (w, ribbon, smart) doc =
    let
      fun limit n =
        case ribbon of
            NONE => w
          | SOME rb => Int.min (w, n + Int.max (rb, 0))
      (* Column at which the first line of `ts` ends, starting at `k`. *)
      fun lineEnd (k, []) = k
        | lineEnd (k, TN _ :: _) = k
        | lineEnd (k, TS s :: ts) = lineEnd (k + size s, ts)
      fun dropLine [] = []
        | dropLine (ts as TN _ :: _) = ts
        | dropLine (_ :: ts) = dropLine ts
      fun laterLinesFit (m, ts) =
        case dropLine ts of
            TN i :: rest =>
              i <= m
              orelse (let val c = Int.max (i, 0)
                      in lineEnd (c, rest) <= limit c
                         andalso laterLinesFit (m, rest)
                      end)
          | _ => true

      fun be (_, _, _, []) = []
        | be (sm, n, k, After (k0, i, flat, f) :: rest) =
            be (sm, n, k, I (i, flat, f (k - k0)) :: rest)
        | be (sm, n, k, I (i, flat, d) :: rest) =
            let
              fun as' x = be (sm, n, k, I (i, flat, x) :: rest)
              fun measured (a, f) =
                be (sm, n, k, I (i, flat, a) :: After (k, i, flat, f) :: rest)
            in
              case d of
                  RNil => be (sm, n, k, rest)
                | RText s => TS s :: be (sm, n, k + size s, rest)
                | RLine =>
                    if flat then TS " " :: be (sm, n, k + 1, rest)
                    else nl (sm, i, rest)
                | RSoft => if flat then be (sm, n, k, rest) else nl (sm, i, rest)
                | RHard => if flat then raise Forced else nl (sm, i, rest)
                | RCat (a, b) =>
                    be (sm, n, k, I (i, flat, a) :: I (i, flat, b) :: rest)
                | RNest (j, a) => be (sm, n, k, I (i + j, flat, a) :: rest)
                | RAlt (b, f) => as' (if flat then f else b)
                | RAlign a => be (sm, n, k, I (k, flat, a) :: rest)
                | RHang (j, a) => be (sm, n, k, I (k + j, flat, a) :: rest)
                | RIndent (j, a) =>
                    TS (pad j)
                    :: be (sm, n, k + Int.max (j, 0), I (k + j, flat, a) :: rest)
                | RFill (j, a) =>
                    measured (a, fn v => if v >= j then RNil else RText (pad (j - v)))
                | RFillBreak (j, a) =>
                    measured (a, fn v => if v > j then RNest (j, RSoft)
                                         else RText (pad (j - v)))
                | RWidth (a, kind) => measured (a, fn v => fnDoc (kind, v))
                | RColumn kind => as' (fnDoc (kind, k))
                | RNesting kind => as' (fnDoc (kind, i))
                | RSep ds => as' (RGroup (joinR RLine ds))
                | RCats ds => as' (RGroup (joinR RSoft ds))
                | RFillSep ds => as' (joinR (RGroup RLine) ds)
                | RFillCat ds => as' (joinR (RGroup RSoft) ds)
                | RList [] => as' (RText "[]")
                | RList [a] => as' (RCat (RText "[", RCat (a, RText "]")))
                | RList (a :: more) =>
                    as' (RAlign (RCat (RCats (RCat (RText "[", a)
                                              :: map (fn x => RCat (RText ",", x)) more),
                                       RText "]")))
                | RGroup a =>
                    if flat then as' a
                    else
                      let
                        val flatItems = I (i, true, a) :: rest
                        val plainFlat =
                          SOME (be (false, n, k, flatItems)) handle Forced => NONE
                        val ok =
                          case plainFlat of
                              NONE => false
                            | SOME ts =>
                                lineEnd (k, ts) <= limit n
                                andalso (not sm
                                         orelse laterLinesFit (n, ts))
                      in
                        if not ok then be (sm, n, k, I (i, false, a) :: rest)
                        else if sm then be (true, n, k, flatItems)
                        else valOf plainFlat
                      end
            end
      and nl (sm, i, rest) =
        let val c = Int.max (i, 0) in TN i :: be (sm, c, c, rest) end
    in
      be (smart, 0, 0, [I (0, false, doc)])
    end

  fun referenceWith cfg doc =
    String.concat (map (fn TS s => s | TN i => "\n" ^ pad i) (layout cfg doc))

  fun reference w doc = referenceWith (w, NONE, false) doc

  (* ---- generator: a 32-bit linear congruential generator (the constants
     are the ones given in Numerical Recipes, 2nd ed., section 7.1) ---- *)

  val seed = ref (0w12345 : Word32.word)
  fun rnd n =
    ( seed := Word32.+ (Word32.* (!seed, 0w1664525), 0w1013904223)
    ; Word32.toInt (Word32.>> (!seed, 0w16)) mod n )

  val atoms = Vector.fromList ["", "a", "bb", "ccc", "dddd", "x", "yz"]
  fun atom () = Vector.sub (atoms, rnd (Vector.length atoms))

  (* Level 0 uses the original combinators only. Level 1 adds `flatAlt` of
     two texts (either may be the wider one) and `align`. Level 2 adds
     `flatAlt` of arbitrary documents, `hang`, `indent`, `fill`,
     `fillBreak`, `width`, `column`, `nesting` and the list combinators. *)
  fun gen (level, depth) =
    let
      val sub = fn () => gen (level, depth - 1)
      fun subs () = List.tabulate (rnd 4, fn _ => gen (level, depth - 2))
      val leafOnly = depth <= 0
      val pick =
        if leafOnly then rnd (if level = 2 then 8 else 6)
        else rnd (case level of 0 => 12 | 1 => 14 | _ => 34)
      (* a group without a break of its own whose two forms differ in width *)
      fun shortAlt () =
        RGroup (RCat (RText (atom ()),
                      if rnd 2 = 0 then RAlt (RText "BBBBBB", RNil)
                      else RAlt (RNil, RText (atom ()))))
      (* a choice, then something whose shape depends on the column it
         starts at, then more text on the same line *)
      fun afterChoice () =
        let
          val first = case rnd 3 of 0 => RGroup RSoft | 1 => RGroup RLine | _ => shortAlt ()
          val j = rnd 8
          val a = shortAlt ()
          val second = if rnd 3 = 0 then RWidth (a, rnd fnKinds) else RFillBreak (j, a)
        in
          RCat (first, RCat (second, sub ()))
        end
    in
      if leafOnly andalso pick >= 6
      then (if pick = 6 then RColumn (rnd fnKinds) else shortAlt ())
      else
      case pick of
          0 => RText (atom ())
        | 1 => RText (atom ())
        | 2 => RLine
        | 3 => RSoft
        | 4 => if rnd 3 = 0 then RHard else RLine
        | 5 => if level > 0
               then (let val b = atom () in RAlt (RText b, RText (atom ())) end)
               else RNil
        | 6 => let val a = sub () in RCat (a, sub ()) end
        | 7 => let val a = sub () in RCat (a, sub ()) end
        | 8 => let val a = sub () in RCat (a, sub ()) end
        | 9 => let val j = rnd 7 - 2 in RNest (j, sub ()) end
        | 10 => RGroup (sub ())
        | 11 => RGroup (sub ())
        | 12 => RAlign (sub ())
        | 13 => let val a = sub () in RGroup (RCat (a, sub ())) end
        | 14 => let val b = sub () in RAlt (b, sub ()) end
        | 15 => let val b = sub () in RAlt (b, sub ()) end
        | 16 => let val j = rnd 6 - 1 in RHang (j, sub ()) end
        | 17 => let val j = rnd 5 - 1 in RIndent (j, sub ()) end
        | 18 => let val j = rnd 8 in RFill (j, sub ()) end
        | 19 => let val j = rnd 8 in RFillBreak (j, sub ()) end
        | 20 => let val j = rnd 8 in RFillBreak (j, shortAlt ()) end
        | 21 => let val a = sub () in RWidth (a, rnd fnKinds) end
        | 22 => RColumn (rnd fnKinds)
        | 23 => RNesting (rnd fnKinds)
        | 24 => RSep (subs ())
        | 25 => RCats (subs ())
        | 26 => RFillSep (subs ())
        | 27 => RFillCat (subs ())
        | 28 => RList (subs ())
        | 29 => shortAlt ()
        | 30 => afterChoice ()
        | 31 => afterChoice ()
        | 32 => RGroup (RLine)
        | _ => RGroup (RSoft)
    end

  fun genList (level, n) = List.tabulate (n, fn _ => gen (level, 4))

  val widths = upto (~1, 12)

  (* Run `prop` on every (doc, width); report the first counterexample. *)
  fun forAll name docs prop =
    let
      fun tryDoc [] = NONE
        | tryDoc (d :: ds) =
            (case List.find (fn w => not (prop (d, w))) widths of
                 SOME w => SOME (d, w)
               | NONE => tryDoc ds)
    in
      case tryDoc docs of
          NONE => Harness.check name true
        | SOME (d, w) =>
            Harness.checkString name
              ("holds", "fails at width " ^ Int.toString w ^ " for " ^ show d)
    end

  fun collect w d =
    let val acc = ref []
    in prettyTo (fn s => acc := s :: !acc) w d; rev (!acc) end

  (* ------------------------------------------------------------------ *)

  fun boundaries () =
    let
      val () = Harness.section "original combinators: boundaries"
      val a = t "a" and b = t "b"
      val () = Harness.checkString "concat called directly"
                 ("ab", pretty 80 (concat (a, b)))
      val () = Harness.checkString "hsep []" ("", pretty 80 (hsep []))
      val () = Harness.checkString "vsep []" ("", pretty 80 (vsep []))
      val () = Harness.checkString "hsep singleton" ("a", pretty 80 (hsep [a]))
      val () = Harness.checkString "vsep singleton" ("a", pretty 80 (vsep [a]))
      val rec3 =
        group (t "{" <> nest 2 (line <> t "a = 1" <> t "," <> line <> t "b = 2")
               <> line <> t "}")
      val broken = lines ["{", "  a = 1,", "  b = 2", "}"]
      val () = Harness.checkString "width 0 breaks everything"
                 (broken, pretty 0 rec3)
      val () = Harness.checkString "negative width breaks everything"
                 (broken, pretty ~5 rec3)
      val () = Harness.checkString "width 0 still prints unbreakable text"
                 ("abc", pretty 0 (t "abc"))
      val g = group (t "abc" <> line <> t "def")
      val () = Harness.checkString "flat layout of exactly w columns stays flat"
                 ("abc def", pretty 7 g)
      val () = Harness.checkString "one column less breaks"
                 (lines ["abc", "def"], pretty 6 g)
      val tail = group (a <> line <> b) <> t "cccc"
      val () = Harness.checkString "text after a group counts against its fit"
                 (lines ["a", "bcccc"], pretty 5 tail)
      val () = Harness.checkString "and fits when the page is wide enough"
                 ("a bcccc", pretty 7 tail)
      val () = Harness.checkString "nested nest amounts add up"
                 ("\n     x", pretty 80 (nest 2 (nest 3 (hardline <> t "x"))))
      val () = Harness.checkString "a nest of 0 or cancelling nests do nothing"
                 ("\nx", pretty 80 (nest 4 (nest ~4 (nest 0 (hardline <> t "x")))))
      val () = Harness.checkString "hardline in an inner group breaks every enclosing group"
                 (lines ["a", "b", "c", "d"],
                  pretty 80
                    (group (a <> line <>
                            group (b <> line <>
                                   group (t "c" <> hardline <> t "d")))))
      val () = Harness.checkString "empty <+> d has a leading space"
                 (" d", pretty 80 (empty <+> t "d"))
      val () = Harness.checkString "d <+> empty has a trailing space"
                 ("d ", pretty 80 (t "d" <+> empty))
      val () = Harness.checkString "text keeps an embedded newline as is"
                 ("a\nb", pretty 80 (t "a\nb"))

      (* laws on documents that do break *)
      val d1 = group (t "aaa" <> line <> t "bbb")
      val d2 = nest 2 (line <> t "cc")
      val d3 = group (t "dd" </> t "ee")
      val left = (d1 <> d2) <> d3
      val right = d1 <> (d2 <> d3)
      val () = Harness.checkString "golden @ 12"
                 (lines ["aaa bbb", "  ccddee"], pretty 12 left)
      val () = Harness.checkString "golden @ 3"
                 (lines ["aaa", "bbb", "  ccdd", "ee"], pretty 3 left)
      val () = Harness.check "<> is associative at widths 0-12"
                 (List.all (fn w => pretty w left = pretty w right) (upto (0, 12)))
      val () = Harness.check "empty is a left and right identity at widths 0-12"
                 (List.all (fn w => pretty w (empty <> left) = pretty w left
                                    andalso pretty w (left <> empty) = pretty w left)
                           (upto (0, 12)))
    in
      ()
    end

  fun streaming () =
    let
      val () = Harness.section "prettyTo and large documents"
      val g = group (t "{" <> nest 2 (line <> t "a" <> t "," <> line <> t "b")
                     <> line <> t "}")
      val () = Harness.checkStringList "fragments arrive in order (flat)"
                 (["{", " ", "a", ",", " ", "b", " ", "}"], collect 80 g)
      val () = Harness.checkStringList "fragments arrive in order (broken)"
                 (["{", "\n  ", "a", ",", "\n  ", "b", "\n", "}"], collect 3 g)
      val () = Harness.checkString "concatenated fragments equal pretty"
                 (pretty 3 g, String.concat (collect 3 g))
      val () = Harness.checkInt "empty document emits nothing"
                 (0, length (collect 80 (empty <> empty)))
      val () =
        let
          val n = ref 0
          val cfg = withRibbon 4 (config 80)
          val () = prettyToWith cfg (fn s => n := !n + size s) g
        in
          Harness.checkInt "prettyToWith emits the same bytes as prettyWith"
            (size (prettyWith cfg g), !n)
        end
      exception Stop
      val () =
        let
          val seen = ref 0
          val r = (prettyTo (fn _ => (seen := !seen + 1;
                                      if !seen = 3 then raise Stop else ()))
                            80 g; "finished")
                  handle Stop => "stopped"
        in
          Harness.checkString "an exception from emit propagates" ("stopped", r)
        end

      (* 200,000 fragments: neither the builder nor the renderer may need
         stack proportional to the output. *)
      val many = List.tabulate (200000, fn _ => t "ab")
      val flatOut = pretty 80 (hsep many)
      val () = Harness.checkInt "200,000 texts joined by hsep"
                 (599999, size flatOut)
      val brokenOut = pretty 80 (group (vsep many))
      val () = Harness.checkInt "200,000 texts in a group that cannot fit: size"
                 (599999, size brokenOut)
      val () = Harness.checkInt "200,000 texts in a group that cannot fit: breaks"
                 (199999, count #"\n" brokenOut)
      val filled = pretty 80 (fillSep many)
      val () = Harness.checkInt "200,000 words filled: size" (599999, size filled)
      val () = Harness.checkInt "200,000 words filled: 27 words per line"
                 (7407, count #"\n" filled)
      val frags = ref 0
      val () = prettyTo (fn _ => frags := !frags + 1) 80 (group (vsep many))
      val () = Harness.checkInt "prettyTo hands over 399,999 fragments"
                 (399999, !frags)

      (* 5,000 groups nested on one flat line; the inner ones are not
         re-checked once the outer one is flat. *)
      fun deep (0, acc) = acc
        | deep (n, acc) = deep (n - 1, group (t "a" <> line <> acc))
      val d5000 = deep (5000, t "x")
      val out = pretty 1000000 d5000
      val () = Harness.checkInt "5,000 nested groups, flat: size" (10001, size out)
      val () = Harness.checkInt "5,000 nested groups, flat: no breaks"
                 (0, count #"\n" out)
      val narrow = pretty 10 d5000
      val () = Harness.checkInt "5,000 nested groups @ 10: breaks"
                 (4996, count #"\n" narrow)
      val () = Harness.check "5,000 nested groups @ 10: innermost four stay flat"
                 (String.isSuffix "\na\na a a a x" narrow)
      val d60000 = deep (60000, t "x")
      val () = Harness.checkInt "60,000 nested groups, flat: size"
                 (120001, size (pretty 1000000 d60000))
      fun deepNest (0, acc) = acc
        | deepNest (n, acc) = deepNest (n - 1, nest 1 acc)
      val () = Harness.checkInt "20,000 nested nests add up"
                 (20002, size (pretty 80 (deepNest (20000, hardline <> t "x"))))
    in
      ()
    end

  fun columns () =
    let
      val () = Harness.section "column / nesting"
      val () = Harness.checkString "column sees the current column"
                 ("ab2", pretty 80 (t "ab" <> column int))
      val () = Harness.checkString "column at the start is 0"
                 ("0", pretty 80 (column int))
      val () = Harness.checkString "column after an indented break"
                 ("\n  2", pretty 80 (nest 2 (hardline <> column int)))
      val () = Harness.checkString "column counts flattened lines"
                 ("a b3", pretty 80 (group (t "a" <> line <> t "b" <> column int)))
      val () = Harness.checkString "nesting sees the indentation level"
                 ("5", pretty 80 (nest 2 (nest 3 (nesting int))))
      val () = Harness.checkString "nesting is 0 at top level"
                 ("0", pretty 80 (nesting int))
      val () = Harness.checkString "nesting may be negative"
                 ("~3", pretty 80 (nest ~3 (nesting int)))
      val byCol =
        group (t "aaa" <> column (fn k => if k = 3 then line <> t "b" else hardline))
      val () = Harness.checkString "the fit check passes the column on"
                 ("aaa b", pretty 80 byCol)
      val () = Harness.checkString "a column document is laid out in the group's mode"
                 (lines ["aaa", "b"], pretty 4 byCol)
      val () = Harness.checkString "width of a text"
                 ("abc3", pretty 80 (width (t "abc") int))
      val () = Harness.checkString "width of a flattened group"
                 ("a b|3", pretty 80 (width (group (t "a" <> line <> t "b"))
                                       (fn w => t "|" <> int w)))
      val () = Harness.checkString "width is negative when the document ends further left"
                 ("xxxx\na~3", pretty 80 (t "xxxx" <> width (hardline <> t "a") int))

      val () = Harness.section "align / hang / indent"
      val () = Harness.checkString "align (wl-pprint docs)"
                 (lines ["hi nice", "   world"],
                  pretty 80 (t "hi" <+> align (vsep [t "nice", t "world"])))
      val args = [t "alpha", t "beta", t "gamma"]
      val call = t "call(" <> align (sep (punctuate comma args)) <> t ")"
      val () = Harness.checkString "aligned arguments @ 80"
                 ("call(alpha, beta, gamma)", pretty 80 call)
      val () = Harness.checkString "aligned arguments @ 24 (exact fit)"
                 ("call(alpha, beta, gamma)", pretty 24 call)
      val () = Harness.checkString "aligned arguments @ 23"
                 (lines ["call(alpha,", "     beta,", "     gamma)"], pretty 23 call)
      val () = Harness.checkString "aligned arguments @ 5"
                 (lines ["call(alpha,", "     beta,", "     gamma)"], pretty 5 call)
      val () = Harness.checkString "align inside nest ignores the nest"
                 (lines ["", "    ab c", "       d"],
                  pretty 80 (nest 4 (hardline <> t "ab " <> align (t "c" <> hardline <> t "d"))))
      val () = Harness.checkString "align at column 0 is the identity"
                 (lines ["a", "b"], pretty 80 (align (t "a" <> hardline <> t "b")))
      val hangWords = words "the hang combinator indents these words !"
      val hung = hang 4 (fillSep hangWords)
      val () = Harness.checkString "hang @ 20 (wl-pprint docs)"
                 (lines ["the hang combinator", "    indents these", "    words !"],
                  pretty 20 hung)
      val () = Harness.checkString "hang @ 80"
                 ("the hang combinator indents these words !", pretty 80 hung)
      val () = Harness.checkString "hang @ 12"
                 (lines ["the hang", "    combinator", "    indents", "    these",
                         "    words !"],
                  pretty 12 hung)
      val () = Harness.checkString "hang is relative to the start column"
                 (lines ["> the hang combinator", "      indents these words !"],
                  pretty 27 (t "> " <> hung))
      val indented = indent 4 (fillSep (words "the indent combinator indents these words !"))
      val () = Harness.checkString "indent @ 20 (wl-pprint docs)"
                 (lines ["    the indent", "    combinator", "    indents these",
                         "    words !"],
                  pretty 20 indented)
      val () = Harness.checkString "indent @ 80"
                 ("    the indent combinator indents these words !", pretty 80 indented)
      val () = Harness.checkString "indent @ 30"
                 (lines ["    the indent combinator", "    indents these words !"],
                  pretty 30 indented)
      val () = Harness.checkString "indent 0 is align"
                 (lines ["xa", " b"], pretty 80 (t "x" <> indent 0 (t "a" <> hardline <> t "b")))

      val () = Harness.section "fill / fillBreak"
      val types = [("empty", "Doc"), ("nest", "Int -> Doc -> Doc"), ("linebreak", "Doc")]
      fun ptype f (name, tp) = f 6 (t name) <+> t "::" <+> t tp
      val () = Harness.checkString "fill (wl-pprint docs)"
                 (lines ["let empty  :: Doc",
                         "    nest   :: Int -> Doc -> Doc",
                         "    linebreak :: Doc"],
                  pretty 80 (t "let" <+> align (vcat (map (ptype fill) types))))
      val () = Harness.checkString "fillBreak (wl-pprint docs)"
                 (lines ["let empty  :: Doc",
                         "    nest   :: Int -> Doc -> Doc",
                         "    linebreak",
                         "           :: Doc"],
                  pretty 80 (t "let" <+> align (vcat (map (ptype fillBreak) types))))
      val () = Harness.checkString "fill pads to the width"
                 ("ab  |", pretty 80 (fill 4 (t "ab") <> t "|"))
      val () = Harness.checkString "fill leaves an exact-width document alone"
                 ("abcd|", pretty 80 (fill 4 (t "abcd") <> t "|"))
      val () = Harness.checkString "fill leaves a wider document alone"
                 ("abcde|", pretty 80 (fill 4 (t "abcde") <> t "|"))
      val () = Harness.checkString "fill 0 and negative fill add nothing"
                 ("ab|ab|", pretty 80 (fill 0 (t "ab") <> t "|" <> fill ~3 (t "ab") <> t "|"))
      val () = Harness.checkString "fillBreak at exact width does not break"
                 ("abcd|", pretty 80 (fillBreak 4 (t "abcd") <> t "|"))
      val () = Harness.checkString "fillBreak on a wider document breaks to the fill column"
                 (lines ["abcde", "    |"], pretty 80 (fillBreak 4 (t "abcde") <> t "|"))
      val () = Harness.checkString "fillBreak's break disappears in a flat group"
                 ("abcde|", pretty 80 (group (fillBreak 4 (t "abcde") <> t "|")))
      val () = Harness.checkString "fill counts UTF-8 code points"
                 ("\195\169   |", pretty 80 (fill 4 (t "\195\169") <> t "|"))
    in
      ()
    end

  fun alternatives () =
    let
      val () = Harness.section "flatAlt / ifFlat"
      val alt = flatAlt (t "B", t "F")
      val () = Harness.checkString "outside any group the broken form is used"
                 ("B", pretty 80 alt)
      val () = Harness.checkString "in a group that fits the flat form is used"
                 ("F", pretty 80 (group alt))
      val () = Harness.checkString "ifFlat takes the flat form first"
                 ("F", pretty 80 (group (ifFlat (t "F", t "B"))))
      val () = Harness.checkString "ifFlat outside a group"
                 ("B", pretty 80 (ifFlat (t "F", t "B")))
      val () = Harness.checkString "the fit check measures the flat form"
                 ("B", pretty 3 (group (flatAlt (t "B", t "FFFFFF"))))
      val () = Harness.checkString "a wide broken form does not stop flattening"
                 ("F", pretty 3 (group (flatAlt (t "BBBBBB", t "F"))))
      val () = Harness.checkString "a hardline in the flat form forces the broken form"
                 ("B", pretty 80 (group (flatAlt (t "B", hardline))))
      val () = Harness.checkString "an inner group decides for itself"
                 (lines ["a", "F"],
                  pretty 1 (group (t "a" <> line <> group alt)))
      val () = Harness.checkString "a flat outer group flattens inner alternatives"
                 ("a F", pretty 80 (group (t "a" <> line <> alt)))
      val () = Harness.checkString "a broken outer group leaves them broken"
                 (lines ["a", "B"], pretty 2 (group (t "a" <> line <> alt)))
      fun trailing xs =
        group (t "[" <>
               nest 2 (softline <> vsep (punctuate comma xs) <>
                       flatAlt (comma, empty)) <>
               softline <> t "]")
      val xs = [t "alpha", t "beta", t "gamma"]
      val () = Harness.checkString "trailing comma @ 80: none"
                 ("[alpha, beta, gamma]", pretty 80 (trailing xs))
      val () = Harness.checkString "trailing comma @ 20: exact fit, none"
                 ("[alpha, beta, gamma]", pretty 20 (trailing xs))
      val () = Harness.checkString "trailing comma @ 19: present"
                 (lines ["[", "  alpha,", "  beta,", "  gamma,", "]"],
                  pretty 19 (trailing xs))
      fun leading xs =
        group (flatAlt (t "[ ", t "[") <>
               hcat (punctuate (softline <> t ", ") xs) <>
               flatAlt (hardline <> t "]", t "]"))
      val () = Harness.checkString "leading-comma list @ 80"
                 ("[alpha, beta, gamma]", pretty 80 (leading xs))
      val () = Harness.checkString "leading-comma list @ 10"
                 (lines ["[ alpha", ", beta", ", gamma", "]"], pretty 10 (leading xs))
      (* Wadler's rule looks at the best layout of what follows: a later
         group that fits only when flat must not break an earlier one. *)
      val later =
        flatAlt (t "ccc", t "bb") <> group (flatAlt (t "ccc", t "x")) <>
        group (flatAlt (t "dddd", empty))
      val () = Harness.checkString "a later group that fits only flat is taken flat"
                 ("cccx", pretty 4 later)
      val () = Harness.checkString "and broken when even that does not fit"
                 ("ccccccdddd", pretty 3 later)
      val () = Harness.checkString "later group chosen flat, then a break"
                 (lines ["a b", "c"],
                  pretty 3 (group (t "a" <> line <> t "b") <>
                            group (flatAlt (t "zzzz", empty)) <> line <> t "c"))
      val () = Harness.checkString "flatAlt of a line behaves like line"
                 (pretty 3 (group (t "aa" <> line <> t "bb")),
                  pretty 3 (group (t "aa" <> flatAlt (hardline, t " ") <> t "bb")))
    in
      ()
    end

  fun helpers () =
    let
      val () = Harness.section "hcat / vcat / sep / cat"
      val abc = [t "a", t "b", t "c"]
      val () = Harness.checkString "hcat" ("abc", pretty 80 (hcat abc))
      val () = Harness.checkString "hcat []" ("", pretty 80 (hcat []))
      val () = Harness.checkString "hcat singleton" ("a", pretty 80 (hcat [t "a"]))
      val () = Harness.checkString "vcat ungrouped breaks"
                 (lines ["a", "b", "c"], pretty 80 (vcat abc))
      val () = Harness.checkString "vcat grouped flattens to nothing"
                 ("abc", pretty 80 (group (vcat abc)))
      val () = Harness.checkString "vcat []" ("", pretty 80 (vcat []))
      val () = Harness.checkString "sep @ 80" ("a b c", pretty 80 (sep abc))
      val () = Harness.checkString "sep @ 5 (exact fit)" ("a b c", pretty 5 (sep abc))
      val () = Harness.checkString "sep @ 4" (lines ["a", "b", "c"], pretty 4 (sep abc))
      val () = Harness.checkString "sep []" ("", pretty 80 (sep []))
      val () = Harness.checkString "cat @ 80" ("abc", pretty 80 (cat abc))
      val () = Harness.checkString "cat @ 2" (lines ["a", "b", "c"], pretty 2 (cat abc))
      val () = Harness.checkString "cat []" ("", pretty 80 (cat []))

      val () = Harness.section "fillSep / fillCat"
      val six = map t ["aaa", "bbb", "ccc", "ddd", "eee", "fff"]
      val () = Harness.checkString "fillSep @ 80"
                 ("aaa bbb ccc ddd eee fff", pretty 80 (fillSep six))
      val () = Harness.checkString "fillSep @ 11"
                 (lines ["aaa bbb ccc", "ddd eee fff"], pretty 11 (fillSep six))
      val () = Harness.checkString "fillSep @ 10"
                 (lines ["aaa bbb", "ccc ddd", "eee fff"], pretty 10 (fillSep six))
      val () = Harness.checkString "fillSep @ 1"
                 (lines ["aaa", "bbb", "ccc", "ddd", "eee", "fff"], pretty 1 (fillSep six))
      val () = Harness.checkString "fillSep []" ("", pretty 80 (fillSep []))
      val () = Harness.checkString "fillCat @ 80"
                 ("aaabbbcccdddeeefff", pretty 80 (fillCat six))
      val () = Harness.checkString "fillCat @ 6"
                 (lines ["aaabbb", "cccddd", "eeefff"], pretty 6 (fillCat six))
      val () = Harness.checkString "fillCat @ 8"
                 (lines ["aaabbb", "cccddd", "eeefff"], pretty 8 (fillCat six))
      val () = Harness.checkString "fillSep inside nest indents continuation lines"
                 (lines ["aaa bbb", "  ccc ddd", "  eee fff"],
                  pretty 9 (nest 2 (fillSep six)))

      val () = Harness.section "punctuate / enclose"
      val () = Harness.checkString "punctuate adds the separator to all but the last"
                 ("a,b,c", pretty 80 (hcat (punctuate comma abc)))
      val () = Harness.checkInt "punctuate [] is []" (0, length (punctuate comma []))
      val () = Harness.checkString "punctuate singleton is unchanged"
                 ("a", pretty 80 (hcat (punctuate comma [t "a"])))
      val () = Harness.checkInt "punctuate keeps the length" (3, length (punctuate comma abc))
      val x = t "x"
      val () = Harness.checkString "enclose" ("<<x>>", pretty 80 (enclose (t "<<", t ">>") x))
      val () = Harness.checkString "surround" ("[x]", pretty 80 (surround x (lbracket, rbracket)))
      val () = Harness.checkString "parens" ("(x)", pretty 80 (parens x))
      val () = Harness.checkString "brackets" ("[x]", pretty 80 (brackets x))
      val () = Harness.checkString "braces" ("{x}", pretty 80 (braces x))
      val () = Harness.checkString "angles" ("<x>", pretty 80 (angles x))
      val () = Harness.checkString "squotes" ("'x'", pretty 80 (squotes x))
      val () = Harness.checkString "dquotes" ("\"x\"", pretty 80 (dquotes x))
      val () = Harness.checkString "enclosures nest"
                 ("([{x}])", pretty 80 (parens (brackets (braces x))))
      val () = Harness.checkString "the character constants"
                 ("()[]{}<>'\",;:. =\\",
                  pretty 80 (hcat [lparen, rparen, lbracket, rbracket, lbrace, rbrace,
                                   langle, rangle, squote, dquote, comma, semi, colon,
                                   dot, space, equals, backslash]))

      val () = Harness.section "encloseSep / list / tupled / semiBraces"
      val nums = map int [10, 200, 3000]
      val () = Harness.checkString "list @ 80 (wl-pprint docs)"
                 ("list [10,200,3000]", pretty 80 (t "list" <+> list nums))
      val () = Harness.checkString "list @ 10 (wl-pprint docs)"
                 (lines ["list [10", "     ,200", "     ,3000]"],
                  pretty 10 (t "list" <+> list nums))
      val () = Harness.checkString "list @ 18 (exact fit)"
                 ("list [10,200,3000]", pretty 18 (t "list" <+> list nums))
      val () = Harness.checkString "list @ 17"
                 (lines ["list [10", "     ,200", "     ,3000]"],
                  pretty 17 (t "list" <+> list nums))
      val () = Harness.checkString "list []" ("[]", pretty 80 (list []))
      val () = Harness.checkString "list singleton" ("[10]", pretty 80 (list [int 10]))
      val () = Harness.checkString "tupled @ 80" ("(10,200,3000)", pretty 80 (tupled nums))
      val () = Harness.checkString "tupled @ 4"
                 (lines ["(10", ",200", ",3000)"], pretty 4 (tupled nums))
      val () = Harness.checkString "tupled []" ("()", pretty 80 (tupled []))
      val () = Harness.checkString "semiBraces @ 80" ("{10;200;3000}", pretty 80 (semiBraces nums))
      val () = Harness.checkString "semiBraces @ 4"
                 (lines ["{10", ";200", ";3000}"], pretty 4 (semiBraces nums))
      val () = Harness.checkString "encloseSep with multi-character delimiters"
                 (lines ["<| a", " | b", " | c |>"],
                  pretty 5 (encloseSep (t "<| ", t " |>", t " | ") abc))
      val () = Harness.checkString "nested lists break outermost first"
                 (lines ["[[1,2]", ",[3,4]]"],
                  pretty 8 (list [list [int 1, int 2], list [int 3, int 4]]))
      val () = Harness.checkString "nested lists all broken"
                 (lines ["[[1", " ,2]", ",[3", " ,4]]"],
                  pretty 3 (list [list [int 1, int 2], list [int 3, int 4]]))
    in
      ()
    end

  fun naming () =
    let
      val () = Harness.section "wl-pprint name mapping"
      val a = t "a" and b = t "b"
      val () = Harness.checkString "linebreak flattens to nothing"
                 ("ab", pretty 80 (group (a <> linebreak <> b)))
      val () = Harness.checkString "linebreak ungrouped is a newline"
                 (lines ["a", "b"], pretty 80 (a <> linebreak <> b))
      val () = Harness.checkString "linebreak is softline"
                 (debug softline, debug linebreak)
      val () = Harness.checkString "spaceOrLine is a space when the next piece fits"
                 ("a b", pretty 80 (a <> spaceOrLine <> b))
      val () = Harness.checkString "spaceOrLine is a newline when it does not"
                 (lines ["a", "b"], pretty 2 (a <> spaceOrLine <> b))
      val () = Harness.checkString "emptyOrLine is nothing when the next piece fits"
                 ("ab", pretty 80 (a <> emptyOrLine <> b))
      val () = Harness.checkString "emptyOrLine is a newline when it does not"
                 (lines ["a", "b"], pretty 1 (a <> emptyOrLine <> b))
      val () = Harness.checkString "</> joins with this library's softline, not wl-pprint's"
                 (lines ["a", "b"], pretty 80 (a </> b))
      val () = Harness.checkString "spaceOrLine breaks independently of its neighbours"
                 (lines ["aa bb", "cc dd"],
                  pretty 5 (t "aa" <> spaceOrLine <> t "bb" <> spaceOrLine <> t "cc"
                            <> spaceOrLine <> t "dd"))
    in
      ()
    end

  fun values () =
    let
      val () = Harness.section "string / char / int / bool / words / reflow"
      val () = Harness.checkString "string splits at newlines"
                 (lines ["a", "b"], pretty 80 (string "a\nb"))
      val () = Harness.checkString "string lines follow the indentation"
                 (lines ["a", "  b", "  c"], pretty 80 (nest 2 (string "a\nb\nc")))
      val () = Harness.checkString "string without a newline is text"
                 (debug (t "abc"), debug (string "abc"))
      val () = Harness.checkString "string \"\"" ("", pretty 80 (string ""))
      val () = Harness.checkString "string keeps a trailing newline"
                 ("a\n", pretty 80 (string "a\n"))
      val () = Harness.checkString "string keeps blank lines"
                 ("a\n\nb", pretty 80 (string "a\n\nb"))
      val tailGroup = group (line <> t "efg")
      val () = Harness.checkString "after string the column restarts at the last line"
                 (lines ["ab", "cd efg"], pretty 6 (string "ab\ncd" <> tailGroup))
      val () = Harness.checkString "after text the newline was counted as a column"
                 (lines ["ab", "cd", "efg"], pretty 6 (t "ab\ncd" <> tailGroup))
      val () = Harness.checkString "a multi-line string forces its group to break"
                 (lines ["a", "b", "c"], pretty 80 (group (string "a\nb" <> line <> t "c")))
      val () = Harness.checkString "char" ("x", pretty 80 (char #"x"))
      val () = Harness.checkString "char newline is a hardline"
                 (lines ["a", "  b"], pretty 80 (nest 2 (t "a" <> char #"\n" <> t "b")))
      val () = Harness.checkString "int" ("42", pretty 80 (int 42))
      val () = Harness.checkString "int 0" ("0", pretty 80 (int 0))
      val () = Harness.checkString "negative int uses SML's tilde" ("~7", pretty 80 (int ~7))
      val () = Harness.checkString "bool true" ("true", pretty 80 (bool true))
      val () = Harness.checkString "bool false" ("false", pretty 80 (bool false))
      val () = Harness.checkStringList "words splits at any whitespace"
                 (["the", "quick", "brown", "fox"],
                  map (pretty 80) (words "  the quick\tbrown\nfox "))
      val () = Harness.checkInt "words \"\" is []" (0, length (words ""))
      val () = Harness.checkInt "words of only whitespace is []" (0, length (words " \t\n "))
      val para = "The quick brown fox   jumps over\nthe lazy dog."
      val () = Harness.checkString "reflow @ 80"
                 ("The quick brown fox jumps over the lazy dog.", pretty 80 (reflow para))
      val () = Harness.checkString "reflow @ 20"
                 (lines ["The quick brown fox", "jumps over the lazy", "dog."],
                  pretty 20 (reflow para))
      val () = Harness.checkString "reflow @ 10"
                 (lines ["The quick", "brown fox", "jumps over", "the lazy", "dog."],
                  pretty 10 (reflow para))
      val () = Harness.checkString "reflow under hang"
                 (lines ["note: The quick", "      brown fox", "      jumps over",
                         "      the lazy", "      dog."],
                  pretty 16 (t "note: " <> align (reflow para)))
      val () = Harness.checkString "reflow \"\"" ("", pretty 80 (reflow ""))

      val () = Harness.section "debug"
      val () = Harness.checkString "debug of a group"
                 ("Group (Cat (Text \"a\", Line))", debug (group (t "a" <> line)))
      val () = Harness.checkString "debug empty" ("Nil", debug empty)
      val () = Harness.checkString "debug nest and the breaks"
                 ("Nest (~2, Cat (SoftLine, HardLine))",
                  debug (nest ~2 (softline <> hardline)))
      val () = Harness.checkString "debug escapes strings"
                 ("Text \"a\\n\\\"b\\\"\"", debug (t "a\n\"b\""))
      val () = Harness.checkString "debug flatAlt"
                 ("FlatAlt (Text \"B\", Nil)", debug (flatAlt (t "B", empty)))
      val () = Harness.checkString "debug shows <+> as built"
                 ("Cat (Text \"a\", Cat (Text \" \", Text \"b\"))", debug (t "a" <+> t "b"))
      val () = Harness.checkString "debug column" ("Column <fn>", debug (column int))
      val () = Harness.checkString "debug nesting" ("Nesting <fn>", debug (nesting int))
      val () = Harness.checkString "debug align is a column function"
                 ("Column <fn>", debug (align (t "a")))
    in
      ()
    end

  fun options () =
    let
      val () = Harness.section "config / measure"
      val e = "\195\169"                       (* U+00E9 *)
      val ja = "\230\151\165\230\156\172"      (* U+65E5 U+672C *)
      val go = "\232\170\158"                  (* U+8A9E *)
      fun u8 s = group (t s <> line <> t "b")
      val () = Harness.checkInt "utf8Width \"\"" (0, utf8Width "")
      val () = Harness.checkInt "utf8Width ASCII" (3, utf8Width "abc")
      val () = Harness.checkInt "utf8Width 2-byte" (1, utf8Width e)
      val () = Harness.checkInt "utf8Width 3-byte" (2, utf8Width ja)
      val () = Harness.checkInt "utf8Width 4-byte" (1, utf8Width "\240\159\152\128")
      val () = Harness.checkInt "utf8Width mixed" (5, utf8Width ("a" ^ e ^ "b" ^ ja))
      val () = Harness.checkString "prettyWith (config w) is pretty w"
                 (pretty 3 (u8 e), prettyWith (config 3) (u8 e))
      val () = Harness.checkString "default measure: 2-byte character is one column"
                 (e ^ " b", prettyWith (config 3) (u8 e))
      val () = Harness.checkString "byte measure breaks the same document"
                 (lines [e, "b"], prettyWith (withMeasure size (config 3)) (u8 e))
      val () = Harness.checkString "byte measure fits at 4"
                 (e ^ " b", prettyWith (withMeasure size (config 4)) (u8 e))
      fun wide s = 2 * utf8Width s
      val cjk = group (t ja <> line <> t go)
      val () = Harness.checkString "default measure fits two-cell text at 4"
                 (ja ^ " " ^ go, pretty 4 cjk)
      val () = Harness.checkString "a two-cell measure needs 7"
                 (ja ^ " " ^ go, prettyWith (withMeasure wide (config 7)) cjk)
      val () = Harness.checkString "a two-cell measure breaks at 6"
                 (lines [ja, go], prettyWith (withMeasure wide (config 6)) cjk)
      val () = Harness.checkString "column reports the measure's columns"
                 (go ^ "2", prettyWith (withMeasure wide (config 80)) (t go <> column int))
      val () = Harness.checkString "align uses the measure's columns"
                 (lines [go ^ "a", "  b"],
                  prettyWith (withMeasure wide (config 80))
                    (t go <> align (t "a" <> hardline <> t "b")))
      val () = Harness.checkString "a measure of 0 lets anything fit"
                 ("aaaaaaaaaa bbbbbbbbbb",
                  prettyWith (withMeasure (fn _ => 0) (config 1))
                    (group (t "aaaaaaaaaa" <> line <> t "bbbbbbbbbb")))

      val () = Harness.section "ribbon"
      val g = group (t "aaaa" <> line <> t "bbbb")
      val deepG = nest 10 (hardline <> g)
      fun rib r w = prettyWith (withRibbon r (config w))
      val () = Harness.checkString "ribbon 9 holds nine characters after the indentation"
                 ("\n          aaaa bbbb", rib 9 80 deepG)
      val () = Harness.checkString "ribbon 8 breaks although the page is wide"
                 (lines ["", "          aaaa", "          bbbb"], rib 8 80 deepG)
      val () = Harness.checkString "the page width still applies under a ribbon"
                 (lines ["", "          aaaa", "          bbbb"], rib 40 18 deepG)
      val () = Harness.checkString "page width 19 fits under a wide ribbon"
                 ("\n          aaaa bbbb", rib 40 19 deepG)
      val () = Harness.checkString "first line: ribbon counts from column 0"
                 (lines ["xxaaaa", "bbbb"], rib 10 80 (t "xx" <> g))
      val () = Harness.checkString "first line: ribbon 11 fits"
                 ("xxaaaa bbbb", rib 11 80 (t "xx" <> g))
      val () = Harness.checkString "ribbon 0 breaks every group"
                 (lines ["aaaa", "bbbb"], rib 0 80 g)
      val () = Harness.checkString "a negative ribbon is ribbon 0"
                 (rib 0 80 deepG, rib ~7 80 deepG)
      val () = Harness.checkString "a ribbon at least the page width changes nothing"
                 (pretty 12 deepG, rib 12 12 deepG)
      val () = Harness.checkString "ribbon filling"
                 (lines ["", "      aaa bbb", "      ccc ddd", "      eee fff"],
                  rib 8 80 (nest 6 (hardline <>
                                    fillSep (map t ["aaa", "bbb", "ccc", "ddd", "eee", "fff"]))))

      val () = Harness.section "renderCompact"
      val record =
        group (t "{" <> nest 2 (line <> t "a = 1" <> t "," <> line <> t "b = 2")
               <> line <> t "}")
      val () = Harness.checkString "every break taken, no indentation"
                 (lines ["{", "a = 1,", "b = 2", "}"], renderCompact record)
      val () = Harness.checkString "softline and hardline are newlines too"
                 (lines ["a", "b", "c"],
                  renderCompact (group (t "a" <> softline <> t "b" <> hardline <> t "c")))
      val () = Harness.checkString "flatAlt takes its broken form"
                 ("B", renderCompact (group (flatAlt (t "B", t "F"))))
      val () = Harness.checkString "column is tracked, nesting is 0"
                 ("ab2|0", renderCompact (nest 4 (t "ab" <> column int <> t "|" <> nesting int)))
      val () = Harness.checkString "align adds no indentation"
                 (lines ["xa", "b"], renderCompact (t "x" <> align (t "a" <> line <> t "b")))
      val () = Harness.checkString "compact of empty" ("", renderCompact empty)
      val () = Harness.checkInt "compact of 200,000 lines"
                 (599999, size (renderCompact (vsep (List.tabulate (200000, fn _ => t "ab")))))

      val () = Harness.section "smart"
      (* prettyprinter's list: "[a, b]" flat, "[ a" / ", b ]" broken. *)
      fun plist ds =
        group (flatAlt (t "[ ", t "[") <>
               cat (case ds of
                        [] => []
                      | d :: rest => d :: map (fn x => t ", " <> x) rest) <>
               flatAlt (t " ]", t "]"))
      fun func x = hang 2 (t "fun(" <> emptyOrLine <> x) <> t ")"
      val nestedFun =
        func (func (func (func (func (align (plist [t "abcdef", t "ghijklm"]))))))
      val () = Harness.checkString "first-line fitting overflows (prettyprinter docs)"
                 (lines ["fun(fun(fun(fun(fun(",
                         "                  [ abcdef",
                         "                  , ghijklm ])))))"],
                  pretty 26 nestedFun)
      val smart26 = withSmart true (config 26)
      val () = Harness.checkString "smart fitting stays within 26 (prettyprinter docs)"
                 (lines ["fun(",
                         "  fun(",
                         "    fun(",
                         "      fun(",
                         "        fun(",
                         "          [ abcdef",
                         "          , ghijklm ])))))"],
                  prettyWith smart26 nestedFun)
      val () = Harness.checkString "smart: same as pretty when everything fits"
                 (pretty 80 nestedFun, prettyWith (withSmart true (config 80)) nestedFun)
      val () = Harness.checkString "withSmart false is the default"
                 (pretty 26 nestedFun, prettyWith (withSmart false smart26) nestedFun)
      (* The look-ahead stops at a line that is not indented deeper. *)
      val head = group (t "aa" <> line <> t "bb")
      val deeper = head <> nest 2 (hardline <> t "cccccccccc")
      val sameLevel = head <> hardline <> t "cccccccccc"
      val smart8 = withSmart true (config 8)
      val () = Harness.checkString "smart: a deeper overflowing line rejects the flat layout"
                 (lines ["aa", "bb", "  cccccccccc"], prettyWith smart8 deeper)
      val () = Harness.checkString "first-line: the same group stays flat"
                 (lines ["aa bb", "  cccccccccc"], pretty 8 deeper)
      val () = Harness.checkString "smart: a line at the same indentation is not looked at"
                 (lines ["aa bb", "cccccccccc"], prettyWith smart8 sameLevel)
      val () = Harness.checkString "smart with a ribbon"
                 (lines ["aa", "bb", "  cccccc"],
                  prettyWith (withRibbon 5 (withSmart true (config 80)))
                    (head <> nest 2 (hardline <> t "cccccc")))
      val () = Harness.checkString "options compose in any order"
                 (prettyWith (withSmart true (withRibbon 5 (config 80))) deeper,
                  prettyWith (withRibbon 5 (withSmart true (config 80))) deeper)
    in
      ()
    end

  fun generated () =
    let
      val () = Harness.section "generated documents: reference renderer"
      (* hand-checked anchors for the reference renderer itself *)
      val rg = RGroup (RCat (RText "aaa", RCat (RLine, RText "bbb")))
      val () = Harness.checkString "reference: flat" ("aaa bbb", reference 7 rg)
      val () = Harness.checkString "reference: broken" ("aaa\nbbb", reference 6 rg)
      val () = Harness.checkString "reference: later group does not break an earlier one"
                 ("a bc\nd",
                  reference 80
                    (RCat (RGroup (RCat (RText "a", RCat (RLine, RText "b"))),
                           RGroup (RCat (RText "c", RCat (RHard, RText "d"))))))
      val () = Harness.checkString "reference: nest and negative indent"
                 ("\n  a\nb", reference 80 (RNest (2, RCat (RHard, RCat (RText "a",
                                               RNest (~5, RCat (RHard, RText "b")))))))

      (* the column-aware constructs and the other rules of the reference *)
      val s1 = RCat (RGroup RSoft,
                     RCat (RFillBreak (6, RGroup (RCat (RText "k",
                                                        RAlt (RText "BBBBBB", RNil)))),
                           RText "vvv"))
      val () = Harness.checkString "reference: a later group may have to break (hand-derived)"
                 ("kBBBBBB\n      vvv", reference 7 s1)
      val () = Harness.checkString "reference: align, hang and indent"
                 ("xa\n b|c\n     d|  e\n         f",
                  reference 80
                    (RCat (RText "x",
                     RCat (RAlign (RCat (RText "a", RCat (RHard, RText "b"))),
                     RCat (RText "|",
                     RCat (RHang (2, RCat (RText "c", RCat (RHard, RText "d"))),
                     RCat (RText "|",
                           RIndent (2, RCat (RText "e", RCat (RHard, RText "f"))))))))))
      val () = Harness.checkString "reference: fill, fillBreak and width"
                 ("ab  |abcd|ab  |abcd\n  |ab2",
                  reference 80
                    (RCat (RFill (4, RText "ab"),
                     RCat (RText "|",
                     RCat (RFill (2, RText "abcd"),
                     RCat (RText "|",
                     RCat (RFillBreak (4, RText "ab"),
                     RCat (RText "|",
                     RCat (RFillBreak (2, RText "abcd"),
                     RCat (RText "|", RWidth (RText "ab", 0)))))))))))
      val () = Harness.checkString "reference: list, broken"
                 ("[aa\n,bb\n,cc]", reference 6 (RList [RText "aa", RText "bb", RText "cc"]))
      val () = Harness.checkString "reference: fillSep"
                 ("aa bb\ncc", reference 6 (RFillSep [RText "aa", RText "bb", RText "cc"]))
      val () = Harness.checkString "reference: ribbon"
                 ("\n    aaaa\n    bbbb",
                  referenceWith (80, SOME 8, false)
                    (RNest (4, RCat (RHard, RGroup (RCat (RText "aaaa",
                                                          RCat (RLine, RText "bbbb")))))))
      (* the `layoutSmart` example of the prettyprinter documentation *)
      fun rFunc x =
        RCat (RHang (2, RCat (RText "fun(", RCat (RGroup RSoft, x))), RText ")")
      val rNested =
        rFunc (rFunc (rFunc (rFunc (rFunc (RAlign (RGroup (
          RCat (RAlt (RText "[ ", RText "["),
          RCat (RCats [RText "abcdef", RCat (RText ", ", RText "ghijklm")],
                RAlt (RText " ]", RText "]"))))))))))
      val () = Harness.checkString "reference: first-line rule (prettyprinter docs)"
                 (lines ["fun(fun(fun(fun(fun(",
                         "                  [ abcdef",
                         "                  , ghijklm ])))))"],
                  reference 26 rNested)
      val () = Harness.checkString "reference: smart rule (prettyprinter docs)"
                 (lines ["fun(",
                         "  fun(",
                         "    fun(",
                         "      fun(",
                         "        fun(",
                         "          [ abcdef",
                         "          , ghijklm ])))))"],
                  referenceWith (26, NONE, true) rNested)

      (* the generator: same seed, same documents; and a fixed expectation
         for the stream itself, which both compilers must reproduce *)
      val saved = !seed
      val () = seed := 0w2024
      val first = map show (genList (2, 40))
      val () = seed := 0w2024
      val again = map show (genList (2, 40))
      val () = seed := saved
      val () = Harness.check "generator: the same seed gives the same documents"
                 (first = again)
      val () = Harness.checkString "generator: first document from seed 2024"
                 ("A(A(Col0|G(S))|FillBr6(FillBr7(G((T\"dddd\" A(Nil|T\"ccc\"))))))", hd first)
      val () = Harness.checkInt "generator: total size of 40 documents from seed 2024"
                 (1453, foldl (fn (s, n) => n + size s) 0 first)

      val basic = genList (0, 1500)
      val rich = genList (1, 1500)
      val full = genList (2, 2500)
      val () = Harness.check "generator produces groups, breaks and hardlines"
                 (List.exists hasHard basic
                  andalso List.exists (fn RGroup _ => true | _ => false) basic
                  andalso List.exists (fn d => not (pretty 0 (toDoc d) = pretty 12 (toDoc d))) basic)
      fun covers p = List.exists (anyNode p) full
      val () = Harness.check "generator reaches every construct"
                 (List.all covers
                    [ fn RAlt (RText _, RText _) => false | RAlt _ => true | _ => false
                    , fn RAlign _ => true | _ => false
                    , fn RHang _ => true | _ => false
                    , fn RIndent _ => true | _ => false
                    , fn RFill _ => true | _ => false
                    , fn RFillBreak _ => true | _ => false
                    , fn RWidth _ => true | _ => false
                    , fn RColumn _ => true | _ => false
                    , fn RNesting _ => true | _ => false
                    , fn RSep (_ :: _ :: _) => true | _ => false
                    , fn RCats (_ :: _ :: _) => true | _ => false
                    , fn RFillSep (_ :: _ :: _) => true | _ => false
                    , fn RFillCat (_ :: _ :: _) => true | _ => false
                    , fn RList (_ :: _ :: _) => true | _ => false
                    , fn RList [] => true | _ => false
                    , fn RHard => true | _ => false ]
                  andalso List.all (fn kind =>
                                      covers (fn RColumn x => x = kind | _ => false)
                                      andalso covers (fn RWidth (_, x) => x = kind | _ => false))
                                   (upto (0, fnKinds - 1)))
      (* the documents are not all laid out the same way by every rule *)
      fun differs f = List.exists (fn d => List.exists (fn w => f (toDoc d, w)) widths) full
      val () = Harness.check "generated documents tell the rules apart"
                 (differs (fn (d, w) => not (pretty w d = prettyWith (withSmart true (config w)) d))
                  andalso differs (fn (d, w) => not (pretty w d = prettyWith (withRibbon 3 (config w)) d))
                  andalso differs (fn (d, w) => not (pretty w d = pretty (w + 1) d)))

      val () = forAll "pretty = Wadler reference (basic combinators)" basic
                 (fn (d, w) => pretty w (toDoc d) = reference w d)
      val () = forAll "pretty = Wadler reference (with flatAlt and align)" rich
                 (fn (d, w) => pretty w (toDoc d) = reference w d)
      val () = forAll "pretty = Wadler reference (every combinator)" full
                 (fn (d, w) => pretty w (toDoc d) = reference w d)
      val () = forAll "a wide page: pretty = reference (every combinator)" full
                 (fn (d, w) => pretty (w + 40) (toDoc d) = reference (w + 40) d)
      val () =
        List.app
          (fn rb =>
             forAll ("ribbon " ^ Int.toString rb ^ " = reference with that ribbon") full
               (fn (d, w) =>
                  prettyWith (withRibbon rb (config w)) (toDoc d)
                  = referenceWith (w, SOME rb, false) d))
          [0, 2, 5, 9]
      val () = forAll "ribbon on a wide page = reference" full
                 (fn (d, w) =>
                    prettyWith (withRibbon (w + 2) (config 60)) (toDoc d)
                    = referenceWith (60, SOME (w + 2), false) d)
      val () = forAll "smart = reference smart rule (basic combinators)" basic
                 (fn (d, w) =>
                    prettyWith (withSmart true (config w)) (toDoc d)
                    = referenceWith (w, NONE, true) d)
      val () = forAll "smart = reference smart rule (every combinator)" full
                 (fn (d, w) =>
                    prettyWith (withSmart true (config w)) (toDoc d)
                    = referenceWith (w, NONE, true) d)
      val () = forAll "smart with ribbon 4 = reference" full
                 (fn (d, w) =>
                    prettyWith (withRibbon 4 (withSmart true (config w))) (toDoc d)
                    = referenceWith (w, SOME 4, true) d)
      (* Smart mode may only differ from plain mode where plain mode has a
         line that is too long. *)
      fun widest s =
        foldl Int.max 0 (map size (String.fields (fn c => c = #"\n") s))
      val () = forAll "smart = pretty whenever no line of pretty is wider than the page"
                 (basic @ rich @ full)
                 (fn (d, w) =>
                    let val p = pretty w (toDoc d)
                    in widest p > w
                       orelse prettyWith (withSmart true (config w)) (toDoc d) = p end)
      val () = forAll "prettyTo output = pretty (every combinator)" full
                 (fn (d, w) =>
                    String.concat (collect w (toDoc d)) = pretty w (toDoc d))

      val () = Harness.section "generated documents: laws"
      val docs = List.take (basic, 500) @ List.take (rich, 500)
      val pairs =
        let fun pr (a :: b :: rest) = (a, b) :: pr rest | pr _ = []
        in pr docs end
      fun eq (w, x, y) = pretty w x = pretty w y
      fun forPairs name prop =
        forAll name (map (fn (a, b) => RCat (a, b)) pairs)
          (fn (RCat (a, b), w) => prop (a, b, w) | _ => true)
      val () = forPairs "(a <> b) <> c = a <> (b <> c)"
                 (fn (a, b, w) =>
                    let val x = toDoc a and y = toDoc b and z = toDoc (RGroup a)
                    in eq (w, (x <> y) <> z, x <> (y <> z)) end)
      val () = forAll "empty <> d = d = d <> empty" docs
                 (fn (d, w) =>
                    let val x = toDoc d
                    in eq (w, empty <> x, x) andalso eq (w, x <> empty, x) end)
      val () = forAll "nest i (nest j d) = nest (i + j) d" docs
                 (fn (d, w) =>
                    let val x = toDoc d
                    in eq (w, nest 2 (nest 3 x), nest 5 x)
                       andalso eq (w, nest 4 (nest ~1 x), nest 3 x) end)
      val () = forAll "nest 0 d = d" docs
                 (fn (d, w) => eq (w, nest 0 (toDoc d), toDoc d))
      val () = forAll "group (group d) = group d" docs
                 (fn (d, w) =>
                    let val x = toDoc d in eq (w, group (group x), group x) end)
      val () = forPairs "nest i (a <> b) = nest i a <> nest i b"
                 (fn (a, b, w) =>
                    let val x = toDoc a and y = toDoc b
                    in eq (w, nest 3 (x <> y), nest 3 x <> nest 3 y) end)
      val () = forAll "prettyTo output = pretty" docs
                 (fn (d, w) =>
                    String.concat (collect w (toDoc d)) = pretty w (toDoc d))
      val () = forAll "a ribbon as wide as the page = no ribbon" docs
                 (fn (d, w) =>
                    prettyWith (withRibbon (Int.max (w, 0)) (config w)) (toDoc d)
                    = pretty w (toDoc d))
      val () = forAll "byte measure = default measure on ASCII" docs
                 (fn (d, w) =>
                    prettyWith (withMeasure size (config w)) (toDoc d)
                    = pretty w (toDoc d))
      val () = forAll "renderCompact d = pretty ~1 of d without nest and align" docs
                 (fn (d, _) =>
                    renderCompact (toDoc d) = pretty ~1 (toDoc (stripNest d)))
      val () = forAll "a hardline-free group has no newline on a wide page" docs
                 (fn (d, _) =>
                    hasHard d
                    orelse count #"\n" (pretty 100000 (group (toDoc d))) = 0)
      val () = forAll "width does not change the text, only the breaks" docs
                 (fn (d, w) =>
                    let
                      fun squash s =
                        String.translate
                          (fn c => if c = #"\n" orelse c = #" " then "" else str c) s
                      val plain = (fn RAlt _ => false | _ => true)
                      fun noAlt (RCat (a, b)) = noAlt a andalso noAlt b
                        | noAlt (RNest (_, a)) = noAlt a
                        | noAlt (RGroup a) = noAlt a
                        | noAlt (RAlign a) = noAlt a
                        | noAlt x = plain x
                    in
                      not (noAlt d)
                      orelse squash (pretty w (toDoc d)) = squash (pretty 100000 (toDoc d))
                    end)
      (* "A line is longer than the page only if it had no break to take":
         a document with a `line` or `softline` and no hardline that comes
         out on a single line fits the page. *)
      fun hasBreak RLine = true
        | hasBreak RSoft = true
        | hasBreak (RCat (a, b)) = hasBreak a orelse hasBreak b
        | hasBreak (RNest (_, a)) = hasBreak a
        | hasBreak (RGroup a) = hasBreak a
        | hasBreak (RAlign a) = hasBreak a
        | hasBreak _ = false
      val () = forAll "a one-line result with a possible break fits the page" docs
                 (fn (d, w) =>
                    let val out = pretty w (group (toDoc d))
                    in hasHard d orelse not (hasBreak d)
                       orelse count #"\n" out > 0 orelse size out <= w end)
    in
      ()
    end

  (* Regression tests for the defects found in review. *)
  fun review () =
    let
      fun iter n f x = if n <= 0 then x else iter (n - 1) f (f x)
      val maxInt = ref (case Int.maxInt of SOME m => m | NONE => 1073741823)
      val minInt = ref (case Int.minInt of SOME m => m | NONE => ~1073741824)

      val () = Harness.section "review: a later group that must break"
      (* With `emptyOrLine` flat, the line fits only if the group inside
         `fillBreak` takes its wider, broken form: "kBBBBBB" is wider than
         6, so `fillBreak` breaks and "vvv" moves to the next line. *)
      val d1 = emptyOrLine
               <> fillBreak 6 (group (t "k" <> flatAlt (t "BBBBBB", empty)))
               <> t "vvv"
      val () = Harness.checkString "fillBreak after a choice: no spurious newline"
                 ("kBBBBBB\n      vvv", pretty 7 d1)
      val d2 = group (flatAlt (empty, t "f"))
               <> fillBreak 3 (group (t "x" <> flatAlt (t "BBBB", empty)))
               <> t "cccccc"
      val () = Harness.checkString "fillBreak after a choice: the flat alternative is kept"
                 ("fxBBBB\n   cccccc", pretty 8 d2)
      (* A `column` function that is not monotone: the text after the group
         fits only from the even column that the wider form ends at. *)
      val d3 = emptyOrLine <> group (flatAlt (t "BB", t "a"))
               <> column (fn k => if k mod 2 = 0 then empty else t "ccccc")
      val () = Harness.checkString "a column function that prefers the wider form"
                 ("BB", pretty 3 d3)
      val () = Harness.checkString "width after a choice"
                 ("BBBB!",
                  pretty 5 (emptyOrLine
                            <> width (group (flatAlt (t "BBBB", t "a")))
                                 (fn w => if w > 2 then t "!" else t "-----")))
      (* The search keeps one set of columns instead of trying every
         combination: 60 groups with two forms each, and a line that can
         never fit, would be 2^60 combinations. *)
      val two = group (flatAlt (t "bb", t "a"))
      val tail200 = CharVector.tabulate (200, fn _ => #"x")
      val () = Harness.checkString "60 two-way groups before an overflow are decided quickly"
                 (String.concat (List.tabulate (60, fn _ => "bb")) ^ tail200,
                  pretty 100 (hcat (List.tabulate (60, fn _ => two)) <> t tail200))
      val () = Harness.checkString "60 two-way groups that fit in exactly one way"
                 (String.concat (List.tabulate (60, fn _ => "a")) ^ "\nz",
                  pretty 60 (hcat (List.tabulate (60, fn _ => two)) <> line <> t "z"))
      val () = Harness.checkString "two-way groups: the narrow form where it is needed"
                 ("aaaaa|", pretty 6 (hcat (List.tabulate (5, fn _ => two)) <> t "|"))
      val () = Harness.checkString "two-way groups: one column short, all broken"
                 ("bbbbbbbbbb|", pretty 5 (hcat (List.tabulate (5, fn _ => two)) <> t "|"))
      (* deep: 5,000 nested later groups, each with a `flatAlt` *)
      val deepAlt =
        iter 5000 group (flatAlt (t "bb", t "a") <> t "0123456789")
      val () = Harness.checkString "5,000 nested two-way groups after a group"
                 ("pbb0123456789", pretty 10 (group (t "p") <> deepAlt))
      val () = Harness.checkString "5,000 nested two-way groups that fit"
                 ("pa0123456789", pretty 12 (group (t "p") <> deepAlt))

      val () = Harness.section "review: smart mode"
      val s1 = nest 5 (group line <> group (softline <> t "BBBBBB"))
      val () = Harness.checkString "plain: both groups flat" (" BBBBBB", pretty 9 s1)
      val () = Harness.checkString "smart: a later group that fits flat is not taken as broken"
                 (" BBBBBB", prettyWith (withSmart true (config 9)) s1)
      val s2 = reflow "a b" <> group (flatAlt (t "BBBBBB", empty))
      val () = Harness.checkString "plain: reflow before a two-way group" ("a b", pretty 7 s2)
      val () = Harness.checkString "smart: the same one-line layout"
                 ("a b", prettyWith (withSmart true (config 7)) s2)
      (* the rule, clause by clause *)
      val head = group (t "aa" <> line <> t "bb")
      val smart8 = withSmart true (config 8)
      val () = Harness.checkString "smart: the look-ahead lays later groups out by the plain rule"
                 (lines ["aa bb", "  cc dd"],
                  prettyWith smart8 (head <> nest 2 (hardline <> group (t "cc" <> line <> t "dd"))))
      val () = Harness.checkString "smart: a later group that has to break is looked at broken"
                 (lines ["aa bb", "  cccc", "  dddd"],
                  prettyWith smart8 (head <> nest 2 (hardline <> group (t "cccc" <> line <> t "dddd"))))
      val () = Harness.checkString "smart: an overflow two lines down still rejects"
                 (lines ["aa", "bb", "  c", "  ddddddddd"],
                  prettyWith smart8 (head <> nest 2 (hardline <> t "c" <> hardline <> t "ddddddddd")))
      val () = Harness.checkString "smart: lines after a line at indentation <= m are not looked at"
                 (lines ["aa bb", "c", "  ddddddddd"],
                  prettyWith smart8 (head <> hardline <> t "c" <> nest 2 (hardline <> t "ddddddddd")))
      val () = Harness.checkString "smart: m is the indentation of the line, not the column of the group"
                 (lines ["", "    xaa", "    bb", "     cccccccccc"],
                  prettyWith (withSmart true (config 12))
                    (nest 4 (hardline <> t "x" <> head <> nest 1 (hardline <> t "cccccccccc"))))
      val () = Harness.checkString "smart: a line indented exactly m is not looked at"
                 (lines ["", "    aa bb", "    cccccccccc"],
                  prettyWith (withSmart true (config 12))
                    (nest 4 (hardline <> head <> hardline <> t "cccccccccc")))
      val () = Harness.checkString "smart: first-line overflow still breaks"
                 (lines ["aa", "bb"], prettyWith (withSmart true (config 4)) head)

      val () = Harness.section "review: extreme ribbon and width"
      val g = nest 4 (hardline <> group (t "aaaa" <> line <> t "bbbb"))
      val () = Harness.checkString "ribbon Int.maxInt on an indented line"
                 ("\n    aaaa\n    bbbb", prettyWith (withRibbon (!maxInt) (config 10)) g)
      val () = Harness.checkString "ribbon Int.maxInt is no ribbon"
                 (pretty 13 g, prettyWith (withRibbon (!maxInt) (config 13)) g)
      val () = Harness.checkString "ribbon Int.maxInt - 3"
                 ("\n    aaaa bbbb", prettyWith (withRibbon (!maxInt - 3) (config 13)) g)
      val () = Harness.checkString "page width Int.maxInt with a ribbon"
                 ("\n    aaaa\n    bbbb", prettyWith (withRibbon 8 (config (!maxInt))) g)
      val () = Harness.checkString "page width Int.maxInt, ribbon Int.maxInt"
                 ("\n    aaaa bbbb",
                  prettyWith (withRibbon (!maxInt) (config (!maxInt))) g)
      val () = Harness.checkString "page width Int.minInt with a ribbon"
                 ("\n    aaaa\n    bbbb", prettyWith (withRibbon 5 (config (!minInt))) g)
      val () = Harness.checkString "page width Int.minInt"
                 ("\n    aaaa\n    bbbb", pretty (!minInt) g)
      val () = Harness.checkString "smart with ribbon Int.maxInt"
                 ("\n    aaaa\n    bbbb",
                  prettyWith (withSmart true (withRibbon (!maxInt) (config 10))) g)

      val () = Harness.section "review: debug on large documents"
      (* 8 characters per Cat, 9 per Text "ab" *)
      val n = 200000
      val leftNested = iter (n - 1) (fn acc => acc <> t "ab") (t "ab")
      val dl = debug leftNested
      val () = Harness.checkInt "debug of a 200,000-deep left-nested chain: size"
                 (9 * n + 8 * (n - 1), size dl)
      val () = Harness.checkString "debug of a left-nested chain: end"
                 ("Text \"ab\"), Text \"ab\"), Text \"ab\")", String.extract (dl, size dl - 34, NONE))
      val dr = debug (hcat (List.tabulate (n, fn _ => t "ab")))
      val () = Harness.checkInt "debug of a 200,000-element hcat: size"
                 (9 * n + 8 * (n - 1), size dr)
      val () = Harness.checkString "debug of an hcat: start"
                 ("Cat (Text \"ab\", Cat (Text \"ab\", Cat (", String.substring (dr, 0, 37))
      val () = Harness.checkInt "debug of 100,000 nested groups and nests: size"
                 (100000 * (8 + 10) + 4,
                  size (debug (iter 100000 (fn d => group (nest 2 d)) line)))
      val () = Harness.checkString "debug of every constructor"
                 ("Cat (Nil, Cat (Text \"a\", Cat (Line, Cat (SoftLine, Cat (HardLine, "
                  ^ "Cat (Nest (3, Group (FlatAlt (Text \"b\", Nil))), Cat (Column <fn>, Nesting <fn>)))))))",
                  debug (empty <> t "a" <> line <> softline <> hardline
                         <> nest 3 (group (flatAlt (t "b", empty)))
                         <> column int <> nesting int))

      val () = Harness.section "review: output buffer of pretty"
      fun rep (n, c) = CharVector.tabulate (n, fn _ => c)
      (* Sizes are read through a reference: Poly/ML 5.9.2 crashed (with the
         first release of the library as well) when `rep` was called with a
         literal 5000 here. *)
      val long = ref 5000
      val many = ref 50000
      val lead = ref 600
      fun same name (w, d) =
        Harness.check name (pretty w d = String.concat (collect w d))
      val mixed =
        nest 3 (hcat (List.tabulate (6000, fn j =>
          t (rep (j mod 7, #"a"))
          <> (if j mod 700 = 0 then t (rep (!long, #"L")) else empty)
          <> (if j mod 3 = 0 then line else softline))))
      val () = same "long and short pieces: pretty = the prettyTo pieces joined" (40, mixed)
      val () = Harness.checkInt "long and short pieces: size"
                 (foldl (fn (s, n) => n + size s) 0 (collect 40 mixed), size (pretty 40 mixed))
      val () = same "one line of 50,000 one-character pieces"
                 (100000, hcat (List.tabulate (!many, fn _ => t "x")))
      (* `pretty` joins the pieces of a document of 512 or more nodes
         through a 1024-character buffer, and of a smaller one directly. *)
      fun piece (n, lead) =
        Harness.checkString
          ("a piece of " ^ Int.toString n ^ " characters after "
           ^ Int.toString lead ^ " short ones")
          (rep (lead, #"p") ^ "ab" ^ rep (n, #"z") ^ "c\n  d" ^ rep (n, #"y") ^ "e",
           pretty 5 (nest 2 (hcat (List.tabulate (lead, fn _ => t "p"))
                             <> t "a" <> t "b" <> t (rep (n, #"z")) <> t "c" <> line
                             <> t "d" <> t (rep (n, #"y")) <> t "e")))
      val () =
        List.app (fn n => (piece (n, 0); piece (n, !lead)))
          [0, 1, 255, 256, 257, 1020, 1021, 1022, 1023, 1024, 1025, 3000]
      val () =
        List.app
          (fn n =>
             Harness.checkString
               ("a document of " ^ Int.toString (2 * n - 1) ^ " nodes")
               (rep (n, #"q"), pretty 10 (hcat (List.tabulate (n, fn _ => t "q")))))
          [254, 255, 256, 257, 258, 1023, 1024, 1025, 1026]
      val () = Harness.checkString "pretty of the empty document" ("", pretty 10 empty)

      val () = Harness.section "review: shapes that were slower than the first release"
      val chain = iter 20000 group (t "a" <> line <> t "b")
      val () = Harness.checkString "a group followed by 20,000 nested groups"
                 ("pa b", pretty 80 (group (t "p") <> chain))
      val () = Harness.checkString "a group followed by 20,000 nested groups, too narrow"
                 ("pa\nb", pretty 3 (group (t "p") <> chain))
      val pairs =
        iter 100000 (fn acc => group (t "ab" <> line <> t "c") <> group line <> acc) empty
      val () = Harness.checkInt "100,000 group / group-line pairs"
                 (500000, size (pretty 80 pairs))
      val siblings =
        iter 200000 (fn acc => group (t "ab" <> line <> t "c") <> line <> acc) empty
      val () = Harness.checkInt "200,000 sibling groups"
                 (1000000, size (pretty 80 siblings))
      val () = Harness.checkInt "200,000 sibling groups, width 3"
                 (1000000, size (pretty 3 siblings))
    in
      ()
    end

  fun runAll () =
    ( boundaries ()
    ; streaming ()
    ; columns ()
    ; alternatives ()
    ; helpers ()
    ; naming ()
    ; values ()
    ; options ()
    ; generated ()
    ; review () )
end
