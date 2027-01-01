(* sml-pretty feature tour: alignment, filling, paragraphs, alternatives that
   depend on the layout, and the render options. Everything is printed with
   fixed widths, so the output is the same under MLton and Poly/ML. *)

local
  open Pretty
  infixr 6 <>
  infixr 6 <+>

  fun banner s = print ("--- " ^ s ^ " ---\n")
  fun show w d = print (pretty w d ^ "\n")

  (* 1. Arguments aligned under the first one when they do not fit. *)
  fun call (f, args) =
    text f <> parens (align (sep (punctuate comma (map text args))))
  val callDoc =
    text "val r =" <+> call ("foldl", ["combine", "initialState", "inputs"])

  (* 2. A table: `fill` pads names to a column, `fillBreak` moves a long
        name's type to the next line instead of pushing it right. *)
  val sigs = [("empty", "doc"), ("nest", "int -> doc -> doc"),
              ("renderCompact", "doc -> string")]
  fun entry pad (name, ty) = pad 6 (text name) <+> colon <+> text ty
  fun table pad = text "sig" <+> align (vcat (map (entry pad) sigs))

  (* 3. A paragraph re-wrapped to the page, hanging under its label. *)
  val note =
    text "note:" <+>
    align (reflow "a group is laid out on one line when it fits and is \
                  \broken at every line otherwise")

  (* 4. A trailing comma that exists only in the multi-line layout. *)
  fun items xs =
    group (lbracket <>
           nest 2 (linebreak <> vsep (punctuate comma (map text xs)) <>
                   flatAlt (comma, empty)) <>
           linebreak <> rbracket)
  val itemsDoc = items ["\"mlton\"", "\"polyml\"", "\"smlnj\""]

  (* 5. Leading separators, as `list`, `tupled` and `semiBraces` do. *)
  val listDoc = text "xs =" <+> list (map int [10, 200, 3000, 40000])

  (* 6. The ribbon limits the text on a line apart from its indentation. *)
  val ribbonDoc =
    text "begin" <>
    nest 12 (hardline <> sep (map text ["alpha", "beta", "gamma", "delta"])) <>
    hardline <> text "end"

  (* 7. Smart fitting looks past the first line before flattening. *)
  fun func x = hang 2 (text "fun(" <> emptyOrLine <> x) <> rparen
  val smartDoc = func (func (func (list (map text ["abcdef", "ghijklm"]))))
in
  val () = banner "aligned arguments, width 60 and 30"
  val () = show 60 callDoc
  val () = show 30 callDoc

  val () = banner "fill"
  val () = show 60 (table fill)
  val () = banner "fillBreak"
  val () = show 60 (table fillBreak)

  val () = banner "reflow, width 48 and 30"
  val () = show 48 note
  val () = show 30 note

  val () = banner "flatAlt trailing comma, width 40 and 20"
  val () = show 40 itemsDoc
  val () = show 20 itemsDoc

  val () = banner "list, width 40 and 12"
  val () = show 40 listDoc
  val () = show 12 listDoc

  val () = banner "page 40, no ribbon / ribbon 16"
  val () = show 40 ribbonDoc
  val () = print (prettyWith (withRibbon 16 (config 40)) ribbonDoc ^ "\n")

  val () = banner "width 22: first-line fitting / smart"
  val () = show 22 smartDoc
  val () = print (prettyWith (withSmart true (config 22)) smartDoc ^ "\n")

  val () = banner "renderCompact"
  val () = print (renderCompact itemsDoc ^ "\n")

  val () = banner "a measure for double-width text, width 8"
  (* U+65E5 U+672C, U+8A9E: two code points and one, two cells each. *)
  val cjk = group (text "\230\151\165\230\156\172" <> line <> text "\232\170\158")
  val () = show 8 cjk
  val () = print (prettyWith (withMeasure (fn s => 2 * utf8Width s) (config 6)) cjk ^ "\n")

  val () = banner "prettyTo streams the pieces"
  val n = ref 0
  val () = prettyTo (fn s => (n := !n + 1; print s)) 20 itemsDoc
  val () = print ("\n(" ^ Int.toString (!n) ^ " pieces)\n")

  val () = banner "debug"
  val () = print (debug (group (text "a" <> line <> nest 2 (text "b"))) ^ "\n")
end
