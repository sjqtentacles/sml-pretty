(* sml-pretty demo: build a small JSON-like value as a `doc` and pretty-print it
   at two widths, writing the results to stdout. The same document lays out
   compactly when it fits and breaks across lines (with nested indentation)
   when the target width is narrow. *)

open Pretty
infixr 6 <>
infixr 6 <+>
infixr 6 </>

datatype json =
    Null
  | Bool of bool
  | Num of int
  | Str of string
  | Arr of json list
  | Obj of (string * json) list

fun commaSep [] = empty
  | commaSep [d] = d
  | commaSep (d :: ds) = d <> text "," <> line <> commaSep ds

fun jsonToDoc j =
  case j of
      Null => text "null"
    | Bool b => text (if b then "true" else "false")
    | Num n => text (Int.toString n)
    | Str s => text ("\"" ^ s ^ "\"")
    | Arr [] => text "[]"
    | Arr xs =>
        (* softline: no padding just inside the brackets when flat *)
        group (text "[" <>
               nest 2 (softline <> commaSep (map jsonToDoc xs)) <>
               softline <> text "]")
    | Obj [] => text "{}"
    | Obj fields =>
        (* line: a space just inside the braces when flat *)
        group (text "{" <>
               nest 2 (line <> commaSep (map fieldToDoc fields)) <>
               line <> text "}")

and fieldToDoc (k, v) = text ("\"" ^ k ^ "\"") <> text ":" <+> jsonToDoc v

val sample =
  Obj [ ("name", Str "sml-pretty"),
        ("pure", Bool true),
        ("deps", Arr [Str "mlton", Str "polyml"]) ]

fun banner w = "=== width " ^ Int.toString w ^ " ===\n"

val () = print (banner 40 ^ pretty 40 (jsonToDoc sample) ^ "\n\n")
val () = print (banner 80 ^ pretty 80 (jsonToDoc sample) ^ "\n")
