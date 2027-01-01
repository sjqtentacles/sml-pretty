# sml-pretty

[![CI](https://github.com/sjqtentacles/sml-pretty/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-pretty/actions/workflows/ci.yml)

A Wadler/Leijen **pretty-printer combinator library** in pure Standard ML. You
build an abstract `doc` from small combinators and render it with `pretty`,
which lays the document out within a maximum line width. `group` picks a compact
single-line layout when it fits and a multi-line layout when it does not, so the
same document adapts to the available width. Rendering is deterministic and the
core is the classic best/fits algorithm: O(n * width) for ordinary documents,
quadratic in the worst case (groups nested through `<>` with no text between
them that do not fit), iterative with constant stack; `pretty.sig` ends with
the details. On top of the core are Leijen's alignment and fill
combinators, `flatAlt`, list and enclosure helpers, and render options (text
measure, ribbon, smart fitting, compact and streaming output). Builds with both
**MLton** and **Poly/ML**.

```sml
{ "name": "sml-pretty", "pure": true, "deps": ["mlton", "polyml"] }   (* width 80 *)

{                                                                     (* width 40 *)
  "name": "sml-pretty",
  "pure": true,
  "deps": ["mlton", "polyml"]
}
```

*The same `doc`, rendered at two widths by [`examples/demo.sml`](examples/demo.sml)
(`make example`). Note the nested `deps` array stays flat at width 40 because it
still fits — each `group` decides independently.*

## How it works

Documents are values of an abstract type `doc`. A line break combinator
(`line`, `softline`, `hardline`) can render either as a newline (with the
current indentation) or, inside a `group` that fits, in its *flattened* form:

- `line` flattens to a single space,
- `softline` flattens to nothing,
- `hardline` never flattens — it always breaks and forces its enclosing group
  to break as well.

`group d` renders `d` flat if the flat layout fits in the remaining width up to
the next forced break; otherwise it renders `d` broken. `nest n d` adds `n`
columns of indentation to line breaks inside `d`. Widths are measured in UTF-8
code points, one column each, unless a different measure is given with
`withMeasure`.

`flatAlt (broken, flat)` generalises the line breaks: it is one document when
its group is broken and another when it is flat. `column` and `nesting` give a
document access to the current column and indentation; `align`, `hang`,
`indent`, `fill` and `fillBreak` are defined from them exactly as in Leijen's
wl-pprint.

## API

The public API (`signature PRETTY`):

```sml
type doc

val empty    : doc
val text     : string -> doc
val line     : doc                 (* space when flattened *)
val softline : doc                 (* nothing when flattened *)
val hardline : doc                 (* always a newline *)

val nest   : int -> doc -> doc
val group  : doc -> doc

val concat : doc * doc -> doc      (* infix <> *)
val <>     : doc * doc -> doc
val <+>    : doc * doc -> doc      (* space-separated *)
val </>    : doc * doc -> doc      (* softline-separated *)

val vsep : doc list -> doc         (* join with line *)
val hsep : doc list -> doc         (* join with a space *)

val pretty : int -> doc -> string  (* render at the given max width *)
```

Added since the first release (all documented in
[`pretty.sig`](lib/github.com/sjqtentacles/sml-pretty/pretty.sig)):

```sml
(* more breaks *)
val linebreak   : doc              (* = softline *)
val spaceOrLine : doc              (* group line: space if the next piece fits *)
val emptyOrLine : doc              (* group softline *)

(* alternatives by layout *)
val flatAlt : doc * doc -> doc     (* (when broken, when flat) *)
val ifFlat  : doc * doc -> doc     (* (when flat, when broken) *)

(* column-aware layout *)
val column    : (int -> doc) -> doc          (* current column *)
val nesting   : (int -> doc) -> doc          (* current indentation *)
val align     : doc -> doc                   (* indent to the start column *)
val hang      : int -> doc -> doc            (* align (nest n d) *)
val indent    : int -> doc -> doc            (* n spaces, then hang n *)
val width     : doc -> (int -> doc) -> doc   (* d, then f (columns d took) *)
val fill      : int -> doc -> doc            (* pad on the right to n columns *)
val fillBreak : int -> doc -> doc            (* ... or break if d is wider *)

(* lists *)
val hcat : doc list -> doc         (* nothing in between *)
val vcat : doc list -> doc         (* join with linebreak *)
val sep  : doc list -> doc         (* group o vsep *)
val cat  : doc list -> doc         (* group o vcat *)
val fillSep : doc list -> doc      (* as many per line as fit, spaces between *)
val fillCat : doc list -> doc      (* as many per line as fit, nothing between *)
val punctuate  : doc -> doc list -> doc list
val enclose    : doc * doc -> doc -> doc
val surround   : doc -> doc * doc -> doc
val parens : doc -> doc            (* also brackets braces angles squotes dquotes *)
val encloseSep : doc * doc * doc -> doc list -> doc   (* (left, right, separator) *)
val list : doc list -> doc         (* [a,b,c]; also tupled (a,b,c), semiBraces {a;b;c} *)
val comma : doc                    (* also lparen rparen lbracket rbracket lbrace rbrace
                                      langle rangle squote dquote semi colon dot space
                                      equals backslash *)

(* documents from values *)
val string : string -> doc         (* newlines become hardlines *)
val char   : char -> doc
val int    : int -> doc            (* Int.toString, so ~7 *)
val bool   : bool -> doc
val words  : string -> doc list    (* split at whitespace *)
val reflow : string -> doc         (* fillSep o words *)

(* rendering *)
type config
val config      : int -> config                        (* page width *)
val withMeasure : (string -> int) -> config -> config  (* columns of a text *)
val withRibbon  : int -> config -> config              (* max columns after the indentation *)
val withSmart   : bool -> config -> config             (* also check the lines hanging off a group *)
val prettyWith    : config -> doc -> string
val prettyTo      : (string -> unit) -> int -> doc -> unit   (* streaming pretty *)
val prettyToWith  : config -> (string -> unit) -> doc -> unit
val renderCompact : doc -> string                      (* all breaks, no indentation *)
val utf8Width     : string -> int                      (* the default measure *)
val debug         : doc -> string                      (* constructor tree, linear time *)
```

### Names compared with wl-pprint

Two names here differ from Leijen's `Text.PrettyPrint.Leijen`; they are kept
because other libraries depend on them.

| here | wl-pprint | when flat | when broken |
|------|-----------|-----------|-------------|
| `line` | `line` | space | newline |
| `softline`, `linebreak` | `linebreak` | nothing | newline |
| `spaceOrLine` | `softline` | space if the next piece fits, else newline | |
| `emptyOrLine` | `softbreak` | nothing if the next piece fits, else newline | |
| `hardline` | (prettyprinter's `hardline`) | always a newline | |
| `a </> b` | `a <$$> b` | joined by `softline` as defined here | |
| `a <> spaceOrLine <> b` | `a </> b` | | |

So `text "a" </> text "b"` outside a group is `a`, newline, `b` here and `a b`
in wl-pprint.

The infix operators are not fixed by the signature; declare their fixity after
opening the structure:

```sml
open Pretty
infixr 6 <>
infixr 6 <+>
infixr 6 </>
```

## Usage

```sml
open Pretty
infixr 6 <>
infixr 6 <+>

(* A record/struct that lays out on one line when it fits, and breaks with
   2-space indentation when it does not. *)
fun field (k, v) = text k <+> text "=" <+> text v

val record =
  group (text "{" <>
         nest 2 (line <>
                 field ("a", "1") <> text "," <> line <>
                 field ("b", "2") <> text "," <> line <>
                 field ("c", "3")) <>
         line <> text "}")

val () = print (pretty 80 record ^ "\n")
(* => { a = 1, b = 2, c = 3 } *)

val () = print (pretty 20 record ^ "\n")
(* =>
   {
     a = 1,
     b = 2,
     c = 3
   }
*)
```

Alignment, filling and layout-dependent text (output of
[`examples/features.sml`](examples/features.sml)):

```sml
fun call (f, args) =
  text f <> parens (align (sep (punctuate comma (map text args))))

val d = text "val r =" <+> call ("foldl", ["combine", "initialState", "inputs"])
(* pretty 60 d => val r = foldl(combine, initialState, inputs)
   pretty 30 d => val r = foldl(combine,
                                initialState,
                                inputs)                        *)

val note = text "note:" <+> align (reflow "a group is laid out on one line \
                                          \when it fits and is broken at every line otherwise")
(* pretty 30 note =>
   note: a group is laid out on
         one line when it fits
         and is broken at every
         line otherwise                                        *)

(* A trailing comma only in the multi-line layout. *)
fun items xs =
  group (lbracket <>
         nest 2 (linebreak <> vsep (punctuate comma (map text xs)) <>
                 flatAlt (comma, empty)) <>
         linebreak <> rbracket)
(* pretty 40 (items ["a", "b"]) => [a, b]
   pretty 3  (items ["a", "b"]) => [
                                     a,
                                     b,
                                   ]                           *)

(* Render options. *)
val s1 = prettyWith (withRibbon 16 (config 40)) d       (* at most 16 columns of text per line *)
val s2 = prettyWith (withSmart true (config 22)) d      (* look past the first line *)
val s3 = prettyWith (withMeasure String.size (config 40)) d   (* count bytes *)
val () = prettyTo print 40 d                            (* stream instead of building a string *)
```

How a layout is chosen:

- `pretty` and `prettyWith` follow Wadler's rule exactly: a group is flat iff
  its flat form plus the first line of the best layout of what follows stays
  within the line's limit (page width, and indentation + ribbon with
  `withRibbon`). This holds for every document, including ones where a later
  group fits only in its wider, broken form (`flatAlt` next to `fillBreak`,
  `width` or a `column` function). With `flatAlt` a decision can need a
  second, exact pass that costs up to `width` times the first; nesting
  `column`-based documents (`align`, `fill`, ...) inside each other behind
  two-way groups that have no break can make it exponential in that depth.
- `withSmart true` adds one condition: with the group flat and everything after
  it laid out by the plain rule, no line may be too long from the current line
  up to the first following line that is indented no deeper than the current
  one. If the plain layout has no line that is too long, smart mode returns
  exactly the plain layout, so it never makes a line wider than the page when
  `pretty` fits. It is modelled on prettyprinter's `layoutSmart` but is not the
  same function, and it can take quadratic time.
- `withRibbon` accepts any count; `Int.maxInt` (or anything at least the page
  width) means no ribbon.

`open Pretty` also brings `<>` into scope, which hides the Basis inequality
operator; write `not (a = b)` after opening it, or use qualified names.

## Installation

```
smlpkg add github.com/sjqtentacles/sml-pretty
smlpkg sync
```

The library has no dependencies and builds standalone.

## Build

```
make            # build the MLton test binary
make example    # build + run the demos (examples/demo.sml, examples/features.sml)
make clean      # remove bin/
```

## Testing

```
make test       # MLton
make test-poly  # Poly/ML
make all-tests  # both
```

Both compilers run the same strict-TDD suite (`test/test.sml`), asserting exact
rendered output: golden record/list/deeply-nested layouts at widths 20/40/80,
`group` flattening (fits flat vs. breaks), `nest` indentation after `line`,
`softline`/`hardline` behavior, `hsep`/`vsep`, and concat identity and
associativity. `test/features.sml` covers the later additions: boundary widths,
streaming and 200,000-fragment documents, the column, fill, `flatAlt`, list and
enclosure combinators (including the example outputs from the wl-pprint and
prettyprinter documentation), measure, ribbon, smart and compact rendering, and
a differential test against a direct, exponential implementation of Wadler's
definition written in the test file: 5,500 generated documents at widths -1 to
12, of which 2,500 use every combinator (`flatAlt` with arbitrary
sub-documents, `align`, `hang`, `indent`, `fill`, `fillBreak`, `width`,
`column`, `nesting` and the list combinators), compared in plain mode, with
four ribbons, in smart mode and in smart mode with a ribbon, plus algebraic
laws on generated documents and regression tests for the review findings. `make verify-identical` checks that both compilers
print the same bytes.

## License

MIT
