# sml-pretty

[![CI](https://github.com/sjqtentacles/sml-pretty/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-pretty/actions/workflows/ci.yml)

A Wadler/Leijen **pretty-printer combinator library** in pure Standard ML. You
build an abstract `doc` from small combinators and render it with `pretty`,
which lays the document out within a maximum line width. `group` picks a compact
single-line layout when it fits and a multi-line layout when it does not, so the
same document adapts to the available width. Rendering is deterministic and the
core is the classic linear-time best/fits algorithm. Builds with both **MLton**
and **Poly/ML**.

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
code points, one column each.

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

## Installation

```
smlpkg add github.com/sjqtentacles/sml-pretty
smlpkg sync
```

The library has no dependencies and builds standalone.

## Build

```
make            # build the MLton test binary
make example    # build + run the JSON-like demo (examples/demo.sml)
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
associativity.

## License

MIT
