# sml-go

[![CI](https://github.com/sjqtentacles/sml-go/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-go/actions/workflows/ci.yml)

A [Go](https://en.wikipedia.org/wiki/Go_(game)) engine in pure Standard ML,
implementing the **[Tromp-Taylor rules](https://tromp.github.io/go.html)** — the
canonical minimalist formal rule set — with one difference: suicide is illegal
(under Tromp-Taylor a multi-stone suicide is a legal move):

- **Captures & liberties** — placing a stone removes every adjacent enemy group
  that is left with no liberties (flood-fill group / liberty counting).
- **Suicide is illegal** — a move that leaves its own group with no liberties is
  rejected, *unless* it captures first (captures resolve before the suicide
  check, so a capturing move that would otherwise be suicide is legal).
- **Positional superko** — a move is illegal if the resulting whole-board
  position has ever occurred earlier in the game, tracked via **Zobrist hash**
  history. This is stronger than the simple "no immediate recapture" ko rule: it
  also forbids longer cycles (e.g. a double ko).
- **Area scoring** — a colour scores one point per stone of its colour plus one
  per empty point that reaches only that colour; empty regions bordering both
  colours (dame) score to neither. Komi is carried as an integer number of
  half-points, so scoring never touches real arithmetic.
- **GTP subset** — a small [Go Text Protocol](https://www.lysator.liu.se/~gunnar/gtp/)
  driver: `boardsize`, `clear_board`, `komi`, `play`, `genmove`, `showboard`,
  `final_score`.

No dependencies beyond a vendored copy of
[`sml-prng`](https://github.com/sjqtentacles/sml-prng) (SplitMix64), no FFI, no
threads, no clock. All randomness — the Zobrist table and the seeded `genmove`
— derives only from an explicit `Word64.word` seed, and every hash is computed
with `Word64.word` arithmetic, so the same inputs produce byte-identical output
under **MLton** and **Poly/ML**.

## API

```sml
structure Go : sig
  datatype color = Black | White
  val opp : color -> color
  type point = int * int                 (* (col, row), 0-based, row 0 at bottom *)
  datatype vertex = Pass | Play of point

  (* board: immutable position *)
  type board
  exception BadSize                      (* unusable size, or sizes differ *)
  exception OffBoard                     (* point outside the board *)
  val empty     : int -> board
  val size      : board -> int
  val onBoard   : board -> point -> bool
  val colorAt   : board -> point -> color option
  val stonesOf  : board -> color -> int
  val group     : board -> point -> point list
  val liberties : board -> point -> int

  (* Zobrist hashing *)
  type zobrist
  val newZobrist : int -> Word64.word -> zobrist
  val hashBoard  : zobrist -> board -> Word64.word
  val hashXor    : zobrist -> point -> color -> Word64.word -> Word64.word

  (* game state: board + turn + superko history *)
  type game
  val newGame    : int -> Word64.word -> game
  val board      : game -> board
  val toMove     : game -> color
  val hashOf     : game -> Word64.word
  val play       : game -> color -> point -> game option   (* NONE if illegal *)
  val isLegal    : game -> color -> point -> bool
  val playPass   : game -> color -> game
  val legalMoves : game -> color -> point list
  val genmove    : game -> color -> vertex * game          (* seeded, deterministic *)

  (* Tromp-Taylor area scoring; komi in half-points added to White *)
  val areaScore : board -> { black : int, white : int }
  val result    : board -> int -> string    (* "B+7", "W+3.5", "0" *)

  (* coordinates / display *)
  val parseVertex : int -> string -> vertex option
  val showVertex  : int -> vertex -> string
  val showBoard   : board -> string

  structure Gtp : sig                        (* a small GTP driver *)
    type engine
    val init    : int -> Word64.word -> engine
    val board   : engine -> board
    val command : engine -> string -> string * engine
  end
end
```

## Example

```sml
(* A single-stone ko on 5x5: white captures, black cannot immediately recapture. *)
val g  = List.foldl (fn ((c,p),acc) => valOf (Go.play acc c p)) (Go.newGame 5 0w7)
           [ (Go.White,(2,1)), (Go.White,(2,3)), (Go.White,(3,2)),
             (Go.Black,(0,2)), (Go.Black,(1,1)), (Go.Black,(1,3)), (Go.Black,(2,2)) ]
val g1 = valOf (Go.play g Go.White (1,2))    (* captures black (2,2) *)
val false = Go.isLegal g1 Go.Black (2,2)      (* positional superko forbids recapture *)

(* Tromp-Taylor area score with komi 7.5 (= 15 half-points). *)
val "W+7.5" = Go.result (Go.board someSettledBoard) 15
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
sml-go: a scripted GTP session on 5x5 (Tromp-Taylor rules)

> komi 0.5
= 
> play B B2
= 
> play W D2
= 
> play B B3
= 
> play W D3
= 
> play B B4
= 
> play W D4
= 
> play B C1
= 
> play W C5
= 
> genmove B
= C3
> genmove W
= E3
> showboard
= 
   A B C D E
 5 . . O . .  5
 4 . X . O .  4
 3 . X X O O  3
 2 . X . O .  2
 1 . . X . .  1
   A B C D E

> final_score
= W+3.5
```

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both compilers + the byte-identical gate
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-go
smlpkg sync
```

The library depends on `github.com/sjqtentacles/sml-prng` (declared in
`sml.pkg`). Reference
`lib/github.com/sjqtentacles/sml-go/go.mlb` from your own `.mlb` (MLton /
MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest (requires sml-prng)
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML + byte-identical
lib/github.com/sjqtentacles/sml-go/
  go.sig       GO signature
  go.sml       rules, scoring, genmove, coordinates, GTP driver
  board.sml    board representation + group/liberty primitives
  zobrist.sml  Zobrist table + hashing (Word64)
  sources.mlb  ordered source list (pulls in vendored sml-prng)
  go.mlb       public basis
lib/github.com/sjqtentacles/sml-prng/         vendored PRNG (SplitMix64)
examples/
  demo.sml     scripted GTP session
test/
  harness.sml  shared assertion harness
  test.sml     rules + scoring + Zobrist vectors (138 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

138 deterministic checks (`make all-tests`, byte-identical under both compilers):

- **Liberties** — corner (2), edge (3), centre (4) on an empty board.
- **Captures** — single-stone capture and its liberty bookkeeping; a connected
  two-stone group captured together on its last shared liberty.
- **Suicide** — a fully-surrounded no-capture move is rejected and the board is
  unchanged; a capturing move that would be suicide pre-capture is legal
  (captures resolve first).
- **Ko / superko** — a hand-built single-stone ko where immediate recapture is
  forbidden by positional superko but becomes legal after ko threats; a 9x9
  double ko whose repeated position is *two* plies back (not the immediately
  preceding one), caught only by whole-board positional superko.
- **Area scoring** — a settled 5x5 (stones + territory + dame, cross-checked by
  hand), a board owned entirely by one colour, and an empty board (all dame),
  each with komi applied and the winner formatted (`B+25`, `W+7.5`, `0`).
- **Zobrist** — empty board hashes to 0; order independence (same position via
  different move orders hashes equally); incremental XOR updates match a
  from-scratch recompute mid-game and after a capture; a no-collision sanity
  enumeration over all 650 one- and two-stone positions on 5x5.
- **genmove** — reproducible given the seed; yields a legal on-board move.
- **Coordinates / GTP** — `parseVertex` skips column `I`, rejects off-board
  vertices; the GTP driver accepts/rejects plays and resets on
  `boardsize`/`clear_board`, and rejects bad sizes, vertices and komi values.
- **Bounds** — sizes below 1 raise `BadSize`, and so do sizes above 25 in `showBoard`
  and `Gtp.init`, which name columns by letter; off-board points raise
  `OffBoard`.

Reference oracles: the Tromp-Taylor rules text, hand-derivation of each
position (documented inline in `test/test.sml`), and internal-consistency
checks for the hash.

## License

MIT. See [LICENSE](LICENSE).
