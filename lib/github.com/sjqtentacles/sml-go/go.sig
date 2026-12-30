(* go.sig

   A pure Standard ML engine for the game of Go under the Tromp-Taylor rules
   (https://tromp.github.io/go.html) with one difference: suicide is illegal.
   (Tromp-Taylor removes the mover's own libertyless stones, which makes
   multi-stone suicide a legal move there.)

     * area scoring (stones on the board + territory reaching only one colour);
     * suicide is illegal (a move leaving its own group with no liberties,
       *after* opponent captures are resolved, is rejected);
     * positional superko (a move is illegal if the resulting whole-board
       position ever occurred before in the game, tracked via Zobrist hashes --
       stronger than the simple "no immediate recapture" ko rule).

   No FFI, threads, wall-clock or system entropy. Randomness (the Zobrist table
   and the seeded `genmove`) is derived only from an explicit `Word64.word`
   seed, so games are fully reproducible and byte-identical under MLton and
   Poly/ML. Komi is carried as an integer number of half-points (`komi2`), so
   scoring never touches real arithmetic. *)

signature GO =
sig
  (* ---- colours and points ---- *)
  datatype color = Black | White
  val opp : color -> color

  type point = int * int              (* (col, row), 0-based, row 0 at bottom *)

  datatype vertex = Pass | Play of point

  (* ---- board (immutable position) ---- *)
  type board
  exception BadSize       (* size outside 1..32767, or above 25 where
                             columns need letters, or sizes that differ *)
  exception OffBoard      (* point outside the board *)
  val empty     : int -> board                 (* NxN empty board; BadSize *)
  val size      : board -> int
  val onBoard   : board -> point -> bool
  (* colorAt, group and liberties raise OffBoard for a point off the board. *)
  val colorAt   : board -> point -> color option   (* NONE = empty point *)
  val stonesOf  : board -> color -> int            (* stone count of a colour *)
  val group     : board -> point -> point list     (* connected same-colour group *)
  val liberties : board -> point -> int            (* liberties of the group at p *)

  (* ---- Zobrist hashing ---- *)
  type zobrist
  val newZobrist : int -> Word64.word -> zobrist   (* size, seed; BadSize *)
  val hashBoard  : zobrist -> board -> Word64.word  (* from-scratch hash;
                                                       BadSize if sizes differ *)
  val hashXor    : zobrist -> point -> color -> Word64.word -> Word64.word
                                                    (* XOR one stone in/out;
                                                       OffBoard *)

  (* ---- game state (board + turn + superko history) ---- *)
  type game
  val newGame     : int -> Word64.word -> game     (* size, seed; BadSize *)
  val board       : game -> board
  val toMove      : game -> color
  val hashOf      : game -> Word64.word            (* hash of current position *)

  (* Play a stone of the given colour. Returns NONE if the point is off-board
     or occupied, if the move is suicide, or if it violates positional superko;
     otherwise the resulting game (captures resolved, turn passed). *)
  val play      : game -> color -> point -> game option
  val isLegal   : game -> color -> point -> bool
  val playPass  : game -> color -> game            (* always legal *)
  val legalMoves : game -> color -> point list     (* fixed scan order *)

  (* Seeded, deterministic legal-move generator: picks a legal move via the
     game's PRNG (or Pass if none), returns it and the advanced game. *)
  val genmove   : game -> color -> vertex * game

  (* ---- Tromp-Taylor area scoring ---- *)
  (* stones + territory per colour *)
  val areaScore : board -> { black : int, white : int }
  (* result string given komi in half-points added to White, e.g. komi2=15 is
     komi 7.5: "B+7", "W+3.5", or "0" for a tie (jigo). *)
  val result    : board -> int -> string

  (* ---- coordinates / display ---- *)
  val parseVertex : int -> string -> vertex option  (* "D4"/"pass" for size N *)
  (* Columns are the 25 letters A..Z without I; both raise BadSize past them. *)
  val showVertex  : int -> vertex -> string
  val showBoard   : board -> string                 (* ASCII diagram *)

  (* ---- a small GTP (Go Text Protocol) subset ---- *)
  structure Gtp :
  sig
    type engine
    val init    : int -> Word64.word -> engine      (* boardsize 1..25, seed; BadSize *)
    val board   : engine -> board
    (* Run one command line; returns the GTP-style response (a leading "= " on
       success or "? " on failure) and the updated engine. Supported:
       boardsize N (1..25) | clear_board | komi X[.Y] | play COLOR VERTEX |
       genmove COLOR | showboard | final_score. *)
    val command : engine -> string -> string * engine
  end
end
