(* zobrist.sml

   Zobrist hashing for whole-board positions, used to enforce positional
   superko (no repeated position across the whole game history).

   A table holds one independent 64-bit value per (point, colour) pair. The
   hash of a position is the XOR of the table entries of every occupied point.
   Placing a stone XORs its value in; removing (capturing) a stone XORs the
   same value out, so incremental updates and a from-scratch recomputation
   always agree.

   The table is generated deterministically from an explicit `Word64.word`
   seed via the vendored SplitMix64 PRNG (never wall-clock / system entropy),
   and all arithmetic is on `Word64.word`, so the table -- and therefore every
   hash -- is byte-identical under MLton and Poly/ML. The empty board hashes to
   0w0. *)

structure GoZobrist =
struct
  structure R = Prng.SplitMix64

  (* table length = size*size points * 2 colours; entry (point,color) at
     index (idx point)*2 + (colorCode - 1). *)
  type zobrist = { size : int, table : Word64.word vector }

  fun make n (seed : Word64.word) : zobrist =
    let
      val () = GoBoard.checkSize n
      val count = n * n * 2
      val (ws, _) = R.words count (R.seed seed)
    in
      { size = n, table = Vector.fromList ws }
    end

  fun entry ({ size = n, table } : zobrist) (p, color) =
    Vector.sub (table, (GoBoard.checkedIdx n p) * 2 + (GoBoard.colorCode color - 1))

  (* XOR one stone's value into/out of a running hash (its own inverse). *)
  fun xorStone (z : zobrist) (p, color) h =
    Word64.xorb (h, entry z (p, color))

  (* From-scratch hash of a whole board: XOR over all occupied points. The
     table must have been made for the board's size (BadSize otherwise). *)
  fun hash (z as { size = zn, table } : zobrist)
           (b as { size = bn, cells } : GoBoard.board) =
    if zn <> bn then raise GoBoard.BadSize
    else
      Vector.foldli
        (fn (i, code, acc) =>
           if code = 0 then acc
           else Word64.xorb (acc, Vector.sub (table, i * 2 + (code - 1))))
        (0w0 : Word64.word)
        cells
end
