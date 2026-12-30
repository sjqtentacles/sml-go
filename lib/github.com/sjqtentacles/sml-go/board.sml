(* board.sml

   Board representation and the low-level group / liberty primitives shared by
   the rules engine, the Zobrist hasher and the GTP driver.

   A point is (col, row), both 0-based, with row 0 at the *bottom* (GTP row 1)
   and column 0 the leftmost (GTP column A). A board is an immutable
   `int vector` of cell codes indexed by `row * size + col`:

       0 = empty, 1 = black, 2 = white.

   Board coordinates and stone counts are ordinary `int`: every size we test
   (up to 19x19 = 361 points) is far inside the 32-bit range that MLton's
   default `int` guarantees, so this is byte-identical with Poly/ML's wider
   `int`. Zobrist words are Word64 and live in zobrist.sml. Everything here is
   pure and copy-on-write: each mutator returns a fresh vector.

   This structure is deliberately transparent: the rules and hashing modules
   need its representation. Only the final `Go :> GO` structure is sealed. *)

structure GoBoard =
struct
  datatype color = Black | White
  fun opp Black = White
    | opp White = Black

  fun colorCode Black = 1
    | colorCode White = 2

  type point = int * int          (* (col, row), 0-based, row 0 at bottom *)

  type board = { size : int, cells : int vector }

  exception BadSize     (* board size outside 1..maxSize, too big to print, or sizes that differ *)
  exception OffBoard    (* a point outside the board *)

  (* the largest n for which 2 * n * n, the Zobrist table's length, fits a
     32-bit int *)
  val maxSize = 32767
  fun checkSize n = if n >= 1 andalso n <= maxSize then () else raise BadSize

  fun size ({ size = n, ... } : board) = n

  fun idx n (c, r) = r * n + c

  fun inBounds n (c, r) = c >= 0 andalso c < n andalso r >= 0 andalso r < n

  (* `idx`, but OffBoard for a point outside the board, whose raw index could
     be that of another cell *)
  fun checkedIdx n p = if inBounds n p then idx n p else raise OffBoard

  fun onBoard (b : board) p = inBounds (size b) p

  (* raw cell code; OffBoard outside the board *)
  fun codeAt ({ size = n, cells } : board) p = Vector.sub (cells, checkedIdx n p)

  fun colorAt (b : board) p =
    case codeAt b p of
        1 => SOME Black
      | 2 => SOME White
      | _ => NONE

  fun isEmptyPt (b : board) p = (codeAt b p = 0)

  fun empty n : board =
    ( checkSize n
    ; { size = n, cells = Vector.tabulate (n * n, fn _ => 0) } )

  (* orthogonal in-bounds neighbours of a point *)
  fun neighbors n (c, r) =
    List.filter (inBounds n)
      [(c - 1, r), (c + 1, r), (c, r - 1), (c, r + 1)]

  fun setCell ({ size = n, cells } : board) p code : board =
    { size = n, cells = Vector.update (cells, idx n p, code) }

  fun clearPoints (b : board) pts =
    List.foldl (fn (p, acc) => setCell acc p 0) b pts

  fun memberPt (p : point) xs = List.exists (fn q => q = p) xs

  (* The maximal connected same-colour group containing an occupied point p
     (flood fill over orthogonal neighbours of equal cell code). Returns [] if
     p is empty and raises OffBoard if p is off the board. O(area) per call,
     which is ample for the sizes we test. *)
  fun group (b as { size = n, cells } : board) p =
    let
      val code = codeAt b p
    in
      if code = 0 then []
      else
        let
          fun go ([], seen) = seen
            | go (q :: qs, seen) =
                if memberPt q seen then go (qs, seen)
                else
                  let
                    val sameNbrs =
                      List.filter
                        (fn m => Vector.sub (cells, idx n m) = code)
                        (neighbors n q)
                  in
                    go (sameNbrs @ qs, q :: seen)
                  end
        in
          go ([p], [])
        end
    end

  (* distinct empty neighbours of an entire group = its liberties *)
  fun libertyPoints (b as { size = n, cells } : board) p =
    let
      val grp = group b p
      fun addLibs (q, acc) =
        List.foldl
          (fn (m, a) =>
             if Vector.sub (cells, idx n m) = 0 andalso not (memberPt m a)
             then m :: a else a)
          acc
          (neighbors n q)
    in
      List.foldl addLibs [] grp
    end

  fun liberties (b : board) p = List.length (libertyPoints b p)

  fun stonesOf (b as { size = n, cells } : board) color =
    let val wanted = colorCode color
    in Vector.foldl (fn (c, a) => if c = wanted then a + 1 else a) 0 cells end
end
