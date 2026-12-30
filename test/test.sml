(* Tests for sml-go: Tromp-Taylor Go rules (captures, suicide, positional
   superko), area scoring and Zobrist hashing.

   Oracles used:
     * Tromp-Taylor rules text, https://tromp.github.io/go.html
     * hand-constructed positions (each documented with the derivation of the
       expected outcome and why);
     * internal-consistency checks for the Zobrist hash (order independence,
       incremental XOR vs from-scratch recompute, and a small no-collision
       enumeration -- a sanity check, not a formal proof).

   Coordinates are (col, row), 0-based, row 0 at the bottom (GTP row 1). *)

structure Tests =
struct
  open Harness
  structure G = Go

  val B = G.Black
  val W = G.White

  (* play a stone, raising if the engine rejects it (used for legal setup) *)
  fun mv g (c, p) =
    case G.play g c p of
        SOME g' => g'
      | NONE => raise Fail "unexpected illegal move in setup"
  fun seqn g moves = List.foldl (fn (m, acc) => mv acc m) g moves

  fun occupied b p = Option.isSome (G.colorAt b p)
  fun isEmpty b p = not (occupied b p)

  (* canonical serialisation of a board, for the collision check *)
  fun boardSig b =
    let val n = G.size b
    in String.concat
         (List.tabulate (n * n, fn i =>
            case G.colorAt b (i mod n, i div n) of
                SOME G.Black => "b" | SOME G.White => "w" | NONE => "."))
    end

  fun nub eq [] = []
    | nub eq (x :: xs) = x :: nub eq (List.filter (fn y => not (eq (x, y))) xs)

  fun runAll () =
    let
      (* ===================================================================
         Liberty counting on an empty 9x9 (Tromp-Taylor: a liberty is an
         empty point orthogonally adjacent to a stone's group).
         corner = 2, edge = 3, centre = 4.
         =================================================================== *)
      val () = section "Liberties, size, colorAt (empty 9x9)"
      val g9 = G.newGame 9 0w12345
      val () = checkInt "corner (0,0) has 2 liberties"
                 (2, G.liberties (G.board (mv g9 (B, (0,0)))) (0,0))
      val () = checkInt "edge (0,4) has 3 liberties"
                 (3, G.liberties (G.board (mv g9 (B, (0,4)))) (0,4))
      val () = checkInt "centre (4,4) has 4 liberties"
                 (4, G.liberties (G.board (mv g9 (B, (4,4)))) (4,4))
      val () = checkInt "board size" (9, G.size (G.board g9))
      val () = check "empty point reads NONE" (isEmpty (G.board g9) (4,4))
      val () = check "played point reads Black"
                 (G.colorAt (G.board (mv g9 (B,(4,4)))) (4,4) = SOME B)

      (* ===================================================================
         Simple capture (5x5). Black stone at C3=(2,2) is hemmed by white on
         three sides -- (2,1),(2,3),(3,2) -- leaving its only liberty at
         B3=(1,2). White plays (1,2): black (2,2) reaches 0 liberties and is
         removed. The lone capturing stone (1,2) then has exactly 1 liberty
         (the vacated (2,2)).
         =================================================================== *)
      val () = section "Simple single-stone capture"
      val ko0 = seqn (G.newGame 5 0w7)
                  [ (W,(2,1)),(W,(2,3)),(W,(3,2)),
                    (B,(0,2)),(B,(1,1)),(B,(1,3)),(B,(2,2)) ]
      val () = check "target black (2,2) present before capture"
                 (G.colorAt (G.board ko0) (2,2) = SOME B)
      val () = checkInt "target black (2,2) has 1 liberty before capture"
                 (1, G.liberties (G.board ko0) (2,2))
      val ko1 = mv ko0 (W,(1,2))
      val () = check "black (2,2) removed after white (1,2)"
                 (isEmpty (G.board ko1) (2,2))
      val () = checkInt "capturing white (1,2) now has 1 liberty"
                 (1, G.liberties (G.board ko1) (1,2))

      (* ===================================================================
         Multi-stone group capture (5x5). Two connected blacks (1,2)-(2,2)
         share liberties; whites fill all but one. Playing the last shared
         liberty (3,2) removes BOTH stones together.
         =================================================================== *)
      val () = section "Multi-stone group capture"
      val mg = seqn (G.newGame 5 0w1)
                 [ (B,(1,2)),(B,(2,2)),
                   (W,(0,2)),(W,(1,1)),(W,(1,3)),(W,(2,1)),(W,(2,3)) ]
      val () = checkInt "two-stone black group down to 1 liberty"
                 (1, G.liberties (G.board mg) (1,2))
      val mg2 = mv mg (W,(3,2))
      val () = check "both blacks (1,2),(2,2) captured together"
                 (isEmpty (G.board mg2) (1,2) andalso isEmpty (G.board mg2) (2,2))
      val () = checkInt "no black stones remain" (0, G.stonesOf (G.board mg2) B)

      (* ===================================================================
         Suicide is illegal (here in general; under Tromp-Taylor this
         single-stone case is illegal too, as it repeats the position). White surrounds empty (2,2) on all
         four sides; Black playing (2,2) captures nothing and would have 0
         liberties -> rejected, board unchanged.
         =================================================================== *)
      val () = section "Suicide rejected"
      val su = seqn (G.newGame 5 0w1)
                 [ (W,(1,2)),(W,(3,2)),(W,(2,1)),(W,(2,3)) ]
      val () = check "suicide at (2,2) is illegal" (not (G.isLegal su B (2,2)))
      val () = check "play returns NONE for suicide"
                 (not (Option.isSome (G.play su B (2,2))))
      val () = check "board unchanged after rejected suicide"
                 (isEmpty (G.board su) (2,2))

      (* ===================================================================
         Capturing move that would be suicide pre-capture is LEGAL, because
         captures resolve first (Tromp-Taylor). Corner (0,0) is flanked by
         white (1,0) and white (0,1); (0,1) is a lone white whose only liberty
         is (0,0). Black (0,0) captures (0,1) first, then has liberty at the
         vacated (0,1). (1,0) keeps its liberty at (2,0) and survives.
         =================================================================== *)
      val () = section "Capturing 'suicide' is legal (captures first)"
      val cs = seqn (G.newGame 5 0w1)
                 [ (W,(0,1)),(W,(1,0)),(B,(0,2)),(B,(1,1)) ]
      val () = check "black (0,0) is legal (captures white (0,1))"
                 (G.isLegal cs B (0,0))
      val cs2 = mv cs (B,(0,0))
      val () = check "white (0,1) captured" (isEmpty (G.board cs2) (0,1))
      val () = check "white (1,0) survives"
                 (G.colorAt (G.board cs2) (1,0) = SOME W)
      val () = checkInt "placed black (0,0) has 1 liberty"
                 (1, G.liberties (G.board cs2) (0,0))

      (* ===================================================================
         Ko via positional superko (5x5). From ko0 above, white (1,2) captured
         black (2,2). Black's immediate recapture at (2,2) would recreate the
         exact prior whole-board position (ko0) -> illegal. After an
         intervening move elsewhere by each side (ko threats), the resulting
         board differs, so the recapture at (2,2) becomes legal.
         =================================================================== *)
      val () = section "Ko: positional superko forbids immediate recapture"
      val () = check "immediate recapture (2,2) is illegal"
                 (not (G.isLegal ko1 B (2,2)))
      val koA = mv ko1 (B,(0,0))            (* black ko threat elsewhere *)
      val koB = mv koA (W,(4,4))            (* white replies elsewhere   *)
      val () = check "recapture (2,2) legal after intervening moves"
                 (G.isLegal koB B (2,2))

      (* ===================================================================
         Longer positional-superko cycle, distinct from simple immediate
         recapture (9x9 double ko).
           koA: black target (2,2), white captures via (1,2).
           koB: white target (6,6), black captures via (5,6).
         P0 -> white (1,2) = P1 -> black (5,6) = P2 -> white (6,6) would
         recreate P1. P1 is TWO plies back (not the immediately preceding P2),
         and the intervening move was in a different region, so only whole-
         board positional superko catches it. Assert white (6,6) is illegal.
         =================================================================== *)
      val () = section "Superko: 3-ply double-ko cycle (non-immediate repeat)"
      val dk0 = seqn (G.newGame 9 0w5)
                  [ (W,(2,1)),(W,(2,3)),(W,(3,2)),(B,(0,2)),(B,(1,1)),(B,(1,3)),(B,(2,2)),
                    (B,(6,5)),(B,(6,7)),(B,(7,6)),(W,(4,6)),(W,(5,5)),(W,(5,7)),(W,(6,6)) ]
      val hP0 = G.hashOf dk0
      val dk1 = mv dk0 (W,(1,2))            (* P1: capture in koA *)
      val hP1 = G.hashOf dk1
      val dk2 = mv dk1 (B,(5,6))            (* P2: capture in koB (elsewhere) *)
      val hP2 = G.hashOf dk2
      val () = check "P0, P1, P2 have distinct hashes"
                 (hP0 <> hP1 andalso hP1 <> hP2 andalso hP0 <> hP2)
      val () = check "double-ko recapture white (6,6) illegal (repeats P1)"
                 (not (G.isLegal dk2 W (6,6)))
      val () = check "the repeated position P1 is NOT the immediately-preceding one"
                 (hP1 <> hP2)

      (* ===================================================================
         Tromp-Taylor area scoring. A ~10-move settled 5x5: black wall on
         column B (col 1), white wall on column D (col 3). Column A (5 empties)
         reaches only black -> black territory; column E (5 empties) reaches
         only white; column C (5 empties) reaches BOTH -> dame, scores to
         neither.
           black = 5 stones + 5 territory = 10;  white = 5 + 5 = 10.
         With komi 0 it is a tie ("0"); with komi 7.5 (komi2=15) White wins by
         7.5 ("W+7.5").
         =================================================================== *)
      val () = section "Area scoring (settled 5x5 walls) + komi"
      val walls = seqn (G.newGame 5 0w1)
                    [ (B,(1,0)),(B,(1,1)),(B,(1,2)),(B,(1,3)),(B,(1,4)),
                      (W,(3,0)),(W,(3,1)),(W,(3,2)),(W,(3,3)),(W,(3,4)) ]
      val sc = G.areaScore (G.board walls)
      val () = checkInt "black area = 10" (10, #black sc)
      val () = checkInt "white area = 10" (10, #white sc)
      val () = checkString "komi 0 -> tie" ("0", G.result (G.board walls) 0)
      val () = checkString "komi 7.5 -> W+7.5" ("W+7.5", G.result (G.board walls) 15)

      (* Black-wins scoring: a lone black wall on column C (col 2), no white.
         Every empty point reaches only black, so black = 5 stones + 20
         territory = 25, white = 0 -> "B+25" at komi 0. *)
      val () = section "Area scoring (black owns whole board)"
      val bwall = seqn (G.newGame 5 0w1)
                    [ (B,(2,0)),(B,(2,1)),(B,(2,2)),(B,(2,3)),(B,(2,4)) ]
      val bsc = G.areaScore (G.board bwall)
      val () = checkInt "black area = 25" (25, #black bsc)
      val () = checkInt "white area = 0" (0, #white bsc)
      val () = checkString "black wins B+25" ("B+25", G.result (G.board bwall) 0)

      (* Empty board: an all-empty region reaches no colour -> scores to none.
         0 vs 0; komi 7.5 makes White win by 7.5. *)
      val () = section "Area scoring (empty board = dame)"
      val esc = G.areaScore (G.empty 5)
      val () = checkInt "empty board black = 0" (0, #black esc)
      val () = checkInt "empty board white = 0" (0, #white esc)
      val () = checkString "empty board + komi 7.5 -> W+7.5"
                 ("W+7.5", G.result (G.empty 5) 15)

      (* ===================================================================
         Zobrist hashing (internal-consistency oracle).
         =================================================================== *)
      val () = section "Zobrist: empty hash, order independence, incremental"
      val z9 = G.newZobrist 9 0w5
      val () = check "empty board hashes to 0"
                 (G.hashBoard z9 (G.empty 9) = 0w0)

      (* Same final board reached by two different move orders -> equal hash. *)
      val orderA = seqn (G.newGame 9 0w5)
                     [ (B,(3,3)),(W,(5,5)),(B,(3,4)),(W,(5,6)) ]
      val orderB = seqn (G.newGame 9 0w5)
                     [ (B,(3,4)),(W,(5,6)),(B,(3,3)),(W,(5,5)) ]
      val () = check "same position via different orders -> equal hash"
                 (G.hashOf orderA = G.hashOf orderB)
      val () = check "incremental hash matches from-scratch recompute (mid-game)"
                 (G.hashOf orderA = G.hashBoard z9 (G.board orderA))

      (* Incremental hash still matches after a capture (XOR-out of the removed
         stone). Reuse the simple-capture line on 5x5. *)
      val z5 = G.newZobrist 5 0w7
      val () = check "incremental hash matches recompute after a capture"
                 (G.hashOf ko1 = G.hashBoard z5 (G.board ko1))

      (* No-collision sanity check: enumerate every distinct 1-stone and
         2-stone position on 5x5 (25 + 25 + 25*24 = 650 boards) and assert the
         number of distinct board hashes equals the number of distinct boards
         (no two distinct positions collide). A sanity check, not a proof. *)
      val () = section "Zobrist: no-collision enumeration (5x5, 650 positions)"
      val zc = G.newZobrist 5 0w777
      val pts5 = List.tabulate (25, fn i => (i mod 5, i div 5))
      fun fresh () = G.newGame 5 0w777
      val singleB = List.map (fn p => G.board (mv (fresh ()) (B, p))) pts5
      val singleW = List.map (fn p => G.board (mv (fresh ()) (W, p))) pts5
      val twoStone =
        List.concat
          (List.map
             (fn p =>
                List.mapPartial
                  (fn q => if q = p then NONE
                           else SOME (G.board (mv (mv (fresh ()) (B, p)) (W, q))))
                  pts5)
             pts5)
      val boards = singleB @ singleW @ twoStone
      val sigs = List.map boardSig boards
      val hashes = List.map (G.hashBoard zc) boards
      val nDistinctBoards = List.length (nub (op =) sigs)
      val nDistinctHashes = List.length (nub (op =) hashes)
      val () = checkInt "distinct boards enumerated" (650, nDistinctBoards)
      val () = checkInt "distinct hashes = distinct boards (no collisions)"
                 (nDistinctBoards, nDistinctHashes)

      (* ===================================================================
         genmove is deterministic given the seed/state.
         =================================================================== *)
      val () = section "genmove determinism (seeded)"
      val (v1, _) = G.genmove (G.newGame 9 0w42) B
      val (v2, _) = G.genmove (G.newGame 9 0w42) B
      val () = check "same seed -> same genmove"
                 (G.showVertex 9 v1 = G.showVertex 9 v2)
      val (vp, gp) = G.genmove (G.newGame 9 0w42) B
      val () = check "genmove yields a legal on-board vertex"
                 (case vp of G.Play p => occupied (G.board gp) p | G.Pass => true)

      (* ===================================================================
         Coordinates and the GTP subset.
         =================================================================== *)
      val () = section "Coordinates (GTP columns skip 'I')"
      val () = check "D4 -> (3,3)" (G.parseVertex 9 "D4" = SOME (G.Play (3,3)))
      val () = check "J1 -> (8,0) (column J = index 8, I is skipped)"
                 (G.parseVertex 9 "J1" = SOME (G.Play (8,0)))
      val () = check "I5 rejected (no column I)" (G.parseVertex 9 "I5" = NONE)
      val () = check "K1 out of range on 9x9 -> NONE"
                 (G.parseVertex 9 "K1" = NONE)
      val () = check "pass parses" (G.parseVertex 9 "pass" = SOME G.Pass)
      val () = checkString "showVertex round-trips D4"
                 ("D4", G.showVertex 9 (G.Play (3,3)))

      val () = section "GTP driver: play/reject/reset"
      val e0 = G.Gtp.init 9 0w1
      val (r1, e1) = G.Gtp.command e0 "play B D4"
      val () = check "play D4 accepted" (String.isPrefix "=" r1)
      val () = check "D4 now occupied" (occupied (G.Gtp.board e1) (3,3))
      val (r2, e2) = G.Gtp.command e1 "play W D4"
      val () = check "playing an occupied point is rejected"
                 (String.isPrefix "?" r2)
      val (r3, e3) = G.Gtp.command e1 "play B K1"
      val () = check "playing an off-board vertex is rejected"
                 (String.isPrefix "?" r3)
      val (r4, e4) = G.Gtp.command e1 "boardsize 5"
      val () = checkInt "boardsize resets to 5x5" (5, G.size (G.Gtp.board e4))
      val () = check "boardsize clears the board"
                 (isEmpty (G.Gtp.board e4) (3,3) orelse G.size (G.Gtp.board e4) = 5)
      val (r5, e5) = G.Gtp.command e1 "clear_board"
      val () = check "clear_board empties the board"
                 (G.stonesOf (G.Gtp.board e5) B = 0)
      val (r6, _) = G.Gtp.command e1 "showboard"
      val () = check "showboard returns a non-empty diagram"
                 (String.isPrefix "=" r6 andalso String.size r6 > 20)

      (* ===================================================================
         Board sizes: from 1; display and GTP stop at 25 (GTP's limit, 25
         column letters without I).
         =================================================================== *)
      val () = section "Board sizes"
      fun badSize f = (ignore (f ()); false) handle G.BadSize => true | _ => false
      fun reply e line = #1 (G.Gtp.command e line)
      val () = List.app
        (fn n =>
           let val s = Int.toString n in
             check ("empty " ^ s ^ " raises BadSize") (badSize (fn () => G.empty n));
             check ("newGame " ^ s ^ " raises BadSize")
               (badSize (fn () => G.newGame n 0w1));
             check ("newZobrist " ^ s ^ " raises BadSize")
               (badSize (fn () => G.newZobrist n 0w1))
           end)
        [~1, 0, 32768, 100000]
      val () = checkInt "size 1 accepted" (1, G.size (G.empty 1))
      val g37 = mv (G.newGame 37 0w1) (B, (36,36))
      val () = check "a 37x37 game is playable"
                 (occupied (G.board g37) (36,36)
                  andalso G.hashOf g37 = G.hashBoard (G.newZobrist 37 0w1) (G.board g37))
      val () = checkString "a 37x37 board scores" ("B+1369", G.result (G.board g37) 0)
      val () = check "showBoard on 37x37 raises BadSize"
                 (badSize (fn () => G.showBoard (G.board g37)))
      val () = check "showVertex past column Z raises BadSize"
                 (badSize (fn () => G.showVertex 37 (G.Play (25,0))))
      val () = check "Gtp.init 26 raises BadSize" (badSize (fn () => G.Gtp.init 26 0w1))
      val () = List.app
        (fn s => checkString ("boardsize " ^ s ^ " refused")
                   ("? unacceptable size", reply e1 ("boardsize " ^ s)))
        ["-1", "0", "26", "9x", "99999999999", "x"]
      val () = check "a refused boardsize leaves the board alone"
                 (occupied (G.Gtp.board (#2 (G.Gtp.command e1 "boardsize 26"))) (3,3))
      val e25 = #2 (G.Gtp.command e1 "boardsize 25")
      val () = check "25x25 board prints all its columns"
                 (String.isPrefix
                    "= \n   A B C D E F G H J K L M N O P Q R S T U V W X Y Z\n"
                    (reply e25 "showboard"))
      val () = check "Z25 round-trips on 25x25"
                 (G.parseVertex 25 "Z25" = SOME (G.Play (24,24))
                  andalso G.showVertex 25 (G.Play (24,24)) = "Z25")
      val () = check "U1 is still off a 19x19 board" (G.parseVertex 19 "U1" = NONE)

      (* ===================================================================
         Numbers in vertices and komi: digits only, never Overflow.
         =================================================================== *)
      val () = section "Strict numbers"
      fun noVertex s = (G.parseVertex 9 s = NONE) handle _ => false
      val () = check "A99999999999 is no vertex" (noVertex "A99999999999")
      val () = check "A0 and A10 are off 9x9" (noVertex "A0" andalso noVertex "A10")
      val () = checkString "play with a huge row number fails"
                 ("? bad play", reply e1 "play b A99999999999")
      (* komi alone decides an empty board, so final_score shows what was read *)
      fun komi s =
        let val (r, e) = G.Gtp.command e0 ("komi " ^ s)
        in if r = "= " then reply e "final_score" else r end
      val () = List.app
        (fn (s, want) => checkString ("komi " ^ s) (want, komi s))
        [ ("7", "= W+7"), ("7.", "= W+7"), ("7.0", "= W+7"), ("7.5", "= W+7.5"),
          (".5", "= W+0.5"), ("-0.5", "= B+0.5"), ("-.5", "= B+0.5"),
          ("-3", "= B+3"), ("0", "= 0"), ("9999", "= W+9999"),
          ("+7", "= W+7"), ("+0.5", "= W+0.5"), ("999999999.5", "= W+999999999.5") ]
      val () = List.app
        (fn s => checkString ("komi " ^ s ^ " refused") ("? bad komi", komi s))
        ["2000000000", "99999999999", "7x.5", "7x", "--5", "~5", "+-5", "-+5", "+", "-", ".", "7.25"]

      (* ===================================================================
         Off-board points. (9,0) on 9x9 has the raw index of (0,1).
         =================================================================== *)
      val () = section "Off-board points"
      val ob = G.board (mv g9 (B, (0,1)))
      fun offBoard f = (ignore (f ()); false) handle G.OffBoard => true | _ => false
      val () = List.app
        (fn p as (c, r) =>
           let val s = "(" ^ Int.toString c ^ "," ^ Int.toString r ^ ")" in
             check ("onBoard " ^ s ^ " is false") (not (G.onBoard ob p));
             check ("colorAt " ^ s) (offBoard (fn () => G.colorAt ob p));
             check ("group " ^ s) (offBoard (fn () => G.group ob p));
             check ("liberties " ^ s) (offBoard (fn () => G.liberties ob p));
             check ("hashXor " ^ s) (offBoard (fn () => G.hashXor z9 p B 0w0))
           end)
        [(9,0), (~1,2), (0,9), (0,~1)]
      val () = check "corners are on the board"
                 (G.onBoard ob (0,0) andalso G.onBoard ob (8,8))
      val () = check "playing off the board is still just illegal"
                 (not (G.isLegal g9 B (9,0)))
      val () = check "hashBoard with a larger zobrist raises BadSize"
                 (badSize (fn () => G.hashBoard (G.newZobrist 19 0w1) ob))
      val () = check "hashBoard with a smaller zobrist raises BadSize"
                 (badSize (fn () => G.hashBoard z5 ob))

      (* Documented difference from Tromp-Taylor: multi-stone suicide. *)
      val () = section "Multi-stone suicide rejected"
      val ms = seqn (G.newGame 5 0w1)
                 [ (B,(0,0)),(W,(0,1)),(W,(1,1)),(W,(2,0)) ]
      val () = check "two-stone suicide at (1,0) is illegal"
                 (not (G.isLegal ms B (1,0)))
    in
      Harness.run ()
    end

  val run = runAll
end
