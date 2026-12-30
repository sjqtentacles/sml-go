(* go.sml

   Go engine (Tromp-Taylor rules, except that suicide is illegal). Assembles
   the board primitives (GoBoard) and the Zobrist hasher (GoZobrist) into the
   sealed public structure `Go :> GO`: move legality (captures, suicide, positional superko), area scoring, a
   seeded genmove, coordinate parsing/printing and a small GTP driver.

   Pure and deterministic: the only source of randomness is the vendored
   SplitMix64 PRNG, seeded from an explicit Word64 value. Board coordinates and
   counts are plain `int` (safe within 32-bit for every tested size); all hash
   arithmetic is Word64. No reals anywhere -- komi is carried in half-points. *)

structure Go :> GO =
struct
  open GoBoard                         (* color, opp, point, board, size, ... *)
  structure R = Prng.SplitMix64

  datatype vertex = Pass | Play of point

  (* ---- Zobrist re-exports ---- *)
  type zobrist = GoZobrist.zobrist
  val newZobrist = GoZobrist.make
  fun hashBoard z b = GoZobrist.hash z b
  fun hashXor z p color h = GoZobrist.xorStone z (p, color) h

  (* ---- move resolution (captures + suicide) ---- *)

  (* Place a stone of `color` at empty in-bounds `p`, then remove every
     adjacent enemy group left with no liberties. Returns the resulting board
     and the list of captured points. (Tromp-Taylor: captures resolve first.) *)
  fun resolve (b : board) color p =
    let
      val n = size b
      val en = colorCode (opp color)
      val b1 = setCell b p (colorCode color)
      val enemyNbrs = List.filter (fn m => codeAt b1 m = en) (neighbors n p)
      fun capLoop ([], acc, cap) = (acc, cap)
        | capLoop (m :: ms, acc, cap) =
            if codeAt acc m = en andalso liberties acc m = 0
            then let val grp = group acc m
                 in capLoop (ms, clearPoints acc grp, grp @ cap) end
            else capLoop (ms, acc, cap)
    in
      capLoop (enemyNbrs, b1, [])
    end

  (* SOME (board', captured) if the placement is on-board, empty and not
     suicide; NONE otherwise. Suicide is judged AFTER captures. *)
  fun tryPlay (b : board) color p =
    if not (inBounds (size b) p) orelse codeAt b p <> 0 then NONE
    else
      let val (b2, captured) = resolve b color p
      in if liberties b2 p = 0 then NONE else SOME (b2, captured) end

  (* ---- game state ---- *)

  type game =
    { board   : board,
      toMove  : color,
      hash    : Word64.word,          (* incremental hash of `board` *)
      history : Word64.word list,     (* every prior position (incl. empty) *)
      zob     : zobrist,
      rng     : R.state }

  fun newGame n (seed : Word64.word) : game =
    { board = empty n, toMove = Black, hash = 0w0, history = [0w0],
      zob = newZobrist n seed, rng = R.seed seed }

  fun board (g : game) = #board g
  fun toMove (g : game) = #toMove g
  fun hashOf (g : game) = #hash g

  fun play (g : game) color p =
    case tryPlay (#board g) color p of
        NONE => NONE
      | SOME (b', captured) =>
          let
            val h1 = hashXor (#zob g) p color (#hash g)
            val h2 = List.foldl
                       (fn (q, h) => hashXor (#zob g) q (opp color) h)
                       h1 captured
          in
            (* positional superko: reject if this position occurred before *)
            if List.exists (fn x => x = h2) (#history g) then NONE
            else SOME { board = b', toMove = opp color, hash = h2,
                        history = h2 :: #history g, zob = #zob g, rng = #rng g }
          end

  fun isLegal g color p = Option.isSome (play g color p)

  fun playPass (g : game) color : game =
    { board = #board g, toMove = opp color, hash = #hash g,
      history = #history g, zob = #zob g, rng = #rng g }

  fun legalMoves (g : game) color =
    let
      val n = size (#board g)
      val pts = List.tabulate (n * n, fn i => (i mod n, i div n))
    in
      List.filter
        (fn p => codeAt (#board g) p = 0 andalso isLegal g color p) pts
    end

  fun genmove (g : game) color =
    case legalMoves g color of
        [] => (Pass, playPass g color)
      | moves =>
          let
            val (i, rng') = R.intRange (0, List.length moves - 1) (#rng g)
            val p = List.nth (moves, i)
            val g1 = valOf (play g color p)
            val g2 = { board = #board g1, toMove = #toMove g1, hash = #hash g1,
                       history = #history g1, zob = #zob g1, rng = rng' }
          in
            (Play p, g2)
          end

  (* ---- Tromp-Taylor area scoring ---- *)

  fun areaScore (b as { size = n, cells } : board) =
    let
      val total = n * n
      val visited = Array.array (total, false)
      fun codeP p = Vector.sub (cells, idx n p)
      val blackStones =
        Vector.foldl (fn (c, a) => if c = 1 then a + 1 else a) 0 cells
      val whiteStones =
        Vector.foldl (fn (c, a) => if c = 2 then a + 1 else a) 0 cells
      (* Flood one empty region from `start`; returns (size, touchesBlack,
         touchesWhite). A region scores to a colour iff it touches only that
         colour (dame -- bordering both, or an empty board -- scores to none). *)
      fun flood start =
        let
          fun go ([], sz, tb, tw) = (sz, tb, tw)
            | go (p :: ps, sz, tb, tw) =
                let val i = idx n p in
                  if Array.sub (visited, i) then go (ps, sz, tb, tw)
                  else
                    let
                      val () = Array.update (visited, i, true)
                      val nb = neighbors n p
                      val emptyNbrs =
                        List.filter
                          (fn q => codeP q = 0
                                   andalso not (Array.sub (visited, idx n q))) nb
                      val tb' = tb orelse List.exists (fn q => codeP q = 1) nb
                      val tw' = tw orelse List.exists (fn q => codeP q = 2) nb
                    in go (emptyNbrs @ ps, sz + 1, tb', tw') end
                end
        in go ([start], 0, false, false) end
      fun loop (i, bT, wT) =
        if i >= total then (bT, wT)
        else
          let val p = (i mod n, i div n) in
            if Vector.sub (cells, i) = 0 andalso not (Array.sub (visited, i))
            then
              let
                val (sz, tb, tw) = flood p
                val bT' = if tb andalso not tw then bT + sz else bT
                val wT' = if tw andalso not tb then wT + sz else wT
              in loop (i + 1, bT', wT') end
            else loop (i + 1, bT, wT)
          end
      val (bTerr, wTerr) = loop (0, 0, 0)
    in
      { black = blackStones + bTerr, white = whiteStones + wTerr }
    end

  (* format a non-negative half-point count as "N" or "N.5" (no reals) *)
  fun fmtHalf h = Int.toString (h div 2) ^ (if h mod 2 = 1 then ".5" else "")

  fun result b komi2 =
    let
      val { black, white } = areaScore b
      val m = black * 2 - (white * 2 + komi2)   (* margin, in half-points *)
    in
      if m > 0 then "B+" ^ fmtHalf m
      else if m < 0 then "W+" ^ fmtHalf (~m)
      else "0"
    end

  (* ---- coordinates / display ---- *)

  val letters = "ABCDEFGHJKLMNOPQRSTUVWXYZ"   (* GTP columns skip 'I' *)
  val maxNamed = String.size letters             (* 25, also GTP's largest board *)
  fun colLetter c = if c >= maxNamed then raise BadSize else String.sub (letters, c)
  fun letterCol ch =
    let
      val u = Char.toUpper ch
      fun find i =
        if i >= String.size letters then NONE
        else if String.sub (letters, i) = u then SOME i
        else find (i + 1)
    in find 0 end

  fun showVertex _ Pass = "pass"
    | showVertex _ (Play (c, r)) = String.str (colLetter c) ^ Int.toString (r + 1)

  (* Digits only, at most 9 of them (so twice it fits any int); NONE otherwise. *)
  fun parseNat s =
    if s <> "" andalso String.size s <= 9 andalso CharVector.all Char.isDigit s
    then Int.fromString s else NONE

  fun parseVertex n s =
    if String.map Char.toLower s = "pass" then SOME Pass
    else if String.size s < 2 then NONE
    else
      case letterCol (String.sub (s, 0)) of
          NONE => NONE
        | SOME c =>
            case parseNat (String.extract (s, 1, NONE)) of
                SOME row =>
                  if c < n andalso row >= 1 andalso row <= n
                  then SOME (Play (c, row - 1)) else NONE
              | NONE => NONE

  fun showBoard (b as { size = n, cells } : board) =
    let
      fun cellChar p =
        case colorAt b p of SOME Black => "X" | SOME White => "O" | NONE => "."
      val hdr =
        "   " ^ String.concatWith " "
                  (List.tabulate (n, fn c => String.str (colLetter c))) ^ "\n"
      fun rowStr r =
        let
          val lab = StringCvt.padLeft #" " 2 (Int.toString (r + 1))
          val row = String.concatWith " "
                      (List.tabulate (n, fn c => cellChar (c, r)))
        in lab ^ " " ^ row ^ " " ^ lab ^ "\n" end
      val body = String.concat (List.tabulate (n, fn i => rowStr (n - 1 - i)))
    in hdr ^ body ^ hdr end

  (* ---- GTP subset ---- *)

  structure Gtp =
  struct
    type engine = { game : game, seed : Word64.word, komi2 : int }

    fun init n seed =
      if n > maxNamed then raise BadSize
      else { game = newGame n seed, seed = seed, komi2 = 0 }
    fun board (e : engine) = #board (#game e)

    fun tokens s =
      String.tokens
        (fn c => c = #" " orelse c = #"\t" orelse c = #"\r" orelse c = #"\n") s

    fun parseColor s =
      case String.map Char.toLower s of
          "b" => SOME Black
        | "black" => SOME Black
        | "w" => SOME White
        | "white" => SOME White
        | _ => NONE

    (* "7.5" -> 15, "7"/"7."/"7.0" -> 14, ".5" -> 1, "-0.5" -> ~1 (all in
       half-points) *)
    fun parseKomi s =
      let
        val (sgn, s1) =
          if String.size s > 0 andalso String.sub (s, 0) = #"-"
          then (~1, String.extract (s, 1, NONE))
          else if String.size s > 0 andalso String.sub (s, 0) = #"+"
          then (1, String.extract (s, 1, NONE)) else (1, s)
        fun whole w = Option.map (fn v => 2 * v) (parseNat w)
      in
        case String.fields (fn c => c = #".") s1 of
            [w] => Option.map (fn h => sgn * h) (whole w)
          | [w, "0"] => Option.map (fn h => sgn * h) (whole w)
          | [w, ""]  => Option.map (fn h => sgn * h) (whole w)
          | ["", "5"] => SOME sgn
          | [w, "5"] => Option.map (fn h => sgn * (h + 1)) (whole w)
          | _ => NONE
      end

    fun withGame (e : engine) g = { game = g, seed = #seed e, komi2 = #komi2 e }
    fun ok (e, msg) = ("= " ^ msg, e)
    fun err (e, msg) = ("? " ^ msg, e)

    fun command (e : engine) line =
      case tokens line of
          [] => ok (e, "")
        | cmd :: args =>
            (case (String.map Char.toLower cmd, args) of
                 ("boardsize", [nstr]) =>
                   (case parseNat nstr of
                        SOME n =>
                          (ok ({ game = #game (init n (#seed e)), seed = #seed e,
                                 komi2 = #komi2 e }, "")
                           handle BadSize => err (e, "unacceptable size"))
                      | NONE => err (e, "unacceptable size"))
               | ("clear_board", _) =>
                   ok ({ game = newGame (size (board e)) (#seed e),
                         seed = #seed e, komi2 = #komi2 e }, "")
               | ("komi", [k]) =>
                   (case parseKomi k of
                        SOME k2 => ok ({ game = #game e, seed = #seed e,
                                         komi2 = k2 }, "")
                      | NONE => err (e, "bad komi"))
               | ("play", [cstr, vstr]) =>
                   (case (parseColor cstr, parseVertex (size (board e)) vstr) of
                        (SOME col, SOME Pass) =>
                          ok (withGame e (playPass (#game e) col), "")
                      | (SOME col, SOME (Play p)) =>
                          (case play (#game e) col p of
                               SOME g' => ok (withGame e g', "")
                             | NONE => err (e, "illegal move"))
                      | _ => err (e, "bad play"))
               | ("genmove", [cstr]) =>
                   (case parseColor cstr of
                        SOME col =>
                          let val (v, g') = genmove (#game e) col
                          in ok (withGame e g', showVertex (size (board e)) v) end
                      | NONE => err (e, "bad color"))
               | ("showboard", _) => ok (e, "\n" ^ showBoard (board e))
               | ("final_score", _) => ok (e, result (board e) (#komi2 e))
               | _ => err (e, "unknown command"))
  end
end
