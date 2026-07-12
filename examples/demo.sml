(* demo.sml - drive a short scripted game through the GTP subset and print the
   board and the Tromp-Taylor area score. Fully deterministic: a fixed seed
   feeds both the Zobrist table and the seeded `genmove`, so the output is
   identical on every run and under both MLton and Poly/ML. *)

structure G = Go

val seed : Word64.word = 0wx2540BE400   (* fixed seed *)

(* Run a list of GTP command lines against one engine, echoing each command
   and its response. *)
fun run e [] = e
  | run e (cmd :: rest) =
      let
        val (resp, e') = G.Gtp.command e cmd
      in
        print ("> " ^ cmd ^ "\n" ^ resp ^ "\n");
        run e' rest
      end

val () = print "sml-go: a scripted GTP session on 5x5 (Tromp-Taylor rules)\n\n"

val e0 = G.Gtp.init 5 seed

(* A short game: black builds the left, white the right; two seeded genmoves
   fill in points; then we show the board and the final area score. *)
val script =
  [ "komi 0.5",
    "play B B2",
    "play W D2",
    "play B B3",
    "play W D3",
    "play B B4",
    "play W D4",
    "play B C1",
    "play W C5",
    "genmove B",
    "genmove W",
    "showboard",
    "final_score" ]

val _ = run e0 script
