(* demo.sml - Count-Min Sketch walkthrough: a wide/deep sketch over a small
   word-frequency stream (exact agreement expected), followed by the same
   items pushed through a deliberately narrow sketch to show overestimation
   while the never-underestimate guarantee still holds. Deterministic:
   identical output on every run and both compilers. *)

structure C = Countmin

fun pad w s = if String.size s >= w then s
              else s ^ String.implode (List.tabulate (w - String.size s, fn _ => #" "))

val stream =
  ["the","quick","brown","fox","the","lazy","dog","the","fox","runs",
   "the","dog","barks","the","quick","fox"]

fun trueCount xs target = List.foldl (fn (x, acc) => if x = target then acc + 1 else acc) 0 xs

val words = ["the", "fox", "dog", "quick", "runs", "barks", "lazy", "cat"]

val () = print "Count-Min Sketch over a 16-word stream:\n\n"

val () = print "wide/deep sketch (width=2000, depth=5) -- exact agreement expected:\n"
val wide = List.foldl (fn (x, t) => C.add t x) (C.empty {width = 2000, depth = 5}) stream
val () =
  List.app
    (fn w => print ("  " ^ pad 8 w ^ " true=" ^ Int.toString (trueCount stream w)
                    ^ "  estimate=" ^ Int.toString (C.estimate wide w) ^ "\n"))
    words

val () = print "\nnarrow sketch (width=3, depth=2) -- overestimation from collisions expected:\n"
val narrow = List.foldl (fn (x, t) => C.add t x) (C.empty {width = 3, depth = 2}) stream
val () =
  List.app
    (fn w => print ("  " ^ pad 8 w ^ " true=" ^ Int.toString (trueCount stream w)
                    ^ "  estimate=" ^ Int.toString (C.estimate narrow w) ^ "\n"))
    words

val () = print ("\ntotalCount (wide)   = " ^ Int.toString (C.totalCount wide) ^ "\n")
val () = print ("totalCount (narrow) = " ^ Int.toString (C.totalCount narrow) ^ "\n")
