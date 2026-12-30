(* Tests for sml-countmin: Count-Min Sketch approximate frequency counting.
   Reference "true counts" are tallied by hand / with plain association
   lists, never by a third-party numeric vector -- this is a probabilistic
   sketch, so what we can test deterministically is:
     (a) structural invariants (empty sketch, never-underestimate),
     (b) EXACT agreement with a wide/deep sketch on a handful of items
         (collisions astronomically unlikely at width=2000, depth=5), and
     (c) the never-underestimate bound holding under a deliberately narrow
         sketch with many distinct items, where overestimation is expected. *)

structure Tests =
struct
  open Harness
  structure C = Countmin

  fun naiveCount items target =
    List.foldl (fn (x, acc) => if x = target then acc + 1 else acc) 0 items

  fun runAll () =
    let
      (* ------------------- (a) structural ------------------- *)
      val () = section "empty sketch"
      val e = C.empty {width = 100, depth = 4}
      val () = checkInt "width" (100, C.width e)
      val () = checkInt "depth" (4, C.depth e)
      val () = checkInt "estimate on empty sketch is 0 (x)" (0, C.estimate e "x")
      val () = checkInt "estimate on empty sketch is 0 (y)" (0, C.estimate e "y")
      val () = checkInt "estimate on empty sketch is 0 (empty string)" (0, C.estimate e "")
      val () = checkInt "totalCount on empty sketch is 0" (0, C.totalCount e)

      val () = section "never-underestimate: single add"
      val items1 = ["alpha", "beta", "gamma", "delta", "epsilon", "zeta", "eta", "theta"]
      val t1 =
        List.foldl (fn (x, t) => C.add t x) (C.empty {width = 50, depth = 3}) items1
      val () =
        List.app
          (fn x => check ("estimate " ^ x ^ " >= 1 after one add")
                          (C.estimate t1 x >= 1))
          items1
      val () = checkInt "totalCount after 8 single adds" (8, C.totalCount t1)

      val () = section "never-underestimate: repeated adds, small sketch"
      (* Deliberately tiny sketch: heavy collisions expected, so only the
         one-sided bound is checked (estimate >= true count), not equality. *)
      val small = C.empty {width = 3, depth = 2}
      val stream =
        ["a","b","a","c","a","b","d","a","e","b","a","c","f","a","b","g","a","h"]
      val tSmall = List.foldl (fn (x, t) => C.add t x) small stream
      val distinctSmall = ["a","b","c","d","e","f","g","h"]
      val () =
        List.app
          (fn x =>
             check ("small-sketch estimate(" ^ x ^ ") >= true count")
                   (C.estimate tSmall x >= naiveCount stream x))
          distinctSmall
      val () = checkInt "totalCount matches stream length"
                 (length stream, C.totalCount tSmall)

      (* ------------------- (b) exact agreement, wide/deep sketch --- *)
      val () = section "exact agreement: wide/deep sketch, few items"
      val wide = C.empty {width = 2000, depth = 5}
      (* item -> count added, chosen distinct with varied multiplicities *)
      val plan = [("apple", 7), ("banana", 3), ("cherry", 1),
                  ("date", 42), ("elderberry", 0), ("fig", 15)]
      val tWide =
        List.foldl (fn ((x, n), t) => C.addN t x n) wide plan
      val () =
        List.app
          (fn (x, n) => checkInt ("exact estimate(" ^ x ^ ")") (n, C.estimate tWide x))
          plan
      val () = checkInt "estimate on never-added item is 0"
                 (0, C.estimate tWide "grape")
      val () = checkInt "totalCount = sum of plan"
                 (List.foldl (fn ((_, n), acc) => acc + n) 0 plan, C.totalCount tWide)

      (* ------------------- (c) narrow sketch, many distinct items --- *)
      val () = section "never-underestimate: narrow sketch, many distinct items"
      val many = List.tabulate (200, fn i => "item" ^ Int.toString i)
      (* give every third item extra weight so counts aren't uniformly 1 *)
      val weighted =
        List.map (fn (i, x) => (x, if i mod 3 = 0 then 5 else 1))
                  (ListPair.zip (List.tabulate (200, fn i => i), many))
      val narrow = C.empty {width = 8, depth = 3}
      val tNarrow = List.foldl (fn ((x, n), t) => C.addN t x n) narrow weighted
      val () =
        check "narrow-sketch: estimate >= true weight for all 200 items"
          (List.all (fn (x, n) => C.estimate tNarrow x >= n) weighted)
      val () = check "narrow-sketch: some estimates are strictly inflated (collisions expected)"
                 (List.exists (fn (x, n) => C.estimate tNarrow x > n) weighted)
      val () = checkInt "totalCount = sum of weights"
                 (List.foldl (fn ((_, n), acc) => acc + n) 0 weighted, C.totalCount tNarrow)

      (* ------------------- addN edge cases --------------------- *)
      val () = section "addN edge cases"
      val () = checkInt "addN with 0 leaves estimate unchanged"
                 (C.estimate tWide "apple", C.estimate (C.addN tWide "apple" 0) "apple")
      val () = checkRaises "addN with negative n raises"
                 (fn () => C.addN wide "x" ~1)

      (* ------------------- construction edge cases -------------- *)
      val () = section "construction edge cases"
      val () = checkRaises "empty with width 0 raises" (fn () => C.empty {width = 0, depth = 1})
      val () = checkRaises "empty with depth 0 raises" (fn () => C.empty {width = 1, depth = 0})
      val () = checkRaises "empty with negative width raises" (fn () => C.empty {width = ~1, depth = 1})

      (* ------------------- row hashes ----------------------------- *)
      val () = section "row hashes use every bit of the key"
      fun after w d x = C.addN (C.empty {width = w, depth = d}) x 5
      (* "ABC" and "abc" differ only in bit 5, the high end of a column index *)
      val () = checkInt "ABC does not count as abc (width 32)"
                 (0, C.estimate (after 32 5 "ABC") "abc")
      val () = checkInt "ABC does not count as abc (width 16)"
                 (0, C.estimate (after 16 5 "ABC") "abc")
      val () = checkInt "ABC still counted (width 32)"
                 (5, C.estimate (after 32 5 "ABC") "ABC")
      (* how many of 300 keys share a column with "probe" in every row? *)
      fun sameColumns w d =
        let val t = after w d "probe"
        in List.length (List.filter (fn i => C.estimate t ("item" ^ Int.toString i) > 0)
                                    (List.tabulate (300, fn i => i)))
        end
      val () = checkInt "eight rows of width 4 are eight different functions"
                 (0, sameColumns 4 8)
      val () = check "one row of width 4 catches about a quarter"
                 (let val n = sameColumns 4 1 in n > 50 andalso n < 100 end)

      (* ------------------- large counts --------------------------- *)
      val () = section "counts beyond a 32-bit int"
      val big = 1073741824   (* 2^30 *)
      fun showL n = LargeInt.toString n
      val e2 = C.empty {width = 2000, depth = 5}
      val t31 = C.addN (C.addN e2 "a" big) "b" big
      val () = checkString "total 2^31" ("2147483648", showL (C.totalCountLarge t31))
      val () = checkInt "each count still an int" (big, C.estimate t31 "b")
      val t31a = C.addN t31 "a" big
      val () = checkString "one count of 2^31"
                 ("2147483648", showL (C.estimateLarge t31a "a"))
      val p62 = LargeInt.fromInt big * LargeInt.fromInt big * 4
      val t63 = C.addNLarge (C.addNLarge e2 "a" (p62 - 1)) "a" p62
      val () = checkString "count of 2^63 - 1"
                 ("9223372036854775807", showL (C.estimateLarge t63 "a"))
      val t63' = C.add t63 "a"
      val () = checkString "count of 2^63"
                 ("9223372036854775808", showL (C.estimateLarge t63' "a"))
      val () = checkString "total of 2^63"
                 ("9223372036854775808", showL (C.totalCountLarge t63'))
      fun overflows f = (ignore (f ()); false) handle Overflow => true
      val () = check "estimate raises Overflow when it does not fit"
                 (overflows (fn () => C.estimate t63' "a"))
      val () = check "totalCount raises Overflow when it does not fit"
                 (overflows (fn () => C.totalCount t63'))
      val () = checkRaises "addNLarge with negative n raises"
                 (fn () => C.addNLarge e2 "x" ~1)
    in
      Harness.run ()
    end

  val run = runAll
end
