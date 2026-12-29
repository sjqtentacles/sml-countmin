(* countmin.sig

   Count-Min Sketch (Cormode & Muthukrishnan, 2005) for approximate
   frequency counting of string items in a stream, in pure Standard ML.

   A sketch is a `depth`-by-`width` 2D array of integer counters. Each of the
   `depth` rows has an independent hash function that maps an item to one of
   `width` columns. `add` increments the corresponding counter in every row;
   `estimate` returns the MINIMUM counter across all rows.

   This gives a one-sided error guarantee: `estimate t item >= trueCount item`
   always holds (the sketch never underestimates), because every row's
   counter for an item's column is only ever incremented -- by that item
   itself or by OTHER items that happen to collide into the same column.
   Hash collisions only ever add to a counter, never subtract, so the minimum
   across rows is always >= the true count. Increasing `width`/`depth`
   shrinks the (probabilistic) overestimation error but never sacrifices the
   never-underestimate property.

   Deterministic and dependency-free: the `depth` hash functions are built
   from a single internal FNV-1a-style string hash combined with `depth`
   distinct integer salts and a final mixing step, so the same inputs always produce the same
   sketch/estimates under MLton and Poly/ML. No FFI, threads, clock, or
   environment-drawn randomness. *)

signature COUNTMIN =
sig
  type t

  (* empty {width, depth}: a fresh all-zero sketch with `depth` rows of
     `width` counters each. Both must be positive; raises Subscript if not. *)
  val empty : {width : int, depth : int} -> t

  val width : t -> int
  val depth : t -> int

  (* add t item: increment item's counters by 1 in every row. *)
  val add : t -> string -> t

  (* addN t item n: increment item's counters by n in every row.
     Raises Fail if n < 0 (counters are non-negative frequencies). *)
  val addN : t -> string -> int -> t

  (* estimate t item: the minimum counter for item across all rows.
     Never less than the true count of `item` added so far via add/addN. *)
  val estimate : t -> string -> int

  (* total number of increments (sum of all addN weights) recorded. *)
  val totalCount : t -> int

  (* Counters and the total are unbounded: adding never overflows. `estimate`
     and `totalCount` raise Overflow when their result does not fit in an
     `int`; these versions never do. *)
  val addNLarge       : t -> string -> LargeInt.int -> t
  val estimateLarge   : t -> string -> LargeInt.int
  val totalCountLarge : t -> LargeInt.int
end
