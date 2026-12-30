(* countmin.sml - Count-Min Sketch.

   Internally a `depth`-by-`width` LargeInt array-of-arrays. `depth` independent
   hash functions are derived from one FNV-1a-style string hash combined with
   `depth` distinct integer salts (mixed in before hashing) and a final
   mixing step, so hashing an
   item under row `r` is unrelated (in practice) to hashing it under row
   `r'`. All hashing is done over `Word` to stay within a fixed bit width on
   both MLton (32-bit default `int`, but `Word.word` is at least 32 bits) and
   Poly/ML (63-bit default `int`); reducing to a column index goes through
   `Word.mod`, never signed `Int` arithmetic, so results are identical on
   both compilers. *)

structure Countmin :> COUNTMIN =
struct

  type t = { width : int, depth : int, rows : LargeInt.int array array,
             total : LargeInt.int }

  fun width ({ width = w, ... } : t) = w
  fun depth ({ depth = d, ... } : t) = d
  fun totalCountLarge ({ total, ... } : t) = total
  fun totalCount t = LargeInt.toInt (totalCountLarge t)

  (* FNV-1a 32-bit constants, computed on Word.word (>= 32 bits on both
     compilers; we mask to 32 bits explicitly so the arithmetic is
     bit-width-independent). *)
  val fnvPrime : Word.word = 0w16777619
  val fnvOffset : Word.word = 0wx811c9dc5
  val mask32 : Word.word = 0wxFFFFFFFF

  fun fnv1a (salt : Word.word) (s : string) : Word.word =
    let
      val h0 = Word.andb (Word.xorb (fnvOffset, salt), mask32)
      fun step (c, h) =
        let
          val h1 = Word.andb (Word.xorb (h, Word.fromInt (ord c)), mask32)
        in
          Word.andb (h1 * fnvPrime, mask32)
        end
    in
      CharVector.foldl step h0 s
    end

  (* MurmurHash3's 32-bit finaliser. The low k bits of an FNV-1a state depend
     only on the low k bits of the salt and of each byte, so without this a
     power-of-two width would ignore the high bits of every character. *)
  fun fmix32 (h : Word.word) : Word.word =
    let
      fun shift (x, n) = Word.xorb (x, Word.>> (x, n))
      fun mul (x, k) = Word.andb (x * k, mask32)
    in
      shift (mul (shift (mul (shift (h, 0w16), 0wx85ebca6b), 0w13), 0wxc2b2ae35), 0w16)
    end

  (* column for item under row r, given sketch width w. A distinct additive
     salt per row (r * a large odd constant, offset by 1) decorrelates the
     rows' hash functions while staying entirely deterministic. *)
  fun columnOf (w : int) (r : int) (s : string) : int =
    let
      val salt : Word.word = Word.fromInt r * 0w2654435761 + 0w1
      val h = fmix32 (fnv1a salt s)
    in
      Word.toIntX (Word.mod (h, Word.fromInt w))
    end

  fun empty { width = w, depth = d } =
    if w <= 0 orelse d <= 0 then raise Subscript
    else { width = w, depth = d,
           rows = Array.tabulate (d, fn _ => Array.array (w, 0 : LargeInt.int)),
           total = 0 : LargeInt.int }

  fun addNLarge (t as { width = w, depth = d, rows, total } : t) item n =
    if n < 0 then raise Fail "Countmin.addN: negative increment"
    else if n = 0 then t
    else
      let
        val rows' =
          Array.tabulate (d, fn r =>
            let
              val row = Array.sub (rows, r)
              val row' = Array.tabulate (w, fn i => Array.sub (row, i))
              val c = columnOf w r item
            in
              Array.update (row', c, Array.sub (row', c) + n);
              row'
            end)
      in
        { width = w, depth = d, rows = rows', total = total + n }
      end

  fun addN t item n = addNLarge t item (LargeInt.fromInt n)

  fun add t item = addN t item 1

  fun estimateLarge ({ width = w, depth = d, rows, ... } : t) item =
    let
      fun go (r, best) =
        if r >= d then best
        else
          let
            val c = columnOf w r item
            val v = Array.sub (Array.sub (rows, r), c)
          in
            go (r + 1, LargeInt.min (best, v))
          end
    in
      if d = 0 then 0 else go (1, Array.sub (Array.sub (rows, 0), columnOf w 0 item))
    end

  fun estimate t item = LargeInt.toInt (estimateLarge t item)

end
