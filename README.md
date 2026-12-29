# sml-countmin

[![CI](https://github.com/sjqtentacles/sml-countmin/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-countmin/actions/workflows/ci.yml)

A Count-Min Sketch (Cormode & Muthukrishnan, 2005) for approximate
frequency counting of string items over a stream, in pure Standard ML.

A sketch is a `depth`-by-`width` grid of integer counters. Each row has an
independent hash function mapping an item to one of `width` columns; `add`
increments an item's counter in every row, and `estimate` returns the
**minimum** counter across all rows. This gives a one-sided error guarantee:
`estimate` never underestimates the true count, because hash collisions can
only inflate a counter (by folding in another item's increments), never
deflate it. Larger `width`/`depth` shrinks the (probabilistic) overestimation
error at the cost of more memory; the never-underestimate property holds
regardless of size.

No dependencies, no FFI, no threads, no clock, no environment-drawn
randomness: the `depth` hash functions are derived deterministically from a
single internal FNV-1a-style string hash combined with `depth` distinct
integer salts and a final mixing step, so the same inputs always produce the same sketch and the same
estimates under **MLton** and **Poly/ML**.

## API

```sml
signature COUNTMIN =
sig
  type t

  val empty : {width : int, depth : int} -> t  (* raises Subscript if either <= 0 *)

  val width : t -> int
  val depth : t -> int

  val add      : t -> string -> t              (* increment by 1 in every row *)
  val addN     : t -> string -> int -> t        (* increment by n; raises Fail if n < 0 *)
  val estimate : t -> string -> int             (* min counter across all rows *)
  val totalCount : t -> int                     (* sum of all increments recorded *)

  (* counters are unbounded; estimate/totalCount raise Overflow if their
     result does not fit in an int, these never do *)
  val addNLarge       : t -> string -> LargeInt.int -> t
  val estimateLarge   : t -> string -> LargeInt.int
  val totalCountLarge : t -> LargeInt.int
end
```

## Example

```sml
val t = List.foldl (fn (x, t) => Countmin.add t x) (Countmin.empty {width = 2000, depth = 5})
                    ["the","quick","brown","fox","the","fox"]
val 2 = Countmin.estimate t "the"
val 2 = Countmin.estimate t "fox"
val 0 = Countmin.estimate t "cat"   (* never added *)
```

Running [`examples/demo.sml`](examples/demo.sml) with `make example` prints:

```
Count-Min Sketch over a 16-word stream:

wide/deep sketch (width=2000, depth=5) -- exact agreement expected:
  the      true=5  estimate=5
  fox      true=3  estimate=3
  dog      true=2  estimate=2
  quick    true=2  estimate=2
  runs     true=1  estimate=1
  barks    true=1  estimate=1
  lazy     true=1  estimate=1
  cat      true=0  estimate=0

narrow sketch (width=3, depth=2) -- overestimation from collisions expected:
  the      true=5  estimate=9
  fox      true=3  estimate=6
  dog      true=2  estimate=3
  quick    true=2  estimate=9
  runs     true=1  estimate=9
  barks    true=1  estimate=9
  lazy     true=1  estimate=3
  cat      true=0  estimate=1

totalCount (wide)   = 16
totalCount (narrow) = 16
```

Note every `estimate` line satisfies `estimate >= true` in both sections;
only the narrow sketch shows inflation, exactly as the theory predicts.

## Accuracy

Count-Min Sketch's classic guarantee: with `width = ceil(e / epsilon)` and
`depth = ceil(ln(1 / delta))`, estimates satisfy
`true <= estimate <= true + epsilon * N` with probability `>= 1 - delta`,
where `N` is the total of all increments (`totalCount`). Two properties are
exercised directly by the test suite rather than a numeric error bound:

- **Never-underestimate** (unconditional, not probabilistic): `estimate t x
  >= trueCount x` holds for *every* sketch size, tested both on a handful of
  items with a generous sketch and on 200 distinct items crammed into a
  deliberately narrow one.
- **Exact agreement** at generous width/depth: with `width = 2000, depth =
  5` and only a handful of distinct items, the probability of any hash
  collision among them is astronomically small, so `estimate` matches the
  true count exactly -- this is used as a strong deterministic regression
  test rather than a statistical one.

## Build & test

Requires [MLton](http://mlton.org/) and/or [Poly/ML](https://polyml.org/).

```sh
make test        # build + run the suite under MLton
make test-poly   # run the suite under Poly/ML
make all-tests   # both
make example     # build + run the demo
make clean
```

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-countmin
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-countmin/countmin.mlb` from your
own `.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild`
(Poly/ML).

## Layout

```
sml.pkg                                       smlpkg manifest
Makefile                                      MLton + Poly/ML targets
.github/workflows/ci.yml                      CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-countmin/
  countmin.sig   COUNTMIN signature
  countmin.sml   sketch implementation
  sources.mlb    ordered source list
  countmin.mlb   public basis
examples/
  demo.sml       wide vs. narrow sketch walkthrough
test/
  harness.sml    shared assertion harness
  test.sml       structural, exact-agreement, and never-underestimate vectors (54 checks)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

54 deterministic checks: an empty sketch estimates 0 for everything;
never-underestimate holds after single adds and after a repeated stream
through a tiny 3x2 sketch; exact agreement with a naive count on a
width=2000/depth=5 sketch over six items with varied multiplicities
(including a never-added item); never-underestimate plus expected
overestimation on 200 distinct items through a narrow 8x3 sketch;
row hashes that use every bit of the key; counts past 2^31 and 2^63;
`addN`/`empty` argument validation. Run `make all-tests` to verify identical
output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
