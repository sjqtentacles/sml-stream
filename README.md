# sml-stream

[![CI](https://github.com/sjqtentacles/sml-stream/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-stream/actions/workflows/ci.yml)

Lazy, fairly-interleaving streams in pure Standard ML.

A `'a stream` is a possibly-infinite sequence whose tail is suspended behind a
thunk, so elements are produced strictly on demand. The headline operation is
**`interleave`** — a *fair* merge (the miniKanren `mplus`) that alternates
between its two arguments, so it keeps making progress on **both** even when
both are infinite. The matching fair monadic **`bind`** keeps every branch
productive under `take`. This is the lazy substrate underneath
relational/logic engines such as miniKanren, but it is a perfectly good
general-purpose lazy-stream library on its own.

Single self-contained `Stream` structure over the Basis library, with no
dependencies, no FFI, no threads, and no clock — same inputs, same outputs,
every time. Verified on **MLton** and **Poly/ML**; the suite produces
byte-for-byte identical output across both compilers.

## API

```sml
structure Stream : sig
  type 'a stream

  (* constructors *)
  val empty      : 'a stream
  val cons       : 'a * (unit -> 'a stream) -> 'a stream
  val delay      : (unit -> 'a stream) -> 'a stream
  val singleton  : 'a -> 'a stream
  val fromList   : 'a list -> 'a stream

  (* generators (may be infinite) *)
  val unfold     : ('b -> ('a * 'b) option) -> 'b -> 'a stream
  val iterate    : ('a -> 'a) -> 'a -> 'a stream     (* x, f x, f (f x), ... *)
  val repeat     : 'a -> 'a stream                   (* x, x, x, ...         *)
  val cycle      : 'a stream -> 'a stream            (* s ++ s ++ ...        *)
  val tabulate   : (int -> 'a) -> 'a stream          (* f 0, f 1, f 2, ...   *)

  (* eliminators (force the stream) *)
  val take       : int -> 'a stream -> 'a list   (* first n (or fewer) *)
  val toList     : 'a stream -> 'a list          (* all; finite only   *)
  val uncons     : 'a stream -> ('a * 'a stream) option
  val head       : 'a stream -> 'a option
  val tail       : 'a stream -> 'a stream
  val nth         : 'a stream -> int -> 'a option
  val length     : 'a stream -> int              (* finite only        *)
  val foldl      : ('a * 'b -> 'b) -> 'b -> 'a stream -> 'b   (* finite only *)
  val foldr      : ('a * 'b -> 'b) -> 'b -> 'a stream -> 'b   (* finite only *)

  (* transformers (lazy) *)
  val map        : ('a -> 'b) -> 'a stream -> 'b stream
  val filter     : ('a -> bool) -> 'a stream -> 'a stream
  val append     : 'a stream -> 'a stream -> 'a stream         (* left then right *)
  val bind       : 'a stream -> ('a -> 'b stream) -> 'b stream (* fair monadic >>= *)
  val interleave : 'a stream -> 'a stream -> 'a stream         (* FAIR mplus *)
  val concat     : 'a stream stream -> 'a stream              (* flatten (append) *)

  (* slicing (lazy) *)
  val drop       : int -> 'a stream -> 'a stream
  val takeWhile  : ('a -> bool) -> 'a stream -> 'a stream
  val dropWhile  : ('a -> bool) -> 'a stream -> 'a stream

  (* zipping (lazy; stops at the shorter input) *)
  val zip        : 'a stream -> 'b stream -> ('a * 'b) stream
  val zipWith    : ('a * 'b -> 'c) -> 'a stream -> 'b stream -> 'c stream
end
```

- `cons (x, t)` pairs a head with a *suspended* tail `t : unit -> 'a stream`,
  so the tail is only computed when forced.
- `delay t` suspends a whole computation; eliminators force it transparently.
  Use it to make recursion productive and to control where work happens.
- `take`/`toList`/`uncons`/`head`/`tail`/`nth`/`length`/`foldl`/`foldr` are the
  forcing operations. `toList`, `length`, and the folds only terminate on finite
  streams; use `take`, `nth`, `head`, or `takeWhile` on infinite ones.
- `unfold`/`iterate`/`repeat`/`cycle`/`tabulate` are pull-based generators.
  `cycle empty` is `empty`; everything else is infinite.
- `append` is left-biased concatenation. `interleave` is the *fair* merge:
  whereas `append a b` never reaches `b` if `a` is infinite, `interleave a b`
  alternates, so elements of both appear in any sufficiently long prefix.
- `bind` is `interleave`-of-`map` (a flat-map), staying fair so that binding a
  function returning infinite streams over an infinite source is still
  productive under `take`.
- `concat` flattens a stream of streams in **append** (left-biased) order — it
  drains each inner stream fully before the next, so an infinite inner stream
  starves later ones. Reach for `bind`/`interleave` when fairness matters.
- `zip`/`zipWith` stop at the shorter input, so zipping a finite stream against
  an infinite one is safe.

### Example

```sml
(* an infinite stream of naturals *)
fun from n = Stream.cons (n, fn () => from (n + 1))

val firstFive = Stream.take 5 (from 0)              (* [0,1,2,3,4] *)

(* fair interleave of two infinite sources: both show up immediately *)
fun step (n, k) = Stream.cons (n, fn () => step (n + k, k))
val mixed = Stream.take 6 (Stream.interleave (step (0,2)) (step (1,2)))
(* [0,1,2,3,4,5] *)

(* fair bind over an infinite source stays productive *)
val squares = Stream.take 5 (Stream.bind (from 0) (fn x => Stream.singleton (x * x)))
(* [0,1,4,9,16] *)

(* generators, slicing, and zipping *)
val powers = Stream.take 5 (Stream.iterate (fn x => x * 2) 1)   (* [1,2,4,8,16] *)
val window = Stream.toList (Stream.takeWhile (fn x => x < 5) (Stream.drop 2 (from 0)))
(* [2,3,4] *)
val sums   = Stream.take 4 (Stream.zipWith op+ (from 0) (from 10))  (* [10,12,14,16] *)
val first3 = Stream.head (from 7)                                (* SOME 7 *)
```

See [`examples/demo.sml`](examples/demo.sml) (naturals, Fibonacci, an infinite
prime sieve, and a fair interleave); run it with `make example`:

```
nats   (take 10): [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
fibs   (take 10): [0, 1, 1, 2, 3, 5, 8, 13, 21, 34]
primes (take 10): [2, 3, 5, 7, 11, 13, 17, 19, 23, 29]
interleave evens odds (take 10): [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]
```

## Why fair interleaving?

For finite work, order rarely matters. For *search* — enumerating answers from
possibly-infinite branches, as a logic/relational engine does — it is
everything. `append` performs depth-first concatenation: if the left stream is
infinite, the right is never explored. `interleave` performs a breadth-first,
round-robin merge by swapping its two arguments on every step, guaranteeing
that every source contributes within a finite prefix. `bind` builds on
`interleave` so a search over infinitely many branches, each itself infinite,
still surfaces answers from all of them. These are precisely `mplus` and `bind`
from microKanren, which is why this library is the substrate for
[`sml-minikanren`](https://github.com/sjqtentacles/sml-minikanren).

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
smlpkg add github.com/sjqtentacles/sml-stream
smlpkg sync
```

Reference `lib/github.com/sjqtentacles/sml-stream/stream.mlb` from your own
`.mlb` (MLton / MLKit), or feed `sources.mlb` to `tools/polybuild` (Poly/ML).

## Layout

```
sml.pkg                                      smlpkg manifest
Makefile                                     MLton + Poly/ML targets
.github/workflows/ci.yml                     CI: MLton + Poly/ML
lib/github.com/sjqtentacles/sml-stream/
  stream.sig    STREAM signature
  stream.sml    lazy-stream implementation (Nil | Cons | Delay | Lazy)
  sources.mlb   ordered source list
  stream.mlb    public basis
examples/
  demo.sml      naturals, Fibonacci, prime sieve, fair interleave
test/
  harness.sml   shared assertion harness
  test.sml      117-check suite (take/interleave/bind/map/filter/generators/zip/...)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

117 deterministic checks covering: constructors/eliminators on finite streams;
`take` from infinite `nats`/Fibonacci (including through `delay` suspensions);
`interleave` fairness (both infinite sources appear in a finite prefix, and an
infinite tail is reached past a finite prefix); `append` correctness and
associativity on finite streams; `map`/`filter` identity, composition, and
fusion laws (finite and infinite); `bind` left/right identity, finite flatten,
empty-branch filtering, and `bind` over infinite sources staying productive
under `take`; the `unfold`/`iterate`/`repeat`/`cycle`/`tabulate` generators;
`uncons`/`head`/`tail`/`nth`/`length`/`foldl`/`foldr` eliminators; lazy
`drop`/`takeWhile`/`dropWhile` (finite and infinite); `zip`/`zipWith` stopping
at the shorter input; and `concat` flattening (finite, empty inners, and
infinite-of-finite under `take`); and that no operation forces an element past
the demanded one. Run `make all-tests` to verify identical
output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
