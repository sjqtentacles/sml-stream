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

  (* eliminators (force the stream) *)
  val take       : int -> 'a stream -> 'a list   (* first n (or fewer) *)
  val toList     : 'a stream -> 'a list          (* all; finite only   *)

  (* transformers (lazy) *)
  val map        : ('a -> 'b) -> 'a stream -> 'b stream
  val filter     : ('a -> bool) -> 'a stream -> 'a stream
  val append     : 'a stream -> 'a stream -> 'a stream         (* left then right *)
  val bind       : 'a stream -> ('a -> 'b stream) -> 'b stream (* fair monadic >>= *)
  val interleave : 'a stream -> 'a stream -> 'a stream         (* FAIR mplus *)
end
```

- `cons (x, t)` pairs a head with a *suspended* tail `t : unit -> 'a stream`,
  so the tail is only computed when forced.
- `delay t` suspends a whole computation; eliminators force it transparently.
  Use it to make recursion productive and to control where work happens.
- `take`/`toList` are the only forcing operations. `toList` only terminates on
  finite streams; use `take n` on infinite ones.
- `append` is left-biased concatenation. `interleave` is the *fair* merge:
  whereas `append a b` never reaches `b` if `a` is infinite, `interleave a b`
  alternates, so elements of both appear in any sufficiently long prefix.
- `bind` is `interleave`-of-`map` (a flat-map), staying fair so that binding a
  function returning infinite streams over an infinite source is still
  productive under `take`.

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
  stream.sml    lazy-stream implementation (Nil | Cons | Delay)
  sources.mlb   ordered source list
  stream.mlb    public basis
examples/
  demo.sml      naturals, Fibonacci, prime sieve, fair interleave
test/
  harness.sml   shared assertion harness
  test.sml      37-check suite (take/interleave/bind/map/filter laws)
  entry.sml / main.sml
tools/polybuild  Poly/ML build wrapper
```

## Tests

37 deterministic checks covering: constructors/eliminators on finite streams;
`take` from infinite `nats`/Fibonacci (including through `delay` suspensions);
`interleave` fairness (both infinite sources appear in a finite prefix, and an
infinite tail is reached past a finite prefix); `append` correctness and
associativity on finite streams; `map`/`filter` identity, composition, and
fusion laws (finite and infinite); `bind` left/right identity, finite flatten,
empty-branch filtering, and — crucially — `bind` over infinite sources staying
productive under `take` (singleton, finite, and infinite branches). Run
`make all-tests` to verify identical output under both compilers.

## License

MIT. See [LICENSE](LICENSE).
