(* stream.sig

   Lazy, fairly-interleaving streams in pure Standard ML.

   A ['a stream] is a possibly-infinite sequence whose tail is suspended
   behind a thunk, so streams are produced on demand. Three shapes exist
   internally: the empty stream, a (head, suspended-tail) cons cell, and a
   suspended (immature) computation introduced by [delay]; consumers such as
   [take]/[toList] force these suspensions transparently.

   The headline operation is [interleave]: a FAIR merge (the miniKanren
   `mplus`) that alternates between its two arguments, so it makes progress on
   BOTH even when both are infinite. [bind] is the matching fair monadic bind
   (`mplus`-of-`map`), keeping every branch productive under [take]. This is
   the lazy substrate underneath relational/logic engines such as miniKanren,
   but it is a useful general-purpose lazy-stream library on its own.

   Deterministic and effect-free: no FFI, threads, clock, or randomness; the
   same inputs yield the same outputs, byte-for-byte, on MLton and Poly/ML. *)

signature STREAM =
sig
  type 'a stream

  (* Constructors *)
  val empty   : 'a stream                              (* the empty stream      *)
  val cons    : 'a * (unit -> 'a stream) -> 'a stream  (* head + suspended tail *)
  val delay   : (unit -> 'a stream) -> 'a stream       (* suspend a computation *)

  (* Convenience constructors *)
  val singleton : 'a -> 'a stream                      (* one-element stream    *)
  val fromList  : 'a list -> 'a stream                 (* finite stream         *)

  (* Eliminators (force the stream) *)
  val take    : int -> 'a stream -> 'a list            (* first n (or fewer)    *)
  val toList  : 'a stream -> 'a list                   (* all; finite only      *)

  (* Transformers (lazy) *)
  val map     : ('a -> 'b) -> 'a stream -> 'b stream
  val filter  : ('a -> bool) -> 'a stream -> 'a stream
  val append  : 'a stream -> 'a stream -> 'a stream    (* left then right       *)
  val bind    : 'a stream -> ('a -> 'b stream) -> 'b stream  (* fair monadic >>= *)
  val interleave : 'a stream -> 'a stream -> 'a stream (* FAIR mplus (alternate)*)
end
