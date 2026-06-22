(* stream.sml

   Lazy, fairly-interleaving streams. The representation has three shapes:

     Nil               the empty stream
     Cons (x, t)       a mature head [x] with a suspended tail [t]
     Delay t           an immature (suspended) computation

   [Delay] is what makes the FAIR operations work: [interleave]/[bind] can
   alternate at suspension points so that two infinite sources both make
   progress (this is exactly miniKanren's `mplus`/`bind`). The eliminators
   [take]/[toList] transparently force [Delay] nodes. *)

structure Stream :> STREAM =
struct
  datatype 'a stream =
      Nil
    | Cons of 'a * (unit -> 'a stream)
    | Delay of unit -> 'a stream

  (* Constructors *)
  val empty = Nil
  fun cons (x, t) = Cons (x, t)
  fun delay t = Delay t

  fun singleton x = Cons (x, fn () => Nil)

  fun fromList []        = Nil
    | fromList (x :: xs) = Cons (x, fn () => fromList xs)

  (* Eliminators: force [Delay] nodes as we walk. *)
  fun take 0 _              = []
    | take _ Nil            = []
    | take n (Delay t)      = take n (t ())
    | take n (Cons (x, t))  = x :: take (n - 1) (t ())

  fun toList Nil           = []
    | toList (Delay t)     = toList (t ())
    | toList (Cons (x, t)) = x :: toList (t ())

  (* Lazy transformers *)
  fun map _ Nil           = Nil
    | map f (Delay t)     = Delay (fn () => map f (t ()))
    | map f (Cons (x, t)) = Cons (f x, fn () => map f (t ()))

  fun filter _ Nil           = Nil
    | filter p (Delay t)     = Delay (fn () => filter p (t ()))
    | filter p (Cons (x, t)) =
        if p x then Cons (x, fn () => filter p (t ()))
        else Delay (fn () => filter p (t ()))

  (* Left-biased concatenation: all of [s1], then [s2]. *)
  fun append Nil s2           = s2
    | append (Delay t) s2     = Delay (fn () => append (t ()) s2)
    | append (Cons (x, t)) s2 = Cons (x, fn () => append (t ()) s2)

  (* FAIR merge (miniKanren `mplus`): on every step we SWAP the two arguments,
     so a head is emitted from one source and the next responsibility falls to
     the other. This alternation keeps both sources productive even when both
     are infinite. Swapping at [Delay] nodes preserves fairness across
     immature computations. *)
  fun interleave Nil s2           = s2
    | interleave (Delay t) s2     = Delay (fn () => interleave s2 (t ()))
    | interleave (Cons (x, t)) s2 = Cons (x, fn () => interleave s2 (t ()))

  (* FAIR monadic bind: interleave [f x] with the bind of the rest. The rest is
     wrapped in [Delay] so that, when the source is infinite, [interleave] can
     still alternate into later [f]-branches instead of being trapped in the
     first one. *)
  fun bind Nil _           = Nil
    | bind (Delay t) f     = Delay (fn () => bind (t ()) f)
    | bind (Cons (x, t)) f = interleave (f x) (Delay (fn () => bind (t ()) f))
end
