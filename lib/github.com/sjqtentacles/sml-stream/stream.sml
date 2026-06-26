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

  (* Generators *)
  fun unfold f seed =
        (case f seed of
             NONE         => Nil
           | SOME (x, s') => Cons (x, fn () => unfold f s'))

  fun iterate f x = Cons (x, fn () => iterate f (f x))

  fun repeat x = Cons (x, fn () => repeat x)

  fun tabulate f =
        let fun go n = Cons (f n, fn () => go (n + 1))
        in go 0 end

  (* [cycle s] repeats [s] forever; [cycle empty] is [empty]. We re-walk the
     original [s0] each time we exhaust a pass. *)
  fun cycle s0 =
        let
          fun go Nil           = (case s0 of Nil => Nil | _ => go s0)
            | go (Delay t)     = Delay (fn () => go (t ()))
            | go (Cons (x, t)) = Cons (x, fn () => go (t ()))
        in
          go s0
        end

  (* Eliminators: force [Delay] nodes as we walk. *)
  fun take 0 _              = []
    | take _ Nil            = []
    | take n (Delay t)      = take n (t ())
    | take n (Cons (x, t))  = x :: take (n - 1) (t ())

  fun toList Nil           = []
    | toList (Delay t)     = toList (t ())
    | toList (Cons (x, t)) = x :: toList (t ())

  fun uncons Nil           = NONE
    | uncons (Delay t)     = uncons (t ())
    | uncons (Cons (x, t)) = SOME (x, t ())

  fun head s = (case uncons s of NONE => NONE | SOME (x, _) => SOME x)

  fun tail s = (case uncons s of NONE => Nil | SOME (_, t) => t)

  fun nth s i =
        if i < 0 then NONE
        else (case uncons s of
                  NONE          => NONE
                | SOME (x, t)   => if i = 0 then SOME x else nth t (i - 1))

  fun length s =
        let
          fun go (acc, Nil)           = acc
            | go (acc, Delay t)       = go (acc, t ())
            | go (acc, Cons (_, t))   = go (acc + 1, t ())
        in go (0, s) end

  fun foldl f z s =
        let
          fun go (acc, Nil)           = acc
            | go (acc, Delay t)       = go (acc, t ())
            | go (acc, Cons (x, t))   = go (f (x, acc), t ())
        in go (z, s) end

  fun foldr f z s =
        let
          fun go Nil           = z
            | go (Delay t)     = go (t ())
            | go (Cons (x, t)) = f (x, go (t ()))
        in go s end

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

  (* [concat] flattens a stream of streams in append (left-biased) order, so it
     drains each inner stream fully before the next. Unlike [bind] this is NOT
     fair: an infinite inner stream starves later ones. Use [bind]/[interleave]
     when fairness across infinite branches matters. *)
  fun concat Nil           = Nil
    | concat (Delay t)     = Delay (fn () => concat (t ()))
    | concat (Cons (s, t)) = append s (Delay (fn () => concat (t ())))

  (* Lazy slicing *)
  fun drop n s =
        if n <= 0 then s
        else (case s of
                  Nil           => Nil
                | Delay t       => Delay (fn () => drop n (t ()))
                | Cons (_, t)   => Delay (fn () => drop (n - 1) (t ())))

  fun takeWhile _ Nil           = Nil
    | takeWhile p (Delay t)     = Delay (fn () => takeWhile p (t ()))
    | takeWhile p (Cons (x, t)) =
        if p x then Cons (x, fn () => takeWhile p (t ())) else Nil

  fun dropWhile _ Nil           = Nil
    | dropWhile p (Delay t)     = Delay (fn () => dropWhile p (t ()))
    | dropWhile p (s as Cons (x, t)) =
        if p x then Delay (fn () => dropWhile p (t ())) else s

  (* Zipping: stops at the shorter of the two inputs. *)
  fun zipWith f s1 s2 =
        (case (uncons s1, uncons s2) of
             (SOME (x, t1), SOME (y, t2)) =>
               Cons (f (x, y), fn () => zipWith f t1 t2)
           | _ => Nil)

  fun zip s1 s2 = zipWith (fn xy => xy) s1 s2
end
