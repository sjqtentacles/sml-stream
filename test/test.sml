structure Tests =
struct

  (* ---- stream builders used by the tests ---- *)

  (* Infinite stream n, n+1, n+2, ... *)
  fun from n = Stream.cons (n, fn () => from (n + 1))

  (* Infinite arithmetic progression starting at [n] with step [k]. *)
  fun fromStep (n, k) = Stream.cons (n, fn () => fromStep (n + k, k))

  val nats  = from 0                 (* 0,1,2,3,...   *)
  val evens = fromStep (0, 2)        (* 0,2,4,6,...   *)
  val odds  = fromStep (1, 2)        (* 1,3,5,7,...   *)

  (* Infinite Fibonacci stream a, b, a+b, ... *)
  fun fibFrom (a, b) = Stream.cons (a, fn () => fibFrom (b, a + b))
  val fibs = fibFrom (0, 1)          (* 0,1,1,2,3,5,8,... *)

  (* A delayed (immature) wrapper that yields the same elements but forces
     [take]/eliminators to walk through [delay] suspensions. *)
  fun delayedFrom n = Stream.delay (fn () => Stream.cons (n, fn () => delayedFrom (n + 1)))

  fun run () =
    let
      (* ----------------------------------------------------------------- *)
      val () = Harness.section "constructors / eliminators on finite streams"
      val () = Harness.checkIntList "toList empty" ([], Stream.toList (Stream.empty : int Stream.stream))
      val () = Harness.checkIntList "toList singleton" ([7], Stream.toList (Stream.singleton 7))
      val () = Harness.checkIntList "toList fromList" ([1,2,3,4], Stream.toList (Stream.fromList [1,2,3,4]))
      val () = Harness.checkIntList "take 0" ([], Stream.take 0 nats)
      val () = Harness.checkIntList "take more than length" ([1,2,3], Stream.take 10 (Stream.fromList [1,2,3]))
      val () = Harness.checkIntList "cons builds prefix" ([9,1,2,3], Stream.toList (Stream.cons (9, fn () => Stream.fromList [1,2,3])))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "take from infinite streams"
      val () = Harness.checkIntList "take 5 nats" ([0,1,2,3,4], Stream.take 5 nats)
      val () = Harness.checkIntList "take 5 nats (delayed)" ([0,1,2,3,4], Stream.take 5 (delayedFrom 0))
      val () = Harness.checkIntList "take 10 fibs" ([0,1,1,2,3,5,8,13,21,34], Stream.take 10 fibs)
      val () = Harness.checkIntList "delay is transparent" ([0,1,2], Stream.take 3 (Stream.delay (fn () => nats)))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "interleave fairness"
      (* Both infinite sources must appear within a finite prefix. *)
      val () = Harness.checkIntList "interleave evens/odds take 6"
                 ([0,1,2,3,4,5], Stream.take 6 (Stream.interleave evens odds))
      val () = Harness.checkIntList "interleave odds/evens take 6"
                 ([1,0,3,2,5,4], Stream.take 6 (Stream.interleave odds evens))
      (* Empty on the left: identity-ish (yields the right stream). *)
      val () = Harness.checkIntList "interleave empty left"
                 ([1,2,3], Stream.take 3 (Stream.interleave Stream.empty (Stream.fromList [1,2,3])))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "append on finite streams"
      val () = Harness.checkIntList "append both finite"
                 ([1,2,3,4,5], Stream.toList (Stream.append (Stream.fromList [1,2,3]) (Stream.fromList [4,5])))
      val () = Harness.checkIntList "append empty left"
                 ([4,5], Stream.toList (Stream.append Stream.empty (Stream.fromList [4,5])))
      val () = Harness.checkIntList "append empty right"
                 ([1,2,3], Stream.toList (Stream.append (Stream.fromList [1,2,3]) Stream.empty))
      val () = Harness.checkIntList "append is left-biased (order preserved)"
                 ([1,2,3,4,5,6], Stream.toList (Stream.append (Stream.fromList [1,2,3]) (Stream.fromList [4,5,6])))
      val () = Harness.checkIntList "append associativity"
                 (Stream.toList (Stream.append (Stream.append (Stream.fromList [1,2]) (Stream.fromList [3,4])) (Stream.fromList [5,6])),
                  Stream.toList (Stream.append (Stream.fromList [1,2]) (Stream.append (Stream.fromList [3,4]) (Stream.fromList [5,6]))))
      val () = Harness.checkIntList "append left-infinite stays in left"
                 ([0,1,2,3], Stream.take 4 (Stream.append nats (Stream.fromList [~1])))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "map / filter laws"
      val () = Harness.checkIntList "map on finite"
                 ([2,4,6], Stream.toList (Stream.map (fn x => x * 2) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "map identity" ([1,2,3], Stream.toList (Stream.map (fn x => x) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "map composition fuses"
                 (Stream.toList (Stream.map (fn x => x + 1) (Stream.map (fn x => x * 2) (Stream.fromList [1,2,3]))),
                  Stream.toList (Stream.map (fn x => x * 2 + 1) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "map on infinite (take)" ([0,1,4,9,16], Stream.take 5 (Stream.map (fn x => x * x) nats))
      val () = Harness.checkIntList "filter on finite"
                 ([2,4,6], Stream.toList (Stream.filter (fn x => x mod 2 = 0) (Stream.fromList [1,2,3,4,5,6])))
      val () = Harness.checkIntList "filter all kept" ([1,2,3], Stream.toList (Stream.filter (fn _ => true) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "filter none kept" ([], Stream.toList (Stream.filter (fn _ => false) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "filter on infinite (take evens)"
                 ([0,2,4,6,8], Stream.take 5 (Stream.filter (fn x => x mod 2 = 0) nats))
      val () = Harness.checkIntList "filter then map fusion"
                 (Stream.take 4 (Stream.map (fn x => x * 10) (Stream.filter (fn x => x mod 2 = 0) nats)),
                  [0,20,40,60])

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "bind correctness"
      (* Left identity: bind (singleton a) f == f a *)
      val () = Harness.checkIntList "bind left identity"
                 (Stream.toList (Stream.bind (Stream.singleton 5) (fn x => Stream.fromList [x, x + 1])),
                  Stream.toList (Stream.fromList [5,6]))
      (* Right identity: bind m singleton == m *)
      val () = Harness.checkIntList "bind right identity"
                 (Stream.toList (Stream.bind (Stream.fromList [1,2,3]) Stream.singleton),
                  [1,2,3])
      (* bind over finite produces the cross-product (order: fair). *)
      val () = Harness.checkIntList "bind finite flatten"
                 ([10,11,20,21,30,31],
                  Stream.toList (Stream.bind (Stream.fromList [10,20,30]) (fn x => Stream.fromList [x, x + 1])))
      (* bind empty produces empty regardless of f. *)
      val () = Harness.checkIntList "bind empty" ([], Stream.toList (Stream.bind (Stream.empty : int Stream.stream) (fn x => Stream.singleton x)))
      (* bind where some branches are empty (filtering effect). *)
      val () = Harness.checkIntList "bind with empty branches"
                 ([20,40], Stream.toList (Stream.bind (Stream.fromList [1,2,3,4])
                                            (fn x => if x mod 2 = 0 then Stream.singleton (x * 10) else Stream.empty)))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "bind over infinite stays productive"
      (* Each branch is a singleton: take must still terminate and be in order. *)
      val () = Harness.checkIntList "bind infinite singletons"
                 ([0,1,4,9,16], Stream.take 5 (Stream.bind nats (fn x => Stream.singleton (x * x))))
      (* Each branch is a two-element finite stream: fair bind reaches both. *)
      val () = Harness.checkIntList "bind infinite, finite branches (take 6)"
                 ([0,100,1,101,2,102], Stream.take 6 (Stream.bind nats (fn x => Stream.fromList [x, x + 100])))
      (* bind nats with an INFINITE branch must still yield from later sources
         (fairness): a result derived from x>=1 (value >= 1000) must appear in a
         finite prefix, proving bind does not get stuck in branch x=0. *)
      val () = Harness.checkInt "bind infinite x infinite is fair"
                 (1,
                  (let val out = Stream.take 30 (Stream.bind (from 0) (fn x => Stream.map (fn y => x * 1000 + y) (from 0)))
                   in if List.exists (fn v => v >= 1000) out then 1 else 0 end))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "interleave reaches infinite tail (fairness, strong)"
      val () = Harness.checkInt "interleave finite-left then infinite-right"
                 (1, (let val out = Stream.take 5 (Stream.interleave (Stream.fromList [~1]) (from 100))
                      in if List.exists (fn x => x >= 100) out then 1 else 0 end))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "generators: unfold / iterate / repeat / tabulate / cycle"
      val () = Harness.checkIntList "unfold finite countdown"
                 ([5,4,3,2,1], Stream.toList (Stream.unfold (fn n => if n = 0 then NONE else SOME (n, n - 1)) 5))
      val () = Harness.checkIntList "unfold infinite (take)"
                 ([0,1,2,3,4], Stream.take 5 (Stream.unfold (fn n => SOME (n, n + 1)) 0))
      val () = Harness.checkIntList "iterate doubling"
                 ([1,2,4,8,16], Stream.take 5 (Stream.iterate (fn x => x * 2) 1))
      val () = Harness.checkIntList "repeat" ([7,7,7,7], Stream.take 4 (Stream.repeat 7))
      val () = Harness.checkIntList "tabulate squares"
                 ([0,1,4,9,16], Stream.take 5 (Stream.tabulate (fn i => i * i)))
      val () = Harness.checkIntList "cycle finite repeats"
                 ([1,2,3,1,2,3,1], Stream.take 7 (Stream.cycle (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "cycle empty is empty"
                 ([], Stream.toList (Stream.cycle (Stream.empty : int Stream.stream)))
      val () = Harness.checkIntList "cycle singleton"
                 ([5,5,5], Stream.take 3 (Stream.cycle (Stream.singleton 5)))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "eliminators: uncons / head / tail / nth / length / folds"
      val () = Harness.check "uncons empty NONE" (not (Option.isSome (Stream.uncons (Stream.empty : int Stream.stream))))
      val () = Harness.checkInt "uncons head"
                 (1, (case Stream.uncons (Stream.fromList [1,2,3]) of SOME (x, _) => x | NONE => ~1))
      val () = Harness.checkIntList "uncons tail"
                 ([2,3], (case Stream.uncons (Stream.fromList [1,2,3]) of SOME (_, t) => Stream.toList t | NONE => []))
      val () = Harness.check "head empty NONE" (Stream.head (Stream.empty : int Stream.stream) = NONE)
      val () = Harness.check "head value" (Stream.head (from 42) = SOME 42)
      val () = Harness.checkIntList "tail of infinite (take)" ([1,2,3], Stream.take 3 (Stream.tail nats))
      val () = Harness.checkIntList "tail empty is empty" ([], Stream.toList (Stream.tail (Stream.empty : int Stream.stream)))
      val () = Harness.check "nth 0" (Stream.nth (Stream.fromList [10,20,30]) 0 = SOME 10)
      val () = Harness.check "nth 2" (Stream.nth (Stream.fromList [10,20,30]) 2 = SOME 30)
      val () = Harness.check "nth out of range" (Stream.nth (Stream.fromList [10,20,30]) 5 = NONE)
      val () = Harness.check "nth negative" (Stream.nth (Stream.fromList [10,20,30]) ~1 = NONE)
      val () = Harness.check "nth on infinite" (Stream.nth nats 100 = SOME 100)
      val () = Harness.checkInt "length finite" (4, Stream.length (Stream.fromList [1,2,3,4]))
      val () = Harness.checkInt "length empty" (0, Stream.length (Stream.empty : int Stream.stream))
      val () = Harness.checkInt "foldl sum" (10, Stream.foldl (op +) 0 (Stream.fromList [1,2,3,4]))
      val () = Harness.checkIntList "foldl builds reversed"
                 ([3,2,1], Stream.foldl (fn (x, a) => x :: a) [] (Stream.fromList [1,2,3]))
      val () = Harness.checkIntList "foldr builds in order"
                 ([1,2,3], Stream.foldr (fn (x, a) => x :: a) [] (Stream.fromList [1,2,3]))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "slicing: drop / takeWhile / dropWhile"
      val () = Harness.checkIntList "drop finite" ([3,4,5], Stream.toList (Stream.drop 2 (Stream.fromList [1,2,3,4,5])))
      val () = Harness.checkIntList "drop more than length" ([], Stream.toList (Stream.drop 10 (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "drop 0 is identity" ([1,2,3], Stream.toList (Stream.drop 0 (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "drop on infinite" ([5,6,7], Stream.take 3 (Stream.drop 5 nats))
      val () = Harness.checkIntList "takeWhile" ([0,1,2,3], Stream.toList (Stream.takeWhile (fn x => x < 4) (Stream.fromList [0,1,2,3,4,5])))
      val () = Harness.checkIntList "takeWhile on infinite" ([0,1,2,3,4], Stream.toList (Stream.takeWhile (fn x => x < 5) nats))
      val () = Harness.checkIntList "takeWhile none" ([], Stream.toList (Stream.takeWhile (fn _ => false) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "dropWhile" ([4,5], Stream.toList (Stream.dropWhile (fn x => x < 4) (Stream.fromList [0,1,2,3,4,5])))
      val () = Harness.checkIntList "dropWhile all" ([], Stream.toList (Stream.dropWhile (fn _ => true) (Stream.fromList [1,2,3])))
      val () = Harness.checkIntList "dropWhile then take (infinite)" ([5,6,7], Stream.take 3 (Stream.dropWhile (fn x => x < 5) nats))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "zip / zipWith"
      val () = Harness.checkIntList "zipWith sum equal length"
                 ([5,7,9], Stream.toList (Stream.zipWith (op +) (Stream.fromList [1,2,3]) (Stream.fromList [4,5,6])))
      val () = Harness.checkIntList "zipWith stops at shorter"
                 ([11,22], Stream.toList (Stream.zipWith (op +) (Stream.fromList [1,2]) (Stream.fromList [10,20,30])))
      val () = Harness.checkIntList "zip infinite with finite"
                 ([0,11,22], Stream.toList (Stream.zipWith (op +) nats (Stream.fromList [0,10,20])))
      val () = Harness.checkIntList "zipWith two infinite (take)"
                 ([0,2,4,6,8], Stream.take 5 (Stream.zipWith (op +) nats nats))
      val () = Harness.check "zip pairs"
                 (Stream.toList (Stream.zip (Stream.fromList [1,2]) (Stream.fromList [#"a", #"b"]))
                  = [(1, #"a"), (2, #"b")])
      val () = Harness.checkIntList "zip with empty" ([], Stream.toList (Stream.zipWith (op +) (Stream.empty) (Stream.fromList [1,2,3])))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "concat (flatten)"
      val () = Harness.checkIntList "concat finite of finite"
                 ([1,2,3,4,5], Stream.toList (Stream.concat (Stream.fromList [Stream.fromList [1,2], Stream.fromList [3], Stream.fromList [4,5]])))
      val () = Harness.checkIntList "concat with empty inners"
                 ([1,2], Stream.toList (Stream.concat (Stream.fromList [Stream.empty, Stream.fromList [1], Stream.empty, Stream.fromList [2]])))
      val () = Harness.checkIntList "concat empty" ([], Stream.toList (Stream.concat (Stream.empty : int Stream.stream Stream.stream)))
      val () = Harness.checkIntList "concat infinite-of-finite (take)"
                 ([0,1,1,2,2,3], Stream.take 6 (Stream.concat (Stream.map (fn n => Stream.fromList [n, n + 1]) nats)))
      val () = Harness.checkIntList "concat reaches into later inner streams"
                 ([0,0,0,0], Stream.take 4 (Stream.concat (Stream.fromList [Stream.repeat 0])))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "laziness: nothing past the demanded element is forced"
      (* [trap n] yields 0..n-1 and raises if element n is ever forced. *)
      fun trap n = Stream.tabulate (fn i => if i < n then i else raise Fail "forced too far")
      (* [fuel ()] is a tick that raises after 1000 calls, so a computation that
         used to diverge fails the check instead of hanging the suite. *)
      fun fuel () = let val r = ref 0
                    in fn () => (r := !r + 1; if !r > 1000 then raise Fail "diverges" else ()) end
      fun ints name (expected, thunk) =
            Harness.check name ((thunk () = expected) handle _ => false)
      val () = Harness.check "head leaves the tail suspended" ((Stream.head (trap 1) = SOME 0) handle _ => false)
      val () = Harness.check "tail leaves its own head suspended" ((ignore (Stream.tail (trap 1)); true) handle _ => false)
      val () = Harness.check "nth forces up to the index only" ((Stream.nth (trap 3) 2 = SOME 2) handle _ => false)
      val () = Harness.checkRaises "uncons tail still raises when forced"
                 (fn () => case Stream.uncons (trap 1) of SOME (_, t) => Stream.head t | NONE => NONE)
      val () = ints "take 1 forces one element" ([0], fn () => Stream.take 1 (trap 1))
      val () = ints "take 3 forces three elements" ([0,1,2], fn () => Stream.take 3 (trap 3))
      val () = ints "take 1 through a delay" ([0], fn () => Stream.take 1 (Stream.delay (fn () => trap 1)))
      val () = ints "self-referential fibs via zipWith" ([0,1,1,2,3,5,8],
                 fn () =>
                   let
                     val tick = fuel ()
                     fun fibs () = (tick ();
                           Stream.cons (0, fn () => Stream.cons (1, fn () =>
                             Stream.zipWith (op +) (fibs ()) (Stream.tail (fibs ())))))
                   in Stream.take 7 (fibs ()) end)
      fun boom () = Stream.delay (fn () => raise Fail "boom") : int Stream.stream
      val () = Harness.check "zip does not force the left input when built"
                 ((ignore (Stream.zip (boom ()) nats); true) handle _ => false)
      val () = Harness.check "zipWith does not force the right input when built"
                 ((ignore (Stream.zipWith (op +) nats (boom ())); true) handle _ => false)
      val () = Harness.checkRaises "zip raises once forced" (fn () => Stream.head (Stream.zip (boom ()) nats))
      val () = ints "take 1 of zipWith forces one element of each" ([0],
                 fn () => Stream.take 1 (Stream.zipWith (op +) (trap 1) (trap 1)))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "take with a negative count; cycle of a delayed empty stream"
      val () = Harness.checkIntList "take ~1 finite" ([], Stream.take ~1 (Stream.fromList [1,2,3]))
      val () = ints "take ~1 infinite" ([],
                 fn () => let val tick = fuel ()
                          in Stream.take ~1 (Stream.tabulate (fn i => (tick (); i))) end)
      val () = ints "cycle of an all-rejecting filter is empty" ([],
                 fn () => let val tick = fuel ()
                          in Stream.take 1 (Stream.cycle (Stream.filter (fn _ => false)
                                (Stream.delay (fn () => (tick (); Stream.fromList [1]))))) end)
      val () = ints "cycle of delayed empty is empty" ([],
                 fn () => let val tick = fuel ()
                          in Stream.toList (Stream.cycle (Stream.delay (fn () => (tick (); Stream.empty)))) end)
      val () = Harness.checkIntList "cycle of a delayed source repeats"
                 ([1,2,1,2,1], Stream.take 5 (Stream.cycle (Stream.delay (fn () => Stream.fromList [1,2]))))
      val () = Harness.checkIntList "cycle with a rejected suffix repeats"
                 ([1,1,1], Stream.take 3 (Stream.cycle (Stream.filter (fn x => x = 1) (Stream.fromList [1,2]))))

      (* ----------------------------------------------------------------- *)
      val () = Harness.section "uncomputed tails and zips do not cost a turn in interleave"
      val tens = Stream.fromList [10,20,30]
      fun zipped xs = Stream.zipWith (op +) (Stream.fromList xs) (Stream.fromList (List.map (fn _ => 0) xs))
      fun rest xs = Stream.tail (Stream.fromList (0 :: xs))
      fun turns name (expected, s) = Harness.checkIntList name (expected, Stream.toList s)
      val () = turns "zipWith on the left" ([1,10,2,20,3,30], Stream.interleave (zipped [1,2,3]) tens)
      val () = turns "zipWith on the right" ([10,1,20,2,30,3], Stream.interleave tens (zipped [1,2,3]))
      val () = turns "zipWith on both sides" ([1,4,2,5,3,6], Stream.interleave (zipped [1,2,3]) (zipped [4,5,6]))
      val () = turns "tail on the left" ([1,10,2,20,3,30], Stream.interleave (rest [1,2,3]) tens)
      val () = turns "tail on the right" ([10,1,20,2,30,3], Stream.interleave tens (rest [1,2,3]))
      val () = turns "uncons tail"
                 ([1,10,2,20,3,30],
                  case Stream.uncons (Stream.fromList [0,1,2,3]) of
                      SOME (_, t) => Stream.interleave t tens | NONE => Stream.empty)
      val () = turns "tail of a delayed tail still yields its turn"
                 ([10,1,20,2,30,3],
                  Stream.interleave
                    (Stream.tail (Stream.cons (0, fn () => Stream.delay (fn () => Stream.fromList [1,2,3])))) tens)
      fun through name f = turns ("tail through " ^ name) ([1,10,2,20,3,30], Stream.interleave (f (rest [1,2,3])) tens)
      val () = through "map" (Stream.map (fn x => x))
      val () = through "filter" (Stream.filter (fn _ => true))
      val () = through "append" (fn s => Stream.append s Stream.empty)
      val () = through "takeWhile" (Stream.takeWhile (fn _ => true))
      val () = through "dropWhile" (Stream.dropWhile (fn _ => false))
      val () = through "drop 0" (Stream.drop 0)
      val () = turns "bind over a zip"
                 ([1,101,2,102,3,103],
                  Stream.bind (zipped [1,2,3]) (fn x => Stream.fromList [x, x + 100]))
      val () = Harness.checkIntList "interleave of an infinite zip and tail stays fair"
                 ([0,1,2,2,4,3], Stream.take 6 (Stream.interleave (Stream.zipWith (op +) nats nats) (Stream.tail nats)))
      val () = Harness.check "transformers leave an uncomputed tail alone"
                 ((List.app ignore
                     (let val s = Stream.tail (trap 1)
                      in [Stream.map (fn x => x) s, Stream.filter (fn _ => true) s, Stream.append s s,
                          Stream.interleave s s, Stream.bind s Stream.singleton, Stream.drop 1 s,
                          Stream.takeWhile (fn _ => true) s, Stream.dropWhile (fn _ => true) s,
                          Stream.cycle s, Stream.concat (Stream.map Stream.singleton s)] end); true)
                  handle _ => false)
    in
      Harness.run ()
    end
end
