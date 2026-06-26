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
    in
      Harness.run ()
    end
end
