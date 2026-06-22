(* demo.sml - build a few infinite streams and print finite prefixes.

   Demonstrates lazy infinite generation (naturals, Fibonacci), an infinite
   prime stream sieved with [filter], and the FAIR [interleave] merging two
   infinite sources so both appear in any finite prefix. *)

(* 0,1,2,3,... *)
fun from n = Stream.cons (n, fn () => from (n + 1))

(* Infinite Fibonacci: 0,1,1,2,3,5,8,... *)
fun fibFrom (a, b) = Stream.cons (a, fn () => fibFrom (b, a + b))
val fibs = fibFrom (0, 1)

(* Infinite arithmetic progression. *)
fun fromStep (n, k) = Stream.cons (n, fn () => fromStep (n + k, k))

(* Infinite primes: sieve the integers >= 2 by trial division. Because the
   underlying stream is lazy, this evaluates only as far as [take] demands. *)
fun isPrime n =
  let
    fun loop d = d * d > n orelse (n mod d <> 0 andalso loop (d + 1))
  in
    n >= 2 andalso loop 2
  end
val primes = Stream.filter isPrime (from 2)

fun intList xs = "[" ^ String.concatWith ", " (List.map Int.toString xs) ^ "]"

val () =
  ( print ("nats   (take 10): " ^ intList (Stream.take 10 (from 0)) ^ "\n")
  ; print ("fibs   (take 10): " ^ intList (Stream.take 10 fibs) ^ "\n")
  ; print ("primes (take 10): " ^ intList (Stream.take 10 primes) ^ "\n")
  ; print ("interleave evens odds (take 10): "
           ^ intList (Stream.take 10 (Stream.interleave (fromStep (0, 2)) (fromStep (1, 2)))) ^ "\n")
  )
