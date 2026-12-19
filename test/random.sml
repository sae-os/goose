(* Independent all-pairs oracle for small graphs. Keep the seed fixed so
   a failing graph is reproducible on both supported Linux platforms. *)
local
  val seed = ref (0wx75A3:Word32.word)
  fun random n =
    (seed := Word32.+ (Word32.* (!seed,0w1664525),0w1013904223);
     Word32.toInt (Word32.mod (Word32.>> (!seed,0w8),Word32.fromInt n)))
  fun trial () =
    let val n = 2 + random 8
        val ids = List.tabulate (n,fn i => i)
        fun each f = List.app f ids
        fun name i = "n" ^ Int.toString i
        val infinity = n+1
        val d = Array2.array (n,n,infinity)
        fun dist i j = Array2.sub (d,i,j)
        val edges = ref []
        val () = each (fn i => each (fn j =>
          if i = j then Array2.update (d,i,j,0)
          else if random 4 = 0 then
            (Array2.update (d,i,j,1); edges := link (name i,name j) :: !edges)
          else ()))
        val () = each (fn k => each (fn i => each (fn j =>
          Array2.update (d,i,j,Int.min (dist i j,dist i k + dist k j)))))
        val g = Graph.build (map name ids) (!edges)
        fun same i j = dist i j < infinity andalso dist j i < infinity
        fun check i =
          let val affected = Routes.impact g (name i)
              val expected = map name (List.filter (same i) ids)
              val () = assert (List.exists (fn xs => xs = expected) (Graph.groups g))
              fun pair j =
                let val path = Routes.shortest g (name i) (name j)
                    val steps = case path of NONE => infinity | SOME xs => length xs - 1
                    val incoming = List.find (fn (v,_) => v = name j) affected
                in assert (steps = dist i j);
                   assert (Option.map #2 incoming =
                     (if j = i orelse dist j i = infinity then NONE else SOME (dist j i)))
                end
          in each pair end
    in each check end
in
  val () = List.app (fn _ => trial ()) (List.tabulate (100,fn x => x))
  val () = List.app (fn _ =>
    let val text = String.implode (List.tabulate (random 128,fn _ => Char.chr (32 + random 95)))
        fun attempt f = (ignore (f text) handle Core.Invalid _ => ())
    in List.app attempt [makeRefs,pyRefs,shellRefs,nixRefs,fn s => Headers.scan cEnv ("test.c",s)] end)
    (List.tabulate (500,fn i => i))
end
