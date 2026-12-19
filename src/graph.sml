signature GRAPH = sig
  (* One closed witness per nontrivial strongly connected component. *)
  val cycles : Core.edge list -> string list list
end

structure Graph :> GRAPH = struct
  structure Key = struct type ord_key = string val compare = String.compare end
  structure Map = RedBlackMapFn (Key)
  structure Set = RedBlackSetFn (Key)
  fun neighbors g v = Option.getOpt (Map.find (g,v),Set.empty)
  fun insert g a b = Map.insert (g,a,Set.add (neighbors g a,b))
  fun add ((a,b,_),(g,r)) =
    let val u = Core.name a and v = Core.name b
    in if u = v then (g,r) else (insert g u v,insert r v u) end

  (* Kosaraju passes. Ordered maps make traversal independent of input order. *)
  fun walk g seen visit v =
    if Set.member (!seen,v) then ()
    else (seen := Set.add (!seen,v);
          Set.app (walk g seen visit) (neighbors g v);
          visit v)

  fun witness g group =
    let
      val start = Set.minItem group
      val seen = ref Set.empty
      exception Found of string list
      fun follow path v =
        if v = start andalso not (null path) then raise Found (rev (v::path))
        else if Set.member (!seen,v) orelse not (Set.member (group,v)) then ()
        else (seen := Set.add (!seen,v);
              Set.app (follow (v::path)) (neighbors g v))
    in (follow [] start; raise Fail "missing cycle in strongly connected component")
       handle Found path => path
    end

  fun cycles edges =
    let
      val (g,r) = List.foldl add (Map.empty,Map.empty) edges
      val finished = ref Set.empty
      val order = ref []
      val () = Map.appi (fn (v,_) =>
        walk g finished (fn x => order := x :: !order) v) g
      val seen = ref Set.empty
      fun component v =
        let val group = ref Set.empty
            val () = walk r seen (fn x => group := Set.add (!group,x)) v
        in if Set.numItems (!group) < 2 then NONE else SOME (witness g (!group)) end
    in List.mapPartial component (!order) end
end
