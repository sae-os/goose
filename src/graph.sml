signature GRAPH = sig
  type t
  val build : string list -> Core.edge list -> t
  val outgoing : t -> string -> string list
  val incoming : t -> string -> string list
  val groups : t -> string list list
  val nodes : t -> string list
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

  type t = {forward:Set.set Map.map,backward:Set.set Map.map,parts:Set.set list}
  fun outgoing ({forward,...}:t) v = Set.listItems (neighbors forward v)
  fun incoming ({backward,...}:t) v = Set.listItems (neighbors backward v)
  fun groups ({parts,...}:t) = map Set.listItems parts
  fun nodes ({forward,...}:t) = Map.listKeys forward

  fun build names edges =
    let
      val initial = List.foldl (fn (v,g) => Map.insert (g,v,Set.empty)) Map.empty names
      val (g,r) = List.foldl add (initial,initial) edges
      val finished = ref Set.empty
      val order = ref []
      val () = Map.appi (fn (v,_) =>
        walk g finished (fn x => order := x :: !order) v) g
      val seen = ref Set.empty
      fun component v =
        let val group = ref Set.empty
            val () = walk r seen (fn x => group := Set.add (!group,x)) v
        in if Set.isEmpty (!group) then NONE else SOME (!group) end
    in {forward=g,backward=r,parts=List.mapPartial component (!order)} end

  fun cycles edges =
    let val {forward,parts,...} = build [] edges
    in List.mapPartial (fn group => if Set.numItems group < 2 then NONE
                                    else SOME (witness forward group)) parts end
end
