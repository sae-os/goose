signature ENGINE = sig
  datatype finding = Forbidden of Core.observation | Cycle of Policy.severity * string list
  val check : Policy.t -> Core.observation list -> finding list
  val error : finding -> bool
  val describe : finding -> Core.diagnostic
end

structure Engine :> ENGINE = struct
  open Core
  datatype finding = Forbidden of observation | Cycle of Policy.severity * string list
  fun error (Cycle (Policy.Warning,_)) = false
    | error _ = true
  fun describe (Forbidden {edge=(a,b,k),site,...}) =
        {code="E201",message="forbidden dependency " ^ name a ^ " -> " ^ name b ^
          " (" ^ name k ^ ")",at=SOME site}
    | describe (Cycle (severity,nodes)) =
        {code=if severity = Policy.Warning then "W202" else "E202",
         message="dependency cycle " ^ String.concatWith " -> " nodes,at=NONE}

  (* Evidence identity excludes the line in the observations document. *)
  structure Sites = RedBlackMapFn (struct
    type ord_key = string * int * int
    fun compare ((x,l,c),(y,m,d)) =
      case String.compare (x,y) of
        EQUAL => (case Int.compare (l,m) of EQUAL => Int.compare (c,d) | ord => ord)
      | ord => ord
  end)

  fun check policy observations =
    let
      fun inspect (o' as {edge=e as (a,b,k),site={file,line,column},...}:observation,acc) =
        if name a = name b orelse Policy.permits policy e then acc
        else let val key = String.concatWith "/" [name a,name b,name k,file]
             in Sites.insert (acc,(key,line,column),Forbidden o') end
      val direct = Sites.listItems (List.foldl inspect Sites.empty observations)
      val cycles = case Policy.severity policy of
          Policy.Off => []
        | mode => map (fn path => Cycle (mode,path)) (Graph.cycles (map #edge observations))
    in direct @ cycles end
end
