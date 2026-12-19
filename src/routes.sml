signature ROUTES = sig
  val distances : (string -> string list) -> string -> int Paths.map
  val impact : Graph.t -> string -> (string * int) list
  val shortest : Graph.t -> string -> string -> string list option
  val alternatives : Graph.t -> string -> string -> int option -> string list list * bool
end

structure Routes :> ROUTES = struct
  fun distances neighbors start =
    let val seen = ref (Paths.singleton (start,0))
        fun enqueue d (v,queue) =
          if Paths.inDomain (!seen,v) then queue
          else (seen := Paths.insert (!seen,v,d); v::queue)
        fun layer [] _ = !seen
          | layer vs d =
              layer (List.foldl (fn (v,q) => List.foldl (enqueue d) q (neighbors v)) [] vs) (d+1)
    in layer [start] 1 end

  fun impact g v =
    ListMergeSort.sort (fn ((x,d),(y,e)) => d > e orelse (d = e andalso x > y))
      (List.filter (fn (_,n) => n > 0) (Paths.listItemsi (distances (Graph.incoming g) v)))

  fun shortest g a b =
    let val dist = distances (Graph.incoming g) b
        fun follow v 0 = [v]
          | follow v n =
              let val next = List.find (fn w => Paths.find (dist,w) = SOME (n-1))
                                       (Graph.outgoing g v)
              in v :: follow (valOf next) (n-1) end
    in Option.map (follow a) (Paths.find (dist,a)) end

  (* Iterative deepening gives shortest-first results without storing a
     frontier of complete paths. Reverse distances prune impossible branches. *)
  fun alternatives g a b limit =
    let val dist = distances (Graph.incoming g) b
        val found = ref []
        val count = ref 0
        val deeper = ref false
        exception Truncated
        fun emit path =
          if limit = SOME (!count) then raise Truncated
          else (found := rev path :: !found; count := !count + 1)
        fun visit seen path left v =
          if Paths.inDomain (seen,v) then ()
          else case Paths.find (dist,v) of
            NONE => ()
          | SOME d =>
              if d > left then deeper := true
              else if v = b then (if left = 0 then emit (v::path) else ())
              else List.app (visit (Paths.insert (seen,v,())) (v::path) (left-1))
                            (Graph.outgoing g v)
        val bound = Paths.numItems dist
        fun search depth =
          if depth >= bound then ()
          else (deeper := false; visit Paths.empty [] depth a;
                if !deeper then search (depth+1) else ())
        val truncated = (Option.app search (Paths.find (dist,a)); false)
                        handle Truncated => true
    in (rev (!found),truncated) end
end
