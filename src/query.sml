structure Query = struct
  open Result
  fun measures xs = Object (map (fn (name,value) => (name,Ratio value)) xs)
  fun groupOf groups v =
    getOpt (List.find (fn xs => List.exists (fn x => x = v) xs) groups,[])
  fun stats ({graph,groups,edges,raw,unique,internal,...}:Analysis.t) =
    let val nodes = Graph.nodes graph
        fun isolated x = null (Graph.incoming graph x) andalso null (Graph.outgoing graph x)
        val pairs = List.foldl (fn (x,n) => n + length (Graph.outgoing graph x)) 0 nodes
        fun forbidden ({allowed,sites,...}:Analysis.relationship,n) =
          if allowed then n else n + length sites
    in [("components",Number (length nodes)),("observations",Number raw),
        ("uniqueSites",Number unique),("internal",Number internal),
        ("crossings",Number (raw-internal)),("typedRelationships",Number (length edges)),
        ("directedPairs",Number pairs),("forbiddenSites",Number (List.foldl forbidden 0 edges)),
        ("isolated",strings (List.filter isolated nodes)),("cycles",Array (map strings groups)),
        ("metrics",Object (map (fn (x,ms) => (x,measures ms))
                          (Paths.listItemsi (Analysis.metrics graph))))] end

  fun inspect ({graph,edges,groups,...}:Analysis.t) v =
    let val deps = List.filter (fn e => #src e = v) edges
        val users = List.filter (fn e => #dst e = v) edges
    in [("component",Text v),("cycle",strings (groupOf groups v)),
        ("metrics",measures (valOf (Paths.find (Analysis.metrics graph,v)))),
        ("dependencies",Array (map edge deps)),("dependents",Array (map edge users))] end

  fun impact ({graph,...}:Analysis.t) v =
    let fun item (id,n) = Object [("component",Text id),("distance",Number n)]
    in [("component",Text v),("dependents",Array (map item (Routes.impact graph v)))] end

  fun explain ({graph,edges,...}:Analysis.t) a b alternatives limit =
    let val (paths,cut) =
          if alternatives then Routes.alternatives graph a b limit
          else (case Routes.shortest graph a b of SOME xs => [xs] | NONE => [],false)
        fun hops (x::y::xs) =
              Array (List.mapPartial (fn e =>
                if #src e = x andalso #dst e = y then SOME (edge e) else NONE) edges)
              :: hops (y::xs)
          | hops _ = []
        fun item path = Object [("path",strings path),("distance",Number (length path-1)),
                                ("hops",Array (hops path))]
    in [("from",Text a),("to",Text b),("reachable",Flag (not (null paths))),
        ("truncated",Flag cut),("routes",Array (map item paths))] end
end
