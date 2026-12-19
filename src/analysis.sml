signature ANALYSIS = sig
  type relationship = {src:string,dst:string,kind:string,allowed:bool,sites:Core.location list}
  type t = {policy:Policy.t,graph:Graph.t,raw:int,internal:int,unique:int,
            groups:string list list,edges:relationship list}
  type ratio = int * int
  type metrics = (string * ratio) list Paths.map
  val build : Policy.t -> Core.observation list -> t
  val metrics : Graph.t -> metrics
  val increased : ratio * ratio -> bool
end

structure Analysis :> ANALYSIS = struct
  type relationship = {src:string,dst:string,kind:string,allowed:bool,sites:Core.location list}
  type t = {policy:Policy.t,graph:Graph.t,raw:int,internal:int,unique:int,
            groups:string list list,edges:relationship list}
  type ratio = int * int
  type metrics = (string * ratio) list Paths.map

  fun build policy observations =
    let val graph = Graph.build (Policy.components policy) (map #edge observations)
        fun add ({edge=e as (a,b,k),site,...}:Core.observation,m) =
          let val key = String.concatWith "/" (map Core.name [a,b,k])
              val sites = case Paths.find (m,key) of NONE => Paths.empty | SOME (_,s) => s
          in Paths.insert (m,key,(e,Paths.insert (sites,Core.display site,site))) end
        val buckets = Paths.listItems (List.foldl add Paths.empty observations)
        fun relation ((a,b,k),sites) =
          if Core.name a = Core.name b then NONE else
          SOME {src=Core.name a,dst=Core.name b,kind=Core.name k,
                allowed=Policy.permits policy (a,b,k),sites=Paths.listItems sites}
        fun internal ({edge=(a,b,_),...}:Core.observation) = Core.name a = Core.name b
    in {policy=policy,graph=graph,raw=length observations,
        unique=List.foldl (fn ((_,s),n) => n + Paths.numItems s) 0 buckets,
        internal=length (List.filter internal observations),
        groups=List.filter (fn xs => length xs > 1) (Graph.groups graph),
        edges=List.mapPartial relation buckets} end

  fun increased ((a,b),(c,d)) =
    b > 0 andalso d > 0 andalso
    IntInf.fromInt c * IntInf.fromInt b > IntInf.fromInt a * IntInf.fromInt d

  (* Kosaraju returns source groups first. The reverse pass computes depth
     once per group, with no depth contribution from internal arcs. *)
  fun metrics g =
    let fun reach neighbors v = Paths.numItems (Routes.distances neighbors v)-1
        fun group (vs,(depths,table)) =
          let val representative = hd vs
              fun child (x,n) = case Paths.find (depths,x) of
                                  NONE => n | SOME d => Int.max (n,d+1)
              val depth = List.foldl (fn (v,n) =>
                List.foldl child n (Graph.outgoing g v)) 0 vs
              val deps = reach (Graph.outgoing g) representative
              val users = reach (Graph.incoming g) representative
              fun node (v,m) =
                let val i = length (Graph.incoming g v)
                    val j = length (Graph.outgoing g v)
                in Paths.insert (m,v,[("fan-in",(i,1)),("fan-out",(j,1)),
                      ("depth",(depth,1)),("instability",(j,i+j)),
                      ("transitive-dependencies",(deps,1)),("transitive-dependents",(users,1))]) end
          in (List.foldl (fn (v,m) => Paths.insert (m,v,depth)) depths vs,
              List.foldl node table vs) end
    in #2 (List.foldr group (Paths.empty,Paths.empty) (Graph.groups g)) end
end
