signature DIFF = sig
  type change = {category:string,key:string,old:Result.value,new:Result.value,
                 severity:string,cause:string}
  val structural : bool -> Analysis.t -> Analysis.t -> change list
  val render : change -> Result.value
  val different : Policy.t -> Policy.t -> bool
end

structure Diff :> DIFF = struct
  open Result
  type change = {category:string,key:string,old:value,new:value,severity:string,cause:string}
  fun render ({category,key,old,new,severity,cause}:change) =
    Object [("category",Text category),("key",Text key),("before",old),("after",new),
            ("severity",Text severity),("cause",Text cause)]
  fun different a b = Policy.settings a <> Policy.settings b
  fun change category key old new severity cause =
    {category=category,key=key,old=old,new=new,severity=severity,cause=cause}

  fun keys m n = Paths.listKeys (Paths.unionWith (fn (a,_) => a) (m,n))
  fun set items = List.foldl (fn (x,m) => Paths.insert (m,x,())) Paths.empty items
  fun membership category cause xs ys =
    let val a = set xs and b = set ys
        fun item k =
          let val x = Paths.inDomain (a,k) and y = Paths.inDomain (b,k)
          in if x = y then NONE else SOME (change category k (Flag x) (Flag y) "info" cause) end
    in List.mapPartial item (keys a b) end

  fun typed ({src,dst,kind,...}:Analysis.relationship) =
    src ^ " -> " ^ dst ^ " (" ^ kind ^ ")"
  fun evidence exact edges =
    let fun edge (e:Analysis.relationship,m) =
          let fun add (site:Core.location,acc) =
                let val key = typed e ^ " @ " ^ (if exact then Core.display site else #file site)
                    val n = case Paths.find (acc,key) of SOME (i,_) => i | NONE => 0
                in Paths.insert (acc,key,(n+1,#allowed e)) end
          in List.foldl add m (#sites e) end
    in List.foldl edge Paths.empty edges end

  fun compareSites exact xs ys =
    let val left = evidence exact xs and right = evidence exact ys
        fun item (k,acc) =
          let val (x,okX) = getOpt (Paths.find (left,k),(0,true))
              val (y,okY) = getOpt (Paths.find (right,k),(0,true))
              val f = if okX then 0 else x
              val g = if okY then 0 else y
              val cause = if x = y then "policy"
                          else if x > 0 andalso y > 0 andalso okX <> okY then "mixed"
                          else "observations"
              val rest = if f = g then acc else
                change "forbidden" k (Number f) (Number g)
                  (if g > f then "error" else "info") cause :: acc
          in if x = y then rest else
               change "evidence" k (Number x) (Number y) "info" "observations" :: rest end
    in List.foldr item [] (keys left right) end

  fun structural exact (a:Analysis.t) (b:Analysis.t) =
    let fun groups s = map (String.concatWith ", ") s
        fun settings cfg = map (String.translate (fn #"\000" => " / " | c => str c))
                               (Policy.settings cfg)
    in membership "component" "policy" (Graph.nodes (#graph a)) (Graph.nodes (#graph b)) @
       membership "setting" "policy" (settings (#policy a)) (settings (#policy b)) @
       membership "relationship" "observations" (map typed (#edges a)) (map typed (#edges b)) @
       membership "cycle-group" "observations" (groups (#groups a)) (groups (#groups b)) @
       compareSites exact (#edges a) (#edges b)
    end
end
