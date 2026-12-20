structure Resolution = struct
  open Scan
  type entry = {tag:string,scope:string,key:string,value:string}
  type t = entry list
  val empty : t = []
  fun decode tree =
    let open Sexp
        fun entry (p,Form [(_,Atom tag),(_,Quoted dir),(_,Quoted k),(_,Quoted v)]) =
              let val scope = Relative.root p dir
                  val () = if Language.member ["runtime","bind","external","generated","map","input","search"] tag
                           then () else bad p "unknown resolution rule"
                  val value = case tag of
                    "runtime" => if scope="." orelse not (String.isPrefix "python:read-" k) then bad p "runtime needs a file and read key" else clean p v
                  |
                    "map" => Relative.checked p v
                  | "input" => Relative.checked p v
                  | "search" => Relative.root p v
                  | "bind" => clean p v
                  | _ => if Option.isSome (Core.id v) then v else bad p "invalid provider"
              in {tag=tag,scope=scope,key=clean p k,value=value} end
          | entry (p,_) = bad p "expected (rule scope key value)"
        fun add (item,(seen,acc)) =
          let val e as {tag,scope,key,value} = entry item
              val k = frame [tag,scope,key,if tag="search" orelse tag="input" then value else ""]
          in case Paths.find (seen,k) of
             SOME x => if x=value then (seen,acc) else bad (#1 item) "conflicting resolution"
           | NONE => (Paths.insert (seen,k,value),e::acc) end
    in case tree of
      (_,Form ((_,Atom "resolution")::(_,Form [(_,Atom "format"),(_,Atom "1")])::xs)) =>
        rev (#2 (List.foldl add (Paths.empty,[]) xs))
    | (p,_) => bad p "expected resolution with (format 1)" end
  fun within "." _ = true
    | within scope f = scope=f orelse String.isPrefix (scope ^ "/") f
  fun lookup (cfg:t) tag file k =
    let fun choose ({tag=t,scope,key,value},best) =
          if t=tag andalso key=k andalso within scope file andalso
             (if scope="." then 0 else size scope) >= #1 best then ((if scope="." then 0 else size scope),SOME value) else best
    in #2 (List.foldl choose (0,NONE) cfg) end
  fun roots (cfg:t) file lang =
    List.mapPartial (fn {tag,scope,key,value} =>
      if tag="search" andalso within scope file andalso key=lang then SOME value else NONE) cfg
  fun external (cfg:t) file lang key =
    let val query = lang ^ ":" ^ key
        fun matches s = s=query orelse
          (String.isSuffix "*" s andalso size s > size lang+2 andalso
           ends ["/","."] (take (size s-1) s) andalso String.isPrefix (take (size s-1) s) query)
        fun choose ({tag,scope,key,value},(rank,best)) =
          let val r = (if scope="." then 0 else size scope,size key)
          in if tag="external" andalso within scope file andalso matches key andalso
                (Int.compare (#1 r,#1 rank) = GREATER orelse
                 (#1 r = #1 rank andalso #2 r > #2 rank))
             then (r,SOME value) else (rank,best) end
    in #2 (List.foldl choose ((0,0),NONE) cfg) end
  fun settings (cfg:t) =
    let fun item ({scope,tag,key,value}:entry) = frame [tag,scope,key,value]
        val (roots,other) = List.partition (fn e => #tag e = "search") cfg
    in sorted (map item other) @ map item roots end
end
