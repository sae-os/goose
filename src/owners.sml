structure Paths = RedBlackMapFn (struct type ord_key = string val compare = String.compare end)

structure Relative = struct
  fun join "." s = s | join p s = p ^ "/" ^ s
  fun dir s = case OS.Path.dir s of "" => "." | d => d
  fun loc file = {file=file,line=1,column=1}
  fun checked p s =
    case Core.path s of SOME x => x | NONE => Core.reject "E110" p "invalid relative path"
  fun root p "." = "." | root p s = checked p s
  fun resolve p base s =
    let fun step ("",xs) = xs
          | step (".",xs) = xs
          | step ("..",[]) = Core.reject "E111" p "dependency escapes root"
          | step ("..",_::xs) = xs
          | step (x,xs) = x::xs
        val parts = String.fields (fn c => c = #"/") (join base s)
    in if s = "" orelse String.isPrefix "/" s then Core.reject "E111" p "invalid reference"
       else case rev (List.foldl step [] parts) of
         [] => "." | xs => checked p (String.concatWith "/" xs)
    end
  fun nearest f path =
    case f path of SOME x => SOME x
    | NONE => if path = "." then NONE else nearest f (dir path)
end

signature OWNERS = sig
  type t
  val declarations : t -> string list
  val empty : t
  val decode : Sexp.tree -> t
  val split : Sexp.tree -> Sexp.tree * t
  val merge : t * t -> t
  val validate : (Core.id -> bool) -> t -> unit
  val owner : t -> Core.location -> string -> Core.id
  val output : t -> Core.location -> string -> string -> Core.id
  val repositories : t -> string list
end

structure Owners :> OWNERS = struct
  open Core Sexp
  type binding = id * location
  type t = {outputs:binding Paths.map,paths:binding Paths.map,repos:unit Paths.map}
  val empty : t = {outputs=Paths.empty,paths=Paths.empty,repos=Paths.empty}
  fun merge ({paths=a,repos=r,outputs=u}:t,{paths=b,repos=s,outputs=v}:t) =
    let fun combine ((x,p),(y,q)) =
          if name x = name y then (x,p)
          else reject "E112" q ("ownership conflicts with " ^ display p)
    in {outputs=Paths.unionWith combine (u,v),paths=Paths.unionWith combine (a,b),repos=Paths.unionWith (fn _ => ()) (r,s)} end
  fun artifact base path = base ^ "\000" ^ path
  fun output ({outputs,...}:t) p base path =
    case Paths.find (outputs,artifact base path) of
      SOME (x,_) => x | NONE => reject "E115" p ("undeclared output " ^ base ^ "/" ^ path)
  fun add ((p,Form [(_,Atom "generated"),(_,Quoted base),(_,Quoted path),(_,Quoted c)]),acc) =
        let val k = artifact (Relative.root p base) (Relative.checked p path)
            val x = case id c of SOME x => x | NONE => reject "E110" p "invalid output owner"
        in merge (acc,{outputs=Paths.singleton (k,(x,p)),paths=Paths.empty,repos=Paths.empty}) end
    | add ((p,Form [(_,Atom "own"),(_,Quoted path),(_,Quoted component)]),acc) =
        let val key = Relative.root p path
            val c = case id component of SOME x => x | NONE => reject "E110" p "invalid owner"
        in merge (acc,{outputs=Paths.empty,paths=Paths.singleton (key,(c,p)),repos=Paths.empty}) end
    | add ((p,Form [(_,Atom "repository"),(_,Quoted path)]),acc) =
        merge (acc,{outputs=Paths.empty,paths=Paths.empty,repos=Paths.singleton (Relative.checked p path,())})
    | add ((p,_),_) = reject "E110" p "invalid ownership declaration"
  fun decode (_,Form ((_,Atom "owners")::(_,Form [(_,Atom "format"),(_,Atom "1")])::xs)) =
        List.foldl add empty xs
    | decode (p,_) = reject "E110" p "expected owners with (format 1)"
  fun split (p,Form (tag::version::xs)) =
        let fun mapping (_,Form ((_,Atom k)::_)) = k = "own" orelse k = "repository" orelse k = "generated"
              | mapping _ = false
            val (bindings,rules) = List.partition mapping xs
        in ((p,Form (tag::version::rules)),List.foldl add empty bindings) end
    | split t = (t,empty)
  fun validate known ({paths,outputs,...}:t) =
    let fun check (c,p) = if known c then () else reject "E113" p ("unknown owner " ^ name c)
    in Paths.app check paths; Paths.app check outputs end
  fun declarations ({paths,outputs,repos}:t) =
    let fun items tag bindings = map (fn (k,(v,_)) => tag ^ " " ^ k ^ " " ^ name v)
                                     (Paths.listItemsi bindings)
    in items "own" paths @ items "generated" outputs @
       map (fn k => "repository " ^ k) (Paths.listKeys repos) end
  fun repositories ({repos,...}:t) = Paths.listKeys repos
  fun owner ({paths,...}:t) p file =
    case Relative.nearest (fn k => Paths.find (paths,k)) file of
      SOME (x,_) => x | NONE => reject "E114" p ("unowned path " ^ file)
end
