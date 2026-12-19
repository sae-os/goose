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
  val empty : t
  val decode : Sexp.tree -> t
  val split : Sexp.tree -> Sexp.tree * t
  val merge : t * t -> t
  val validate : (Core.id -> bool) -> t -> unit
  val owner : t -> Core.location -> string -> Core.id
  val repositories : t -> string list
end

structure Owners :> OWNERS = struct
  open Core Sexp
  type binding = id * location
  type t = {paths:binding Paths.map,repos:unit Paths.map}
  val empty : t = {paths=Paths.empty,repos=Paths.empty}
  fun merge ({paths=a,repos=r}:t,{paths=b,repos=s}:t) =
    let fun combine ((x,p),(y,q)) =
          if name x = name y then (x,p)
          else reject "E112" q ("ownership conflicts with " ^ display p)
    in {paths=Paths.unionWith combine (a,b),repos=Paths.unionWith (fn _ => ()) (r,s)} end
  fun add ((p,Form [(_,Atom "own"),(_,Quoted path),(_,Quoted component)]),acc) =
        let val key = Relative.root p path
            val c = case id component of SOME x => x | NONE => reject "E110" p "invalid owner"
        in merge (acc,{paths=Paths.singleton (key,(c,p)),repos=Paths.empty}) end
    | add ((p,Form [(_,Atom "repository"),(_,Quoted path)]),acc) =
        merge (acc,{paths=Paths.empty,repos=Paths.singleton (Relative.checked p path,())})
    | add ((p,_),_) = reject "E110" p "invalid ownership declaration"
  fun decode (_,Form ((_,Atom "owners")::(_,Form [(_,Atom "format"),(_,Atom "1")])::xs)) =
        List.foldl add empty xs
    | decode (p,_) = reject "E110" p "expected owners with (format 1)"
  fun split (p,Form (tag::version::xs)) =
        let fun mapping (_,Form ((_,Atom k)::_)) = k = "own" orelse k = "repository"
              | mapping _ = false
            val (bindings,rules) = List.partition mapping xs
        in ((p,Form (tag::version::rules)),List.foldl add empty bindings) end
    | split t = (t,empty)
  fun validate known ({paths,...}:t) =
    Paths.app (fn (c,p) => if known c then () else reject "E113" p ("unknown owner " ^ name c)) paths
  fun repositories ({repos,...}:t) = Paths.listKeys repos
  fun owner ({paths,...}:t) p file =
    case Relative.nearest (fn k => Paths.find (paths,k)) file of
      SOME (x,_) => x | NONE => reject "E114" p ("unowned path " ^ file)
end
