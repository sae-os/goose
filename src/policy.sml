signature POLICY = sig
  datatype severity = Error | Warning | Off
  type t
  val metric : t -> string -> string
  val settings : t -> string list
  val decode : Sexp.tree -> t
  val components : t -> string list
  val known : t -> Core.id -> bool
  val owners : t -> Owners.t
  val observations : t -> Sexp.tree -> Core.observation list
  val severity : t -> severity
  val permits : t -> Core.edge -> bool
end

structure Policy :> POLICY = struct
  open Core Sexp
  datatype severity = Error | Warning | Off
  structure Names = RedBlackSetFn (struct type ord_key = string val compare = String.compare end)
  type t = {components:Names.set, rules:Names.set, cycles:severity, levels:string Paths.map, owners:Owners.t}
  fun components ({components,...}:t) = Names.listItems components
  fun known ({components,...}:t) c = Names.member (components,name c)
  fun owners ({owners,...}:t) = owners
  fun severity ({cycles,...}:t) = cycles
  fun key (a,b,k) = String.concatWith "/" (map name [a,b,k])
  fun permits ({rules,...}:t) e = Names.member (rules,key e)
  val metrics = ["fan-in","fan-out","instability","depth",
                 "transitive-dependencies","transitive-dependents"]
  fun metric ({levels,...}:t) k = getOpt (Paths.find (levels,k),"error")
  fun settings (t as {rules,cycles,owners,...}:t) =
    let val mode = case cycles of Error => "error" | Warning => "warning" | Off => "off"
    in ["cycles " ^ mode] @ map (fn k => "metric " ^ k ^ " " ^ metric t k) metrics @
       map (fn c => "component " ^ c) (components t) @
       map (fn r => "allow " ^ r) (Names.listItems rules) @ Owners.declarations owners end
  fun bad p = reject "E100" p
  fun identifier p s =
    case id s of SOME x => x | NONE => bad p "invalid identifier"
  fun body tag (p,Form ((_,Atom t)::(_,Form [(_,Atom "format"),(_,Atom "1")])::xs)) =
        if t = tag then xs else bad p ("expected " ^ tag)
    | body tag (p,_) = bad p ("expected " ^ tag ^ " with leading (format 1)")
  fun component (p,Quoted s) = identifier p s
    | component (p,_) = bad p "expected quoted component"
  fun edge names (a,b,k) =
    let fun known (x as (p,_)) =
          let val c = component x
          in if Names.member (names,name c) then c else bad p ("unknown component " ^ name c) end
        val kind = case k of (p,Atom s) => identifier p s
                           | (p,_) => bad p "expected dependency kind"
    in (known a,known b,kind) end
  fun unique set p s =
    if Names.member (set,s) then bad p ("duplicate declaration " ^ s)
    else Names.add (set,s)

  fun decode (root as (loc,_)) =
    let
      val (tree,mappings) = Owners.split root
      val forms = body "policy" tree
      fun declare ((p,Form [(_,Atom "component"),x]),set) =
            unique set p (name (component x))
        | declare (_,set) = set
      val names = List.foldl declare Names.empty forms
      val () = Owners.validate (fn c => Names.member (names,name c)) mappings
      fun setting ((p,Form [(_,Atom "metric"),(_,Atom k),(_,Atom level)]),m) =
            if not (List.exists (fn x => k = x) metrics) then bad p "unknown metric"
            else if Paths.inDomain (m,k) then bad p "duplicate metric"
            else if List.exists (fn x => x = level) ["error","warning","info"]
                 then Paths.insert (m,k,level) else bad p "invalid metric severity"
        | setting (_,m) = m
      val levels = List.foldl setting Paths.empty forms
      fun rule ((p,Form [(_,Atom "allow"),a,b,k]),(set,mode)) =
            (unique set p (key (edge names (a,b,k))),mode)
        | rule ((_,Form [(_,Atom "metric"),(_,Atom _),(_,Atom _)]),acc) = acc
        | rule ((_,Form [(_,Atom "component"),_]),acc) = acc
        | rule ((p,Form [(_,Atom "cycles"),(_,Atom value)]),(set,mode)) =
            if Option.isSome mode then bad p "duplicate cycles setting"
            else (set,SOME (case value of "error" => Error | "warning" => Warning
                                         | "off" => Off | _ => bad p "invalid cycle severity"))
        | rule ((p,_),_) = bad p "unknown or malformed policy declaration"
      val (rules,mode) = List.foldl rule (Names.empty,NONE) forms
    in if Names.isEmpty names then bad loc "expected at least one component"
       else {levels=levels,owners=mappings,components=names,rules=rules,cycles=Option.getOpt (mode,Error)}
    end

  fun positive (p,Atom s) =
        ((case (if CharVector.all Char.isDigit s then Int.fromString s else NONE) of
           SOME n => if n > 0 then n else bad p "expected positive integer"
         | NONE => bad p "invalid integer")
        handle Overflow => bad p "integer out of range")
    | positive (p,_) = bad p "expected integer"
  fun observations ({components,...}:t) root =
    let fun item (p,Form [(_,Atom "edge"),a,b,k,(q,Quoted file),l,c]) =
              let val f = case path file of SOME s => s | NONE => bad q "invalid source path"
              in {edge=edge components (a,b,k),input=p,
                  site={file=f,line=positive l,column=positive c}} end
          | item (p,_) = bad p "unknown or malformed observation"
    in map item (body "observations" root) end
end
