signature CARGO = sig
  type reference = Core.location * string
  val scan : (string * string) list -> reference list
end

structure Cargo :> CARGO = struct
  open Cursor
  datatype token = Key of string | Value of string | Mark of char | NL
  fun tokens file =
    let val t = start file
        fun loop acc =
          let val p = pos t
              fun emit x = loop ((p,x)::acc)
          in case peek t 0 of
            NONE => rev acc
          | SOME #"\n" => (ignore (take t); emit NL)
          | SOME #"#" => (ignore (until t (fn x => x = #"\n")); loop acc)
          | SOME c =>
            if Char.isSpace c then (ignore (take t); loop acc)
            else if Char.contains "\"'" c then
              let val s = string t (take t)
              in if String.isSubstring "\n" s then bad p "multiline TOML strings unsupported"
                 else emit (Value s) end
            else if Char.contains "[]=,.{}" c then emit (Mark (take t))
            else emit (Key (until t (fn x => Char.isSpace x orelse Char.contains "[]=,.{}#\"'" x)))
          end
    in loop [] end

  fun key (_,Key s) = s
    | key (p,Value s) = if String.isSubstring "\\" s then bad p "escaped key unsupported" else s
    | key (p,_) = bad p "expected TOML key"
  fun dotted (x::(_,Mark #".")::xs) =
        let val (rest,tail) = dotted xs in (key x::rest,tail) end
    | dotted (x::xs) = ([key x],xs)
    | dotted [] = bad (Relative.loc "Cargo.toml") "missing key"

  (* Group multiline arrays and inline tables before interpreting assignments. *)
  fun statements file =
    let fun loop ([],[],acc,out) = rev (if null acc then out else rev acc::out)
          | loop ([],_,(p,_)::_,_) = bad p "unclosed TOML group"
          | loop ([],_,[],_) = bad (Relative.loc (#1 file)) "missing value"
          | loop ((_,NL)::xs,stack,acc,out) =
              if null stack andalso not (null acc) then loop (xs,[],[],rev acc::out)
              else loop (xs,stack,acc,out)
          | loop ((x as (p,t))::xs,stack,acc,out) =
              let val next = case t of
                    Mark #"[" => #"]"::stack | Mark #"{" => #"}"::stack
                  | Mark c => if c = #"]" orelse c = #"}" then
                      (case stack of d::ds => if c = d then ds else bad p "unbalanced TOML"
                       | [] => bad p "unmatched delimiter") else stack
                  | _ => stack
              in loop (xs,next,x::acc,out) end
    in loop (tokens file,[],[],[]) end

  datatype spec = Local of string | Inherit | External
  fun attributes p xs =
    let fun loop ([],0,acc,out) = rev (rev acc::out)
          | loop ([],_,_,_) = bad p "invalid inline table"
          | loop ((_,Mark #",")::rest,0,acc,out) = loop (rest,0,[],rev acc::out)
          | loop ((x as (_,t))::rest,n,acc,out) =
              loop (rest,case t of Mark #"[" => n+1 | Mark #"]" => n-1 | _ => n,x::acc,out)
        fun field [(q,k),(_,Mark #"="),(_,v)] =
              (case (key (q,k),v) of
                ("path",Value path) => SOME (Local path)
              | ("workspace",Key "true") => SOME Inherit
              | ("path",_) => bad q "invalid dependency path"
              | ("workspace",_) => bad q "invalid workspace reference"
              | _ => NONE)
          | field (x::(_,Mark #"=")::(_,Mark #"[")::_) =
              if List.exists (fn s => s = key x) ["path","workspace"]
              then bad p "invalid dependency value" else NONE
          | field _ = bad p "unsupported dependency field"
    in case List.mapPartial field (loop (xs,0,[],[])) of
         [] => External | [x] => x | _ => bad p "ambiguous dependency source" end

  fun parse (file,text) =
    let val workspace = ref false
        val section = ref []
        val deps = ref []
        fun dependency x = List.exists (fn s => x = s)
          ["dependencies","dev-dependencies","build-dependencies",
           "dev_dependencies","build_dependencies"]
        fun assign p keys vs =
          let val (shared,keys) = case keys of
                "workspace"::rest => (true,rest)
              | "target"::_::rest => (false,rest)
              | _ => (false,keys)
              fun save name spec =
                case (shared,spec) of
                  (true,Inherit) => bad p "workspace cannot inherit its own dependency"
                | _ => deps := (shared,name,p,spec):: !deps
          in case keys of
            kind::name::tail =>
              if dependency kind then
                (case (tail,vs) of
                  ([],[(_,Value _)]) => save name External
                | ([],(_,Mark #"{")::fields) =>
                    (case rev fields of (_,Mark #"}")::rest =>
                       save name (attributes p (rev rest))
                     | _ => bad p "invalid dependency table")
                | ([attr],_) => save name (attributes p ((p,Key attr)::(p,Mark #"=")::vs))
                | _ => bad p "unsupported dependency declaration")
              else if kind = "patch" orelse kind = "replace" orelse
                      (kind = "package" andalso name = "workspace")
                   then bad p "unsupported Cargo resolution directive" else ()
          | [kind] => if dependency kind then bad p "unsupported dependency table" else ()
          | _ => () end
        fun statement ((p,Mark #"[")::xs) =
              let val (array,rest) = case xs of (_,Mark #"[")::ys => (true,ys) | _ => (false,xs)
                  val (keys,tail) = dotted rest
                  val () = case (array,tail) of
                      (false,[(_,Mark #"]")]) => ()
                    | (true,[(_,Mark #"]"),(_,Mark #"]")]) => ()
                    | _ => bad p "invalid TOML section"
              in section := keys;
                 if List.take (keys,1) = ["workspace"]
                 then workspace := true else () end
          | statement (xs as (p,_)::_) =
              (case dotted xs of (ks,(_,Mark #"=")::vs) => assign p (!section @ ks) vs
               | _ => bad p "invalid TOML assignment")
          | statement [] = ()
    in List.app statement (statements (file,text));
       (Relative.dir file,!workspace,rev (!deps)) end

  type reference = Core.location * string
  fun scan files =
    let val parsed = map parse files
        fun target p base path = Relative.join (Relative.resolve p base path) "Cargo.toml"
        fun register ((base,true,ds),acc) =
              let fun add ((true,n,p,Local s),m) =
                      (case Paths.find (m,n) of
                         SOME (SOME _) => bad p "duplicate workspace dependency path"
                       | _ => Paths.insert (m,n,SOME (target p base s)))
                    | add ((true,n,_,External),m) =
                        if Paths.inDomain (m,n) then m else Paths.insert (m,n,NONE)
                    | add (_,m) = m
              in Paths.insert (acc,base,List.foldl add Paths.empty ds) end
          | register (_,acc) = acc
        val roots = List.foldl register Paths.empty parsed
        fun refs (base,_,ds) =
          let fun resolve (false,_,p,Local s) = SOME (p,target p base s)
                | resolve (false,n,p,Inherit) =
                    (case Relative.nearest (fn d => Paths.find (roots,d)) base of
                      NONE => bad p "missing workspace"
                    | SOME m => (case Paths.find (m,n) of
                        NONE => bad p ("missing workspace dependency " ^ n)
                      | SOME result => Option.map (fn path => (p,path)) result))
                | resolve _ = NONE
          in List.mapPartial resolve ds end
    in List.concat (map refs parsed) end
end
