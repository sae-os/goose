structure Profile = struct
  open Sexp
  fun select NONE NONE = Resolution.empty
    | select NONE (SOME _) = Scan.bad (Relative.loc "--profile") "profile requires --config"
    | select (SOME (p,Form (tag::version::items))) wanted =
        let fun doc xs = Resolution.decode (p,Form (tag::version::xs))
            fun split ((q,Form ((_,Atom "profile")::(_,Quoted name)::xs)),(m,base)) =
                  if Paths.inDomain (m,name) orelse name="" then Scan.bad q "duplicate or empty profile"
                  else (Paths.insert (m,name,doc xs),base)
              | split (x,(m,base)) = (m,x::base)
            val (m,xs) = List.foldl split (Paths.empty,[]) items
            val base = doc (rev xs)
        in case wanted of NONE => base | SOME name =>
          (case Paths.find (m,name) of NONE => Scan.bad p ("unknown profile " ^ name)
           | SOME definitions => base @ definitions) end
    | select (SOME (p,_)) _ = Scan.bad p "invalid configuration"

  (* Unknown predicates retain both branches. *)
  datatype directive = Enter of bool option | ElseIf | Otherwise | Leave | Source
  fun filter classify rows =
    let fun step ((p,line),(stack,acc)) =
          case classify line of
            Enter value => (value::stack,acc)
          | ElseIf => (case stack of [] => Scan.bad p "unexpected elif"
                        | _::xs => (NONE::xs,acc))
          | Otherwise => (case stack of [] => Scan.bad p "unexpected else"
                           | x::xs => (Option.map not x::xs,acc))
          | Leave => (case stack of [] => Scan.bad p "unexpected endif" | _::xs => (xs,acc))
          | Source => (stack,if List.exists (fn x => x=SOME false) stack
                             then acc else (p,line)::acc)
        val (stack,out) = List.foldl step ([],[]) rows
    in if null stack then rev out else Scan.bad (#1 (hd rows)) "unclosed conditional" end
end
