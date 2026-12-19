signature RUST = sig
  datatype target = Literal of string | Output of string
  val scan : string * string -> (Core.location * string * target) list
end

structure Rust :> RUST = struct
  open Cursor
  datatype target = Literal of string | Output of string
  datatype token = T of string | S of string
  fun word c = Char.isAlphaNum c orelse c = #"_" orelse Char.ord c > 127

  fun tokens file =
    let val t = start file
        fun block n =
          if n = 0 then () else
          case take t of
            #"*" => block (if accept t #"/" then n-1 else n)
          | #"/" => block (if accept t #"*" then n+1 else n)
          | _ => block n
        fun raw hashes acc =
          let val part = until t (fn c => c = #"\"")
              val () = ignore (take t)
              val suffix = until t (fn c => c <> #"#")
          in if size suffix >= size hashes then String.concat (rev (part::acc))
             else raw hashes (suffix::"\""::part::acc) end
        fun loop acc =
          let val p = pos t
              fun emit x = loop ((p,x)::acc)
          in case peek t 0 of
            NONE => rev acc
          | SOME #"/" =>
              (ignore (take t);
               if accept t #"/" then (ignore (until t (fn c => c = #"\n")); loop acc)
               else if accept t #"*" then (block 1; loop acc)
               else emit (T "/"))
          | SOME #"\"" => emit (S (string t (take t)))
          | SOME #"'" =>
              (* Skip quoted characters, leaving lifetime names as identifiers. *)
              (ignore (take t);
               if peek t 0 = SOME #"\\" then ignore (string t #"'")
               else if peek t 1 = SOME #"'" then (ignore (take t); ignore (take t)) else ();
               emit (T "'"))
          | SOME c =>
              if word c then
                let val w = until t (not o word)
                in if w = "r" orelse w = "br" orelse w = "cr" then
                     let val hashes = until t (fn x => x <> #"#")
                     in if accept t #"\"" then emit (S (raw hashes [])) else emit (T w) end
                   else emit (T w) end
              else if Char.isSpace c then (ignore (take t); loop acc)
              else emit (T (str (take t)))
          end
    in loop [] end

  fun scan file =
    let fun includeName w = List.exists (fn k => k = w) ["include","include_str","include_bytes"]
        fun literal p s =
          if String.isSubstring "\\" s then bad p "escaped Rust path unsupported" else Literal s
        fun ending p xs =
          case xs of (_,T ")")::rest => rest
                   | (_,T ",")::(_,T ")")::rest => rest
                   | _ => bad p "unsupported include expression"
        fun loop ([],_,acc) = rev acc
          | loop ((p,T "#")::(_,T "[")::(_,T "path")::xs,mods,acc) =
              if not (null mods) then bad p "ambiguous path in inline module"
              else (case xs of (_,T "=")::(_,S path)::(_,T "]")::rest =>
                      loop (rest,mods,(p,"source-import",literal p path)::acc)
                    | _ => bad p "unsupported path attribute")
          | loop ((p,T "cfg_attr")::(_,T "(")::xs,mods,acc) =
              let fun inspect ((_,T "]")::_) = ()
                    | inspect ((_,T "path")::(_,T "=")::_) = bad p "conditional path unsupported"
                    | inspect (_::rest) = inspect rest
                    | inspect [] = ()
              in inspect xs; loop (xs,mods,acc) end
          | loop ((p,T w)::(_,T "!")::xs,mods,acc) =
              if not (includeName w) then loop (xs,mods,acc)
              else let val kind = if w = "include" then "source-import" else "data-import"
                   in case xs of
                     (_,T "(")::(_,S s)::rest =>
                       loop (ending p rest,mods,(p,kind,literal p s)::acc)
                   | (_,T "(")::(_,T "concat")::(_,T "!")::(_,T "(")::
                     (_,T "env")::(_,T "!")::(_,T "(")::(_,S "OUT_DIR")::(_,T ")")::
                     (_,T ",")::(_,S suffix)::rest =>
                       if String.isPrefix "/" suffix then
                         loop (ending p (ending p rest),mods,
                           (p,"generated-input",Output (Relative.checked p (String.extract (suffix,1,NONE))))::acc)
                       else bad p "expected OUT_DIR suffix"
                   | _ => bad p "unresolved Rust inclusion"
                   end
          | loop ((_,T "mod")::_::(_,T "{")::rest,mods,acc) = loop (rest,1::mods,acc)
          | loop ((_,T "{")::rest,n::ns,acc) = loop (rest,(n+1)::ns,acc)
          | loop ((_,T "}")::rest,n::ns,acc) = loop (rest,if n = 1 then ns else (n-1)::ns,acc)
          | loop (_::rest,mods,acc) = loop (rest,mods,acc)
    in loop (tokens file,[],[]) end
end
