signature SEXP = sig
  datatype node = Atom of string | Quoted of string | Form of (Core.location * node) list
  type tree = Core.location * node
  val read : string -> string -> tree
end

structure Sexp :> SEXP = struct
  datatype node = Atom of string | Quoted of string | Form of (Core.location * node) list
  type tree = Core.location * node

  fun read file text =
    let
      val i = ref 0
      val line = ref 1
      val col = ref 1
      fun pos () = {file=file,line= !line,column= !col}
      fun bad p = Core.reject "E001" p
      fun peek () = if !i = size text then NONE else SOME (String.sub (text,!i))
      fun take () =
        case peek () of
          NONE => bad (pos ()) "unexpected end of input"
        | SOME c =>
            (i := !i + 1;
             if c = #"\n" then (line := !line + 1; col := 1) else col := !col + 1;
             c)
      fun skip pred =
        case peek () of
          SOME c => if pred c then (ignore (take ()); skip pred) else ()
        | NONE => ()
      fun spaces () =
        (skip Char.isSpace;
         if peek () = SOME #";" then (skip (fn c => c <> #"\n"); spaces ()) else ())
      fun quoted p acc =
        let val start = !i
            val () = skip (fn c => c <> #"\"" andalso c <> #"\\" andalso not (Char.isCntrl c))
            val chunk = String.substring (text,start,!i-start)
        in if !i=size text then bad p "unterminated string" else case take () of
             #"\"" => Quoted (case acc of [] => chunk | _ => String.concat (rev (chunk::acc)))
           | #"\\" =>
               let val c = take ()
               in if Char.contains "\\\"" c then quoted p (str c::chunk::acc)
                  else bad p "invalid escape" end
           | _ => bad p "control character in string"
        end
      fun expr depth =
        let val p = pos ()
        in case peek () of
          NONE => bad p "expected expression"
        | SOME #")" => bad p "unexpected ')'"
        | SOME #"(" =>
            if depth >= 128 then bad p "nesting exceeds 128"
            else (ignore (take ()); (p,items p (depth+1) []))
        | SOME #"\"" => (ignore (take ()); (p,quoted p []))
        | SOME _ =>
            let val start = !i
                val () = skip (fn c => Char.isGraph c andalso not (Char.contains "();\"\\" c))
            in if !i = start then bad p "invalid atom"
               else (p,Atom (String.substring (text,start,!i-start))) end
        end
      and items p depth acc =
        (spaces ();
         case peek () of
           NONE => bad p "unclosed list"
         | SOME #")" => (ignore (take ()); Form (rev acc))
         | _ => items p depth (expr depth::acc))
      val () = spaces ()
      val () = if Utf8.valid text then () else bad (pos ()) "invalid UTF-8"
      val result = expr 0
      val () = spaces ()
    in if Option.isSome (peek ()) then bad (pos ()) "trailing expression" else result end
end
