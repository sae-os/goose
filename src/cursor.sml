signature CURSOR = sig
  type t
  val start : string * string -> t
  val pos : t -> Core.location
  val peek : t -> int -> char option
  val take : t -> char
  val accept : t -> char -> bool
  val until : t -> (char -> bool) -> string
  val string : t -> char -> string
  val bad : Core.location -> string -> 'a
end

structure Cursor :> CURSOR = struct
  type t = {file:string,text:string,i:int ref,line:int ref,column:int ref}
  fun start (file,text) = {file=file,text=text,i=ref 0,line=ref 1,column=ref 1}
  fun pos ({file,line,column,...}:t) = {file=file,line= !line,column= !column}
  fun bad p s = Core.reject "E130" p s
  fun peek ({text,i,...}:t) n =
    if !i+n >= size text then NONE else SOME (String.sub (text,!i+n))
  fun take (t as {i,line,column,...}:t) =
    case peek t 0 of NONE => bad (pos t) "unexpected end of input"
    | SOME c => (i := !i+1;
                 if c = #"\n" then (line := !line+1; column := 1) else column := !column+1;
                 c)
  fun accept t c = peek t 0 = SOME c andalso (ignore (take t); true)
  fun until (t as {i,text,...}:t) stop =
    let val first = !i
        fun loop () = case peek t 0 of NONE => ()
          | SOME c => if stop c then () else (ignore (take t); loop ())
    in loop (); String.substring (text,first,!i-first) end
  fun string t delim =
    let fun loop acc =
          let val c = take t
          in if c = delim then String.implode (rev acc)
             else if delim = #"\"" andalso c = #"\\" then
               let val d = take t in loop (d::c::acc) end
             else loop (c::acc)
          end
    in loop [] end
end
