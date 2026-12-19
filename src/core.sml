signature CORE = sig
  type id
  val id : string -> id option
  val name : id -> string
  type edge = id * id * id
  type location = {file:string, line:int, column:int}
  type observation = {edge:edge, site:location, input:location}
  type diagnostic = {code:string, message:string, at:location option}
  exception Invalid of diagnostic
  val reject : string -> location -> string -> 'a
  val path : string -> string option
  val display : location -> string
end

structure Core :> CORE = struct
  type id = string
  fun id s =
    if size s > 0 andalso Char.isLower (String.sub (s,0)) andalso
       CharVector.all (fn c => Char.isLower c orelse Char.isDigit c orelse
                                    Char.contains "._-" c) s
    then SOME s else NONE
  fun name x = x
  type edge = id * id * id
  type location = {file:string, line:int, column:int}
  type observation = {edge:edge, site:location, input:location}
  type diagnostic = {code:string, message:string, at:location option}
  exception Invalid of diagnostic
  fun reject code pos msg = raise Invalid {code=code, message=msg, at=SOME pos}
  fun path s =
    let val parts = String.tokens (fn c => c = #"/") s
        val clean = List.filter (fn p => p <> ".") parts
    in
      if null clean orelse String.isPrefix "/" s orelse
         List.exists (fn p => p = "..") parts orelse
         CharVector.exists (fn c => Char.isCntrl c orelse Char.contains "\\:" c) s
      then NONE else SOME (String.concatWith "/" clean)
    end
  fun display {file,line,column} =
    file ^ ":" ^ Int.toString line ^ ":" ^ Int.toString column
end
