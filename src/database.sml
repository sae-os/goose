structure Database = struct
  open Scan JSON
  fun tokenize p s =
    let fun loop [] NONE acc xs = rev (finish acc xs)
          | loop [] _ _ _ = bad p "open command quote"
          | loop (c::cs) q acc xs =
            if Char.contains "$;|&<>\\`" c then bad p "unsupported command expression"
            else if q=SOME c then loop cs NONE acc xs
            else if q=NONE andalso Char.contains "\"'" c then loop cs (SOME c) acc xs
            else if q=NONE andalso Char.isSpace c then loop cs q [] (finish acc xs)
            else loop cs q (c::acc) xs
        and finish [] xs = xs | finish acc xs = String.implode (rev acc)::xs
    in loop (explode s) NONE [] [] end

  fun decode root p json =
    let fun fail () = bad p "invalid compilation database"
        fun str (STRING s) = clean p s | str _ = fail ()
        fun path base s =
          if OS.Path.isAbsolute s then Relative.resolve p "."
            (OS.Path.mkRelative {path=OS.Path.mkCanonical s,relativeTo=root})
          else Relative.resolve p base s
        fun entry (OBJECT fields,acc) =
          let fun field name = case List.filter (fn (k,_) => k=name) fields of
                [] => NONE | [(_,x)] => SOME x | _ => fail ()
              fun required k = case field k of SOME x => str x | NONE => fail ()
              val dir = path "." (required "directory")
              val file = path dir (required "file")
              val args = case field "arguments" of SOME (ARRAY xs) => map str xs
                | NONE => tokenize p (required "command") | _ => fail ()
              fun flags [] = []
                | flags (x::xs) =
                  case List.find (fn f => String.isPrefix f x) ["-I","-iquote","-isystem"] of
                    NONE => flags xs
                  | SOME f => if x=f then (case xs of [] => fail ()
                       | y::ys => (f,path dir y)::flags ys)
                    else (f,path dir (drop (size f) x))::flags xs
              val dirs = if null args then fail () else flags args
              fun get f = List.mapPartial (fn (k,d) => if k=f then SOME d else NONE) dirs
              val ctx = {quote=get "-iquote",includeDirs=get "-I",system=get "-isystem"}
              val prev = getOpt (Paths.find (acc,file),Paths.empty)
          in Paths.insert (acc,file,Paths.insert (prev,Headers.identity ctx,ctx)) end
          | entry _ = fail ()
    in case json of ARRAY xs => Paths.map Paths.listItems (List.foldl entry Paths.empty xs)
       | _ => fail () end
  fun load root file =
    let val p = Relative.loc file
        val json = JSONParser.parseFile file handle IO.Io e => raise IO.Io e
          | _ => bad p "malformed compilation database"
    in decode (OS.FileSys.fullPath root) p json end
end
