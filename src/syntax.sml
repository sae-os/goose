structure Syntax = struct
  open Scan
  fun continuations rows =
    let fun loop [] = []
          | loop ((p,s)::xs) =
            if String.isSuffix "\\" s then
              (case xs of [] => bad p "incomplete continuation"
               | (_,next)::rest => loop ((p,take (size s-1) s ^ " " ^ trim next)::rest))
            else (p,s)::loop xs
    in loop rows end
  fun binding ({cfg,...}:Reference.env) file name = Resolution.lookup cfg "bind" file name
  fun plain env (p:Core.location) lang kind base s =
    let val candidates = if String.isSubstring "$" s then [] else [Relative.resolve p base s]
    in Reference.resolve env p lang kind s candidates end
  fun unparen s = if starts ["("] s andalso ends [")"] s then take (size s-2) (drop 1 s) else s
  fun localScript s = ends [".py",".sh",".bash"] s andalso not (starts ["/","-"] s)
  fun fileTokens s = map strip (String.tokens (fn c => Char.isSpace c orelse Char.contains ";|&" c) s)
end
