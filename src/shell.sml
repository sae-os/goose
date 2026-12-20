structure ShellScan = struct
  open Scan Syntax
  fun scan (env:Reference.env) (input as (file,_)) =
    let val vars = ref Paths.empty
        val heredoc = ref NONE
        fun expand p s =
          if starts ["$"] s then
            let val (key,tail) = first #"/" (drop 1 s)
                val k = if starts ["{"] key andalso ends ["}"] key then take (size key-2) (drop 1 key) else key
                val v = case binding env file k of SOME x => SOME x | NONE => Paths.find (!vars,k)
            in case v of NONE => s | SOME x => if tail="" then x else Relative.join x tail end
          else s
        fun row (p,line) =
          let val s = replace "$(dirname \"$0\")" (Relative.dir file) (trim (#1 (first #"#" line)))
              fun emit k x = plain env (at p line x) "shell" k "." (expand p x)
              fun read x =
                let val path = expand p x
                    val site = at p line x
                    val cfg = #cfg env
                    val legacy = List.exists (fn tag => Option.isSome
                      (Resolution.lookup cfg tag file ("shell:" ^ path))) ["map","generated"]
                      orelse Option.isSome (Resolution.external cfg file "shell" path)
                in if String.isSubstring "$" path andalso not legacy then
                     Reads.classify "shell" "shell-read" env site
                       (Reads.key s (getOpt (find x s,0)))
                   else [emit "shell-read" x] end
              fun command [] = []
                | command (cmd::args) =
                  if Language.member [".","source"] cmd then
                    (case args of [] => bad p "expected source path" | x::_ => [emit "shell-source" x])
                  else if localScript cmd then [emit "shell-exec" cmd]
                  else if Language.member ["bash","sh","python","python3","exec"] cmd then
                    (case List.find (fn x => not (starts ["-"] x)) args of
                       SOME x => if localScript x then [emit "shell-exec" x] else [] | NONE => [])
                  else if Language.member ["cat","wc","head","tail"] cmd then
                    flat read (List.filter (fn x => not (starts ["-","<",">"] x)
                       andalso not (List.all Char.isDigit (explode x))) args)
                  else if String.isSubstring "=" cmd then
                    let val (k,v) = first #"=" cmd
                    in if v<>"" andalso not (String.isSubstring "$(" v) then
                        vars:=Paths.insert (!vars,k,expand p (strip v)) else ();[] end
                  else []
          fun inputs [] = []
                | inputs (x::xs) = if starts [">","<"] x then [] else x::inputs xs
          in case !heredoc of
               SOME k => (if trim line=k then heredoc:=NONE else ();[])
             | NONE =>
               (case find "<<" s of NONE => ()
                | SOME n => (case fileTokens (drop (n+2) s) of [] => ()
                     | k::_ => if starts ["<"] k then () else heredoc:=SOME k);
                command (inputs (fileTokens s))) end
    in flat row (continuations (lines input)) end
end
