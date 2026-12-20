structure Reads = struct
  open Scan
  fun key s i = "read-" ^ Snapshot.fingerprint (frame [s,Int.toString i])
  fun classify lang kind (env as {cfg,...}:Reference.env) (p:Core.location) name =
    let val file = #file p
        val k = lang ^ ":" ^ name
        val inputs = Syntax.declared env p kind k
        val runtime = List.filter (fn {tag,scope,key,...} =>
          tag="runtime" andalso scope=file andalso key=k) cfg
        val provider = List.exists (fn tag => Option.isSome (Resolution.lookup cfg tag file k))
                       ["map","generated"] orelse Option.isSome (Resolution.external cfg file lang name)
    in case (runtime,inputs,provider) of
      ([_],[],false) => [Reference.refAt p kind (Reference.Runtime k)]
    | ([],_::_,false) => inputs
    | ([],[],true) => [Reference.resolve env p lang kind name []]
    | ([],[],false) => Core.reject "E162" p
        ("unresolved dynamic read " ^ k ^ " (declare inputs, a provider or file-specific runtime use)")
    | _ => bad p "ambiguous dynamic read classification" end

  (* Scan calls outside strings. Keep the full statement out of diagnostics. *)
  fun scan env (p:Core.location) s =
    let val n = size s
        fun char i = String.sub (s,i)
        fun has i token = Substring.isPrefix token (Substring.extract (s,i,NONE))
        fun quoted i j =
          if j>=n then n else if char j= #"\\" then quoted i (j+2)
          else if char j=char i then j+1 else quoted i (j+1)
        fun point i = {file= #file p,line= #line p,column= #column p+i}
        fun literal x =
          if starts ["\"","'"] x andalso size x>=2 andalso
             find (take 1 x) (drop 1 x)=SOME (size x-2) then SOME (strip x) else NONE
        fun readAt i arg =
          case literal (trim arg) of
            SOME path => [Syntax.plain env (at p s path) "python" "python-read" "." path]
          | NONE => classify "python" "python-read" env (point i) (key s i)
        fun pathRead i =
          let val prefix = trim (take i s)
              val chunks = split #"(" prefix
              val arg = case rev chunks of x::prev::_ =>
                  if ends ["Path"] prev andalso ends [")"] x then take (size x-1) x else ""
                | _ => ""
          in case literal arg of SOME x => readAt i arg
             | NONE => (case find "Path(" prefix of NONE => readAt i ""
                | SOME j => (case literal (#1 (first #")" (drop (j+5) prefix))) of
                    NONE => readAt i ""
                  | SOME root => case Syntax.declared env (point i) "python-read" ("python:" ^ root) of
                      [] => readAt i "" | xs => xs)) end
        fun call i =
          let val tail = drop (i+5) s
              fun stop j depth =
                if j>=n then j else case char j of
                  #"\"" => stop (quoted j (j+1)) depth
                | #"'" => stop (quoted j (j+1)) depth
                | #"(" => stop (j+1) (depth+1)
                | #")" => if depth=0 then j else stop (j+1) (depth-1)
                | #"," => if depth=0 then j else stop (j+1) depth
                | _ => stop (j+1) depth
              val last = stop (i+5) 0
              val arg = trim (take (last-i-5) tail)
              val method = i>0 andalso char (i-1)= #"."
              val mode = if method then arg else if last<n andalso char last= #","
                         then trim (#1 (first #")" (drop (last+1) s))) else ""
              val write = starts ["'w","\"w","'a","\"a","'x","\"x"] mode
                          andalso not (String.isSubstring "+" mode)
          in if write then [] else if method then pathRead (i-1) else readAt i arg end
        fun loop i acc =
          if i>=n orelse char i= #"#" then rev acc
          else if Char.contains "\"'" (char i) then loop (quoted i (i+1)) acc
          else if has i ".read_text(" orelse has i ".read_bytes(" then
            loop (i+1) (List.revAppend (pathRead i,acc))
          else if has i "open(" andalso (i=0 orelse
            not (Char.isAlphaNum (char (i-1)) orelse char (i-1)= #"_")) then
            loop (i+5) (List.revAppend (call i,acc))
          else loop (i+1) acc
    in loop 0 [] end
end
