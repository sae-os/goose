structure NixScan = struct
  open Scan Syntax
  fun scan (env as {files,...}:Reference.env) (input as (file,_)) =
    let val vars = ref Paths.empty
        val mode = ref ""
        fun path s = starts ["./","../"] s
        fun lookup k = case binding env file k of SOME s => s
                       | NONE => getOpt (Paths.find (!vars,k),k)
        fun row (p,line) =
          let fun dep kind raw =
                let val k = lookup (strip raw)
                    val site = at p line raw
                    val target = if path k then Relative.resolve site (Relative.dir file) k else ""
                    fun exists f = Inventory.has files f
                    val default = Relative.join target "default.nix"
                in if target<>"" andalso not (exists target) andalso kind="nix-path"
                      andalso (target="." orelse List.exists (String.isPrefix (target^"/")) (Inventory.files files))
                   then Reference.refAt site "nix-directory" (Reference.Directory target)
                   else Reference.resolve env site "nix" kind k
                     (if target="" then [] else if kind="nix-import" then [target,default] else [target])
                end
              fun lex "" acc = rev acc
                | lex s acc =
                  if !mode="/*" then (case find "*/" s of NONE => rev acc
                    | SOME n => (mode:="";lex (drop (n+2) s) acc))
                  else if !mode<>"" then
                    if starts ["''${"] s then lex (drop 4 s) acc
                    else if starts [!mode] s then (mode:="";lex (drop 2 s) acc)
                    else if starts ["${"] s then
                      let val (v,r) = first #"}" (drop 2 s)
                      in lex r (v::acc) end
                    else lex (drop 1 s) acc
                  else if starts ["#"] s then rev acc
                  else if starts ["/*","''"] s then (mode:=take 2 s;lex (drop 2 s) acc)
                  else if starts ["\""] s then
                    let val (v,r) = first #"\"" (drop 1 s)
                        val x = if starts ["${"] v then
                          let val (k,t) = first #"}" (drop 2 v) in lookup k ^ t end else v
                    in lex r (("\""^x^"\"")::acc) end
                  else let val (a,b) = Substring.splitl (fn c => not (Char.isSpace c orelse
                             Char.contains "(){}[];=+\"#" c)) (Substring.full s)
                       in if Substring.isEmpty a then lex (drop 1 s)
                            (if starts ["=","+"] s then take 1 s::acc else acc)
                          else lex (Substring.string b) (Substring.string a::acc) end
              fun walk [] = []
                | walk (k::"="::v::xs) =
                    (if path (strip v) then vars:=Paths.insert (!vars,k,strip v) else ();
                     walk (v::xs))
                | walk (v::"+"::s::xs) = walk ((lookup v ^ strip s)::xs)
                | walk (opn::v::"+"::s::xs) = walk (opn::(lookup v ^ strip s)::xs)
                | walk ("import"::v::xs) = dep "nix-import" v::walk xs
                | walk ("builtins.readFile"::v::xs) = dep "nix-read" v::walk xs
                | walk (x::xs) = if path x then dep "nix-path" x::walk xs else walk xs
          in walk (lex line []) end
    in let val result = flat row (lines input)
       in if !mode="" then result else bad (Relative.loc file) "unclosed Nix comment or string" end end
end
