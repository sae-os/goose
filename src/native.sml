structure Native = struct
  open Scan Syntax
  fun scan lang (env:Reference.env) (input as (file,_)) =
    let val asm = lang="asm"
        fun row (p,line) =
          let val s = trim (#1 (first #";" line))
              fun dep kind base token =
                let val k = strip token
                    val q = at p line k
                    val candidates = if starts ["-l"] k orelse String.isSubstring "{" k then []
                      else map (fn dir => Relative.resolve q dir k)
                       (base::Resolution.roots (#cfg env) file lang)
                in Reference.resolve env q lang kind k candidates end
              fun flag key kind base = case find key s of NONE => [] | SOME n =>
                let val name = #1 (first #"\"" (drop (n+size key) s))
                in [dep kind base (clean p name)] @ declared env (at p line name) kind (lang^":"^name) end
              val dir = Relative.dir file
          in if starts ["//","#","/*",";"] s then []
             else if OS.Path.file file="build.rs" then flag "rerun-if-changed=" "build-input" dir
             else if ends ["config.toml"] file then flag "link-arg=-T" "link-script" "."
             else case String.tokens (fn c => Char.isSpace c orelse Char.contains "()," c) s of
               [] => []
             | cmd::args =>
               if asm andalso member [".include","%include",".incbin","incbin","include"] (String.map Char.toLower cmd)
               then (case args of [] => bad p "missing assembly input" | x::_ => [dep "asm-include" dir x])
               else if not asm andalso member ["INPUT","GROUP","INCLUDE"] cmd then
                 if null args then bad p "missing linker input" else map (dep "link-input" dir) args
               else []
          end
        and member xs k = Language.member xs k
    in flat row (lines input) end
end
