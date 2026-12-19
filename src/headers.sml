structure Headers = struct
  open Scan Syntax
  type context = {quote:string list,includeDirs:string list,system:string list}
  val default : context = {quote=[],includeDirs=[],system=[]}
  fun identity ({quote,includeDirs,system}:context) =
    frame [frame quote,frame includeDirs,frame system]

  fun directives input =
    let val comment = ref false
        fun clean (p,line) =
          let fun loop s acc =
                if !comment then
                  (case find "*/" s of NONE => "" | SOME n =>
                    (comment := false; loop (drop (n+2) s) (acc ^ " ")))
                else if starts ["#"] (trim s) orelse starts ["/*"] (trim s) then
                  (case find "/*" s of NONE => acc ^ s
                   | SOME n => (comment := true; loop (drop (n+2) s) (acc ^ take n s)))
                else acc ^ s
              val text = trim (loop line "")
          in if starts ["#"] text then SOME (p,trim (drop 1 text),line) else NONE end
    in List.mapPartial clean (continuations (lines input)) end

  fun collect (env as {cfg,...}:Reference.env) contexts (input as (file,_)) =
    let val config = Resolution.roots cfg file "c"
        fun cond s =
          case words s of
            ["ifdef",k] => Profile.Enter (Option.map (fn x => x<>"0") (binding env file k))
          | ["ifndef",k] => Profile.Enter (Option.map (fn x => x="0") (binding env file k))
          | "if"::_ => Profile.Enter NONE
          | "else"::_ => Profile.Otherwise
          | "endif"::_ => Profile.Leave
          | _ => Profile.Source
        val rows = Profile.filter (cond o #1)
          (map (fn (p,s,line) => (p,(s,line))) (directives input))
        fun includeFile (p,(s,line)) =
          if not (String.isPrefix "include" s) then [] else
          let val raw = trim (drop 7 s)
              val tok = getOpt (binding env file raw,raw)
              val quoted = starts ["\""] tok
              val angle = starts ["<"] tok
              val closing = if quoted then "\"" else ">"
              val key = if quoted orelse angle then
                          (case find closing (drop 1 tok) of
                             SOME n => take n (drop 1 tok) | NONE => bad p "unterminated header")
                        else hd (words (clean p tok))
              val site = at p line (if String.isSubstring key line then key else raw)
              fun one (ctx as {quote,includeDirs,system}:context) =
                let val dirs = (if quoted then Relative.dir file::quote else []) @
                               includeDirs @ config @ system
                    val candidates = if quoted orelse angle then
                      List.mapPartial (fn d => SOME (Relative.resolve site d key)
                        handle Core.Invalid _ => NONE) dirs else []
                    val {site,kind,dest,...} = Reference.resolve env site "c" "c-include" key candidates
                in {site=site,kind=kind,dest=dest,context=Snapshot.fingerprint (identity ctx)} end
          in map one contexts end
    in flat includeFile rows end
  fun scan env input = collect env [default] input
end
