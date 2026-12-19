structure Main = struct
  val usage =
    "Usage: goose validate --policy FILE --observations FILE [--json]\n" ^
    "       goose collect --root DIR [--owners FILE] [--policy FILE]\n" ^
    "       goose COMMAND --policy FILE INPUT [--json]\n" ^
    "INPUT: --observations FILE or --root DIR [--owners FILE]\n" ^
    "COMMAND: check | stats | inspect ID | impact ID\n" ^
    "         graph [--format text|dot|mermaid|json]\n" ^
    "         explain FROM TO [--alternatives [--limit N|--unlimited]]\n"
  exception Usage
  fun member xs x = List.exists (fn y:string => x = y) xs
  fun options cmd args =
    let val switches = ["--json"] @
          (case cmd of "explain" => ["--alternatives","--unlimited"] | _ => [])
        val values = ["--policy","--owners","--root","--observations"] @
          (case cmd of "graph" => ["--format"] | "explain" => ["--limit"] | _ => [])
        fun valid s = Utf8.valid s andalso s <> "" andalso not (String.isPrefix "-" s)
        fun loop ([],m,ids) = (fn k => Paths.find (m,k),rev ids)
          | loop (x::xs,m,ids) =
              if valid x then loop (xs,m,x::ids)
              else if Paths.inDomain (m,x) then raise Usage
              else if member switches x then loop (xs,Paths.insert (m,x,""),ids)
              else case xs of
                v::rest => if member values x andalso valid v
                           then loop (rest,Paths.insert (m,x,v),ids) else raise Usage
              | [] => raise Usage
    in loop (args,Paths.empty,[]) end

  fun load file =
    let val stream = TextIO.openIn file
        val text = TextIO.inputAll stream handle e => (TextIO.closeIn stream; raise e)
        val () = TextIO.closeIn stream
    in Sexp.read file text end

  fun require NONE = raise Usage | require (SOME x) = x
  fun readPolicy path = Policy.decode (load path)
  fun observations cfg opt =
    case (opt "--root",opt "--observations",opt "--owners") of
      (NONE,SOME path,NONE) => Policy.observations (require cfg) (load path)
    | (SOME root,NONE,external) =>
        let val mappings = Owners.merge (getOpt (Option.map Policy.owners cfg,Owners.empty),
                                     getOpt (Option.map (Owners.decode o load) external,Owners.empty))
            val () = Option.app (fn pol => Owners.validate (Policy.known pol) mappings) cfg
        in Collect.run mappings (Workspace.inventory root mappings) end
    | _ => raise Usage

  fun count s =
    if CharVector.all Char.isDigit s then
      (case Int.fromString s of SOME n => if n > 0 then n else raise Usage
                              | NONE => raise Usage) handle Overflow => raise Usage
    else raise Usage
  fun result cmd json status fields =
    (status,[],if json then Result.json cmd status fields else Result.human fields)

  fun execute cmd args =
    let val (opt,ids) = options cmd args
        fun has key = Option.isSome (opt key)
        val json = has "--json"
        val policy = opt "--policy"
        val () = if cmd = "collect" then
                   (if json orelse not (has "--root") orelse
                       not (has "--owners" orelse has "--policy") then raise Usage else ())
                 else if not (has "--policy") orelse (cmd = "validate" andalso has "--root")
                      then raise Usage else ()
        val cfg = Option.map readPolicy policy
        val obs = observations cfg opt
        fun pol () = require cfg
        fun analysis () = Analysis.build (pol ()) obs
        fun known v =
          if member (Policy.components (pol ())) v then v
          else raise Core.Invalid {code="E150",message="unknown component " ^ v,at=NONE}
        fun query fields = result cmd json 0 fields
        fun check () =
          let val findings = if cmd = "check" then Engine.check (pol ()) obs else []
              val status = if List.exists Engine.error findings then 1 else 0
              val entries = map (fn f => (Engine.error f,Engine.describe f)) findings
              val summary = if cmd = "check" then "Checked " else "Validated "
          in (status,entries,summary ^ Int.toString (length obs) ^ " observations.\n") end
    in case (cmd,ids) of
         ("collect",[]) => (0,[],Collect.render obs)
       | ("check",[]) => check ()
       | ("validate",[]) => check ()
       | ("stats",[]) => query (Query.stats (analysis ()))
       | ("inspect",[v]) => query (Query.inspect (analysis ()) (known v))
       | ("impact",[v]) => query (Query.impact (analysis ()) (known v))
       | ("graph",[]) =>
           let val format = getOpt (opt "--format",if json then "json" else "text")
           in if member ["text","dot","mermaid","json"] format andalso (not json orelse format = "json")
              then (0,[],Export.graph format (analysis ())) else raise Usage end
       | ("explain",[a,b]) =>
           let val alts = has "--alternatives"
               val limit = case (has "--unlimited",opt "--limit",alts) of
                   (true,NONE,true) => NONE
                 | (false,SOME n,true) => SOME (count n)
                 | (false,NONE,_) => SOME 100
                 | _ => raise Usage
           in query (Query.explain (analysis ()) (known a) (known b) alts limit) end
       | _ => raise Usage
    end

  fun run [] = (0,[],usage)
    | run ["--help"] = (0,[],usage)
    | run (cmd::args) =
        if not (member ["collect","validate","check","stats","inspect","impact","graph","explain"] cmd)
        then raise Usage
        else if args = ["--help"] then (0,[],usage)
        else execute cmd args

  fun failure status code message =
    (status,[(true,{code=code,message=message,at=NONE})],"")
  fun main args =
    let val (status,entries,summary) = run args
          handle Usage => failure 2 "E002" "invalid arguments (see goose --help)"
               | Core.Invalid d => (2,[(true,d)],"")
               | OS.SysErr (msg,_) => failure 4 "E301" msg
               | IO.Io {name,...} => failure 4 "E300" ("cannot read " ^ name)
        val analysis = case args of cmd::_ => member ["graph","stats","inspect","impact","explain"] cmd
                                  | [] => false
        val () = if member args "--json" andalso (not analysis orelse status >= 2)
                 then print (Report.json status entries)
                 else (List.app (fn d => TextIO.output (TextIO.stdErr,Report.human d)) entries;
                       if status = 0 orelse analysis then print summary else ())
    in TextIO.flushOut TextIO.stdOut; TextIO.flushOut TextIO.stdErr;
       Posix.Process.exit (Word8.fromInt status) end
end

val () = Main.main (CommandLine.arguments ())
