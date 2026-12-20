structure Main = struct
  val unsafeCoverage = "--dangerously-enforce-across-different-coverage"
  val liveFlags = ["--collectors","--config","--profile","--compile-commands"]
  val override = "--dangerously-enforce-across-different-policies"
  val usage =
    "Usage: goose validate --policy FILE --observations FILE [--json]\n" ^
    "       goose collect --root DIR [--owners FILE] [--policy FILE]\n" ^
    "       goose coverage --root DIR [--owners FILE] [--policy FILE] [--json]\n" ^
    "       goose COMMAND --policy FILE INPUT [--json]\n" ^
    "       goose diff BEFORE (AFTER|--root DIR [--owners FILE]) [--json]\n" ^
    "         (--policy FILE|--before-policy FILE --after-policy FILE)\n" ^
    "         [--exact-locations] [--fail-on-regression [" ^ override ^ "]]\n" ^
    "       Live flags: --collectors LIST --config FILE --profile NAME --compile-commands FILE\n" ^
    "       Coverage override: " ^ unsafeCoverage ^ "\n" ^
    "INPUT: --observations FILE or --root DIR [--owners FILE]\n" ^
    "COMMAND: check | stats | inspect ID | impact ID\n" ^
    "         graph [--format text|dot|mermaid|json]\n" ^
    "         explain FROM TO [--alternatives [--limit N|--unlimited]]\n"
  exception Usage
  fun member xs x = List.exists (fn y:string => x = y) xs
  fun options cmd args =
    let val switches = ["--json"] @
          (case cmd of "diff" => ["--exact-locations","--fail-on-regression",override,unsafeCoverage]
                     | "explain" => ["--alternatives","--unlimited"] | _ => [])
        val values = liveFlags @ ["--policy","--owners","--root","--observations"] @
          (case cmd of "diff" => ["--before-policy","--after-policy"]
                     | "graph" => ["--format"] | "explain" => ["--limit"] | _ => [])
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
  fun loadInputs report cfg opt =
    case (opt "--root",opt "--observations",opt "--owners") of
      (NONE,SOME path,NONE) => if List.exists (Option.isSome o opt) liveFlags then raise Usage
        else (Snapshot.read (require cfg) (load path),[])
    | (SOME root,NONE,external) =>
        let val mappings = Owners.merge (getOpt (Option.map Policy.owners cfg,Owners.empty),
                                     getOpt (Option.map (Owners.decode o load) external,Owners.empty))
            val () = Option.app (fn pol => Owners.validate (Policy.known pol) mappings) cfg
            val langs = Language.choose (opt "--collectors")
            val profile = opt "--profile"
            val rules = Profile.select (Option.map load (opt "--config")) profile
            val (mode,files) = Workspace.scan langs root mappings
            val contexts = case opt "--compile-commands" of NONE => Paths.empty | SOME path => if member langs "c" then Database.load root path else raise Usage
            fun finish inputs refs (doc:Snapshot.t) =
              (doc,if report then Coverage.report langs inputs mode refs (#edges doc) else [])
            val (doc,fields) = Collect.collect finish {owners=mappings,files=files,cfg=rules} langs mode profile contexts
            val () = Option.app (fn pol => List.app (fn {edge=(_,b,_),site,...} =>
              if Policy.known pol b then () else Core.reject "E113" site "unknown generated owner")
              (#edges doc)) cfg
        in (doc,fields) end
    | _ => raise Usage

  fun observations cfg opt = #1 (loadInputs false cfg opt)

  fun count s =
    if CharVector.all Char.isDigit s then
      (case Int.fromString s of SOME n => if n > 0 then n else raise Usage
                              | NONE => raise Usage) handle Overflow => raise Usage
    else raise Usage
  fun result cmd json status fields =
    (status,[],if json then Result.json cmd status fields else Result.human fields)

  fun compare args =
    let val (opt,ids) = options "diff" args
        fun has key = Option.isSome (opt key)
        val enforce = has "--fail-on-regression"
        val danger = has override
        val force = has unsafeCoverage
        val () = if has "--observations" orelse ((danger orelse force) andalso not enforce) then raise Usage else ()
        val (bp,ap) = case (opt "--policy",opt "--before-policy",opt "--after-policy") of
            (SOME file,NONE,NONE) =>
              if danger then raise Usage else let val p = readPolicy file in (p,p) end
          | (NONE,SOME x,SOME y) => (readPolicy x,readPolicy y)
          | _ => raise Usage
        val changed = Diff.different bp ap
        val () = if enforce andalso changed andalso not danger then
                    raise Core.Invalid {code="E151",at=NONE,
                      message="regression enforcement requires equivalent policies"}
                 else if danger then TextIO.output (TextIO.stdErr,Regression.warning ^ "\n") else ()
        fun saved p file = Snapshot.read p (load file)
        val (left,right) = case (ids,opt "--root",opt "--owners") of
            ([x,y],NONE,NONE) => if List.exists has liveFlags then raise Usage
                                else (saved bp x,saved ap y)
          | ([x],SOME _,_) => (saved bp x,observations (SOME ap) opt)
          | _ => raise Usage
        val compatible = Option.isSome (#coverage left) andalso #coverage left = #coverage right
        val warn = (if force then "DANGER: coverage override enabled. " else "Warning: ") ^
                   "Collection coverage may differ or be unknown."
        val () = if enforce andalso not compatible andalso not force then
                   raise Core.Invalid {code="E152",at=NONE,
                     message="regression enforcement requires known equivalent coverage"}
                 else if force orelse not compatible then TextIO.output (TextIO.stdErr,warn ^ "\n") else ()
        val warnings = (if danger then [Regression.warning] else []) @
                       (if force orelse not compatible then [warn] else [])
        val a = Analysis.build bp (#edges left)
        val b = Analysis.build ap (#edges right)
        val exact = has "--exact-locations"
        val changes = Regression.compare exact a b
        val failed = Regression.fails changes
        val status = if failed andalso enforce then 1 else 0
        fun totals (s:Analysis.t) = Result.Object [
          ("observations",Result.Number (#raw s)),("components",Result.Number (length (Graph.nodes (#graph s)))),
          ("typedRelationships",Result.Number (length (#edges s))),
          ("forbiddenSites",Result.Number (List.foldl (fn (e,n) =>
            if #allowed e then n else n + length (#sites e)) 0 (#edges s))),
          ("cyclicGroups",Result.Number (length (#groups s)))]
    in result "diff" (has "--json") status [
         ("policiesDiffer",Result.Flag changed),("override",Result.Flag danger),
         ("coverageCompatible",Result.Flag compatible),("coverageOverride",Result.Flag force),
         ("warnings",Result.strings warnings),
         ("exactLocations",Result.Flag exact),("regression",Result.Flag failed),
         ("before",totals a),("after",totals b),("changes",Result.Array (map Diff.render changes))] end

  fun execute cmd args =
    let val (opt,ids) = options cmd args
        fun has key = Option.isSome (opt key)
        val json = has "--json"
        val policy = opt "--policy"
        val () = if cmd = "collect" orelse cmd = "coverage" then
                   (if (json andalso cmd="collect") orelse not (has "--root") orelse
                       not (has "--owners" orelse has "--policy") then raise Usage else ())
                 else if not (has "--policy") orelse (cmd = "validate" andalso has "--root")
                      then raise Usage else ()
        val cfg = Option.map readPolicy policy
        val (document,fields) = loadInputs (cmd="coverage") cfg opt
        val obs = #edges document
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
         ("collect",[]) => (Snapshot.write (fn s => TextIO.output (TextIO.stdOut,s)) document; (0,[],""))
       | ("coverage",[]) => query fields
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
        if not (member ["coverage","diff","collect","validate","check","stats","inspect","impact","graph","explain"] cmd)
        then raise Usage
        else if args = ["--help"] then (0,[],usage)
        else if cmd = "diff" then compare args else execute cmd args

  fun failure status code message =
    (status,[(true,{code=code,message=message,at=NONE})],"")
  fun main args =
    let val (status,entries,summary) = run args
          handle Usage => failure 2 "E002" "invalid arguments (see goose --help)"
               | Core.Invalid d => (2,[(true,d)],"")
               | OS.SysErr (msg,_) => failure 4 "E301" msg
               | IO.Io {name,...} => failure 4 "E300" ("cannot read " ^ name)
        val analysis = case args of cmd::_ => member ["diff","graph","stats","inspect","impact","explain"] cmd
                                  | [] => false
        fun formatJson ("--format"::"json"::_) = true
          | formatJson (_::rest) = formatJson rest
          | formatJson [] = false
        val () = if List.hd (args @ [""]) = "coverage" andalso summary <> usage then
                   let val fields = Coverage.failure entries
                   in if status=0 then print summary
                      else if member args "--json" then print (Result.json "coverage" status fields)
                      else TextIO.output (TextIO.stdErr,Result.human fields) end
                 else if (member args "--json" orelse formatJson args) andalso (not analysis orelse status >= 2)
                 then print (Report.json status entries)
                 else (List.app (fn d => TextIO.output (TextIO.stdErr,Report.human d)) entries;
                       if status = 0 orelse analysis then print summary else ())
    in TextIO.flushOut TextIO.stdOut; TextIO.flushOut TextIO.stdErr;
       Posix.Process.exit (Word8.fromInt status) end
end

val () = Main.main (CommandLine.arguments ())
  handle IO.Io _ =>
    ((TextIO.output (TextIO.stdErr,"error[E302]: cannot write output\n");
      TextIO.flushOut TextIO.stdErr) handle IO.Io _ => ();
     Posix.Process.exit 0w4)
