structure Main = struct
  val usage =
    "Usage: goose (validate|check) --policy FILE --observations FILE [--json]\n" ^
    "       goose collect --root DIR [--owners FILE] [--policy FILE]\n" ^
    "       goose check --root DIR --policy FILE [--owners FILE] [--json]\n"
  exception Usage
  fun options args =
    let fun loop ([],m) = m
          | loop ("--json"::xs,m) =
              if Paths.inDomain (m,"--json") then raise Usage
              else loop (xs,Paths.insert (m,"--json",""))
          | loop (flag::file::xs,m) =
              if not (List.exists (fn f => f = flag) ["--policy","--owners","--root","--observations"])
                 orelse file = "" orelse String.isPrefix "-" file orelse not (Utf8.valid file)
                 orelse Paths.inDomain (m,flag) then raise Usage
              else loop (xs,Paths.insert (m,flag,file))
          | loop _ = raise Usage
        val m = loop (args,Paths.empty)
    in fn key => Paths.find (m,key) end

  fun load file =
    let val stream = TextIO.openIn file
        val text = TextIO.inputAll stream
                   handle e => (TextIO.closeIn stream; raise e)
        val () = TextIO.closeIn stream
    in Sexp.read file text end

  fun execute cmd args =
    let val opt = options args
        val policy = opt "--policy"
        val external = opt "--owners"
        val mode = (opt "--root",opt "--observations")
        val collecting = cmd = "collect"
        val () = case mode of
            (SOME _,NONE) =>
              if cmd = "validate" orelse
                 (collecting andalso Option.isSome (opt "--json")) orelse
                 (not (Option.isSome policy) andalso
                  (not collecting orelse not (Option.isSome external))) then raise Usage else ()
          | (NONE,SOME _) => if collecting orelse Option.isSome external orelse
                                 not (Option.isSome policy) then raise Usage else ()
          | _ => raise Usage
        val cfg = Option.map (Policy.decode o load) policy
        val mappings = Owners.merge (getOpt (Option.map Policy.owners cfg,Owners.empty),
                                     getOpt (Option.map (Owners.decode o load) external,Owners.empty))
        val () = Option.app (fn pol => Owners.validate (Policy.known pol) mappings) cfg
        val obs = case mode of
            (SOME root,_) => Collect.run mappings (Workspace.inventory root mappings)
          | (_,SOME path) => Policy.observations (valOf cfg) (load path)
          | _ => raise Usage
        val findings = if cmd = "check" then Engine.check (valOf cfg) obs else []
        val status = if List.exists Engine.error findings then 1 else 0
        val entries = map (fn f => (Engine.error f,Engine.describe f)) findings
        val summary = if cmd = "check" then "Checked " else "Validated "
    in if collecting then (0,[],Collect.render obs) else (status,entries,summary ^ Int.toString (length obs) ^ " observations.\n") end

  fun run [] = (0,[],usage)
    | run ["--help"] = (0,[],usage)
    | run (cmd::args) =
        if cmd <> "collect" andalso cmd <> "validate" andalso cmd <> "check" then raise Usage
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
        val () = if List.exists (fn x => x = "--json") args
                 then print (Report.json status entries)
                 else (List.app (fn d => TextIO.output (TextIO.stdErr,Report.human d)) entries;
                       if status = 0 then print summary else ())
    in TextIO.flushOut TextIO.stdOut; TextIO.flushOut TextIO.stdErr;
       Posix.Process.exit (Word8.fromInt status) end
end

val () = Main.main (CommandLine.arguments ())
