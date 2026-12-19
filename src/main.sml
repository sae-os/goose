structure Main = struct
  val usage =
    "Usage: goose (validate|check) --policy FILE --observations FILE [--json]\n" ^
    "  validate  Read and validate both documents\n" ^
    "  check     Evaluate the supplied observations against the policy\n"
  exception Usage
  fun options args =
    let fun loop ([],SOME p,SOME o',_) = (p,o')
          | loop ("--policy"::file::rest,NONE,o',j) =
              if not (Utf8.valid file) orelse String.isPrefix "-" file then raise Usage else loop (rest,SOME file,o',j)
          | loop ("--observations"::file::rest,p,NONE,j) =
              if not (Utf8.valid file) orelse String.isPrefix "-" file then raise Usage else loop (rest,p,SOME file,j)
          | loop ("--json"::rest,p,o',false) = loop (rest,p,o',true)
          | loop _ = raise Usage
    in loop (args,NONE,NONE,false) end

  fun load file =
    let val stream = TextIO.openIn file
        val text = TextIO.inputAll stream
                   handle e => (TextIO.closeIn stream; raise e)
        val () = TextIO.closeIn stream
    in Sexp.read file text end

  fun execute cmd args =
    let val (p,o') = options args
        val cfg = Policy.decode (load p)
        val obs = Policy.observations cfg (load o')
        val findings = if cmd = "check" then Engine.check cfg obs else []
        val status = if List.exists Engine.error findings then 1 else 0
        val entries = map (fn f => (Engine.error f,Engine.describe f)) findings
        val summary = if cmd = "check" then "Checked " else "Validated "
    in (status,entries,summary ^ Int.toString (length obs) ^ " observations.\n") end

  fun run [] = (0,[],usage)
    | run ["--help"] = (0,[],usage)
    | run (cmd::args) =
        if cmd <> "validate" andalso cmd <> "check" then raise Usage
        else if args = ["--help"] then (0,[],usage)
        else execute cmd args

  fun failure status code message =
    (status,[(true,{code=code,message=message,at=NONE})],"")
  fun main args =
    let val (status,entries,summary) = run args
          handle Usage => failure 2 "E002" "invalid arguments (see goose --help)"
               | Core.Invalid d => (2,[(true,d)],"")
               | IO.Io {name,...} => failure 4 "E300" ("cannot read " ^ name)
        val () = if List.exists (fn x => x = "--json") args
                 then print (Report.json status entries)
                 else (List.app (fn d => TextIO.output (TextIO.stdErr,Report.human d)) entries;
                       if status = 0 then print summary else ())
    in TextIO.flushOut TextIO.stdOut; TextIO.flushOut TextIO.stdErr;
       Posix.Process.exit (Word8.fromInt status) end
end

val () = Main.main (CommandLine.arguments ())
