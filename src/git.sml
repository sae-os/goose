signature GIT = sig
  val scan : string list -> string -> Inventory.t
  val snapshot : string -> Inventory.t
end

structure Git :> GIT = struct
  fun fail message = raise OS.SysErr (message,NONE)
  fun executable () =
    let val dirs = String.tokens (fn c => c = #":") (getOpt (OS.Process.getEnv "PATH",""))
        fun find [] = fail "Git is required for a Git checkout"
          | find (d::ds) =
              let val f = OS.Path.concat (d,"git")
              in if OS.FileSys.access (f,[OS.FileSys.A_EXEC]) then f else find ds end
    in find dirs end

  fun withGit root args consume =
    let val env = ["GIT_NO_LAZY_FETCH=1","GIT_NO_REPLACE_OBJECTS=1","GIT_ALLOW_PROTOCOL=",
                   "GIT_OPTIONAL_LOCKS=0","GIT_CONFIG_NOSYSTEM=1","GIT_CONFIG_GLOBAL=/dev/null",
                   "LC_ALL=C"] @ List.filter (fn s => not (String.isPrefix "GIT_" s))
                                           (Posix.ProcEnv.environ ())
        val child = Unix.executeInEnv (executable (),["-C",root,"-c","core.fsmonitor=false"] @ args,env)
        val (ins,out) = Unix.streamsOf child
        fun finish () = (TextIO.closeOut out; TextIO.closeIn ins; Unix.reap child)
        val result = consume (ins,out) handle e => (ignore (finish ()); raise e)
    in if OS.Process.isSuccess (finish ()) then result else fail ("Git failed in " ^ root) end

  (* --debug exposes intent-to-add. Fail closed on unexpected record layouts. *)
  fun index text =
    let
      fun field start sep =
        let val (part,rest) = Substring.splitl (fn c => c <> sep) start
        in if Substring.isEmpty rest then fail "malformed Git index entry"
           else (Substring.string part,Substring.triml 1 rest) end
      fun line s = #2 (field s #"\n")
      fun next (s,acc) =
        if Substring.isEmpty s then rev acc else
        let val (mode,s) = field s #" "
            val (oid,s) = field s #" "
            val (stage,s) = field s #"\t"
            val (file,s) = field s #"\000"
            val (flags,s) = field (line (line (line (line s)))) #"\n"
            val bits = case rev (String.tokens Char.isSpace flags) of
                x::"flags:"::_ => (case Word32.fromString x of SOME w => w
                                   | NONE => fail "invalid Git flags")
              | _ => fail "unsupported Git index output"
            fun bad msg = Core.reject "E122" (Relative.loc file) msg
            val () = if stage <> "0" then bad "unmerged entry"
                     else if Word32.andb (bits,0wx20000000) <> 0w0 then bad "intent-to-add entry"
                     else if mode <> "100644" andalso mode <> "100755" then bad "unsupported Git entry"
                     else ()
        in next (s,(file,oid)::acc) end
    in next (Substring.full text,[]) end

  fun scan langs root =
    let
      val entries = withGit root ["ls-files","--stage","--debug","-z","--","."]
                    (fn (ins,_) => index (TextIO.inputAll ins))
      fun read (ins,out) =
        let
          fun blob oid =
            (TextIO.output (out,oid ^ "\n"); TextIO.flushOut out;
             case String.tokens Char.isSpace (getOpt (TextIO.inputLine ins,"")) of
               [id,"blob",len] =>
                 let val n = case Int.fromString len of SOME x => x | NONE => fail "invalid blob size"
                     val data = TextIO.inputN (ins,n)
                 in if oid = id andalso size data = n andalso TextIO.input1 ins = SOME #"\n"
                    then data else fail "incomplete Git blob" end
             | _ => fail ("unavailable Git blob " ^ oid))
          (* Share identical staged bytes within one repository scan. *)
          val cache = ref Paths.empty
          val remaining = ref (8*1024*1024)
          fun cached oid =
            case Paths.find (!cache,oid) of SOME data => data
            | NONE =>
              let val data = blob oid
              in if size data <= !remaining andalso Paths.numItems (!cache)<4096 then
                   (remaining := !remaining-size data;
                    cache := Paths.insert (!cache,oid,data))
                 else ();
                 data end
          fun add ((file,oid),acc) =
            Inventory.add acc file (if Language.relevant langs file then SOME (cached oid) else NONE)
        in List.foldl add Inventory.empty entries end
    in withGit root ["cat-file","--batch"] read end
  val snapshot = scan Language.all
end
