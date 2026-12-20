structure Collect = struct
  open Reference
  fun basic langs ({owners,files,...}:env) inputs =
    let val manifests = if not (Language.member langs "cargo") then [] else List.filter (Language.matches "cargo" o #1) inputs
        val rust = if not (Language.member langs "rust") then [] else List.filter (Language.matches "rust" o #1) inputs
        fun reference (p:Core.location,k,Rust.Literal s) =
              direct p k (Relative.resolve p (Relative.dir (#file p)) s)
          | reference (p,k,Rust.Output path) =
              (case Relative.nearest (fn d =>
                 if Inventory.has files (Relative.join d "Cargo.toml") then SOME d else NONE)
                 (Relative.dir (#file p)) of
                 SOME package => refAt p k (Generated (Core.name (Owners.output owners p package path),path))
               | NONE => Core.reject "E140" p "no enclosing Cargo package")
        val cargo = map (fn (p,path) => direct p "cargo" path) (Cargo.scan manifests)
    in cargo @ Scan.flat (fn f => map reference (Rust.scan f)) rust end

  fun collect finish (env as {owners,files,...}:env) langs mode profile contexts =
    let val inputs = Inventory.sources files
        val () = List.app (fn (f,_) => ignore (Owners.owner owners (Relative.loc f) f)) inputs
        fun selected lang f = if Language.member langs lang then
          Scan.flat (f env) (List.filter (Language.matches lang o #1) inputs) else []
        val headers = if Language.member langs "c" then Headers.traverse env contexts
          (List.filter (Language.matches "c" o #1) inputs) else []
        val refs = basic langs env inputs
          @ selected "make" MakeScan.scan @ headers
          @ selected "python" PythonScan.scan
          @ selected "shell" ShellScan.scan
          @ selected "asm" (Native.scan "asm") @ selected "linker" (Native.scan "linker")
          @ selected "nix" NixScan.scan
        fun key (file,cs) = Scan.frame (file::Scan.sorted (map Headers.identity cs))
        val keys = map key (Paths.listItemsi contexts)
    in finish inputs refs (Snapshot.project (not (null keys)) env (Snapshot.provenance env langs mode profile keys) refs) end
  fun snapshot env = collect (fn _ => fn _ => fn doc => doc) env
  fun run owners files = #edges (snapshot {owners=owners,files=files,cfg=[]}
                                ["cargo","rust"] "filesystem" NONE Paths.empty)
  fun render edges = Snapshot.render {edges=edges,coverage=NONE,evidence=[]}
end
