structure Collect :> sig
  val run : Owners.t -> Inventory.t -> Core.observation list
  val render : Core.observation list -> string
end = struct
  fun run owners files =
    let val inputs = List.filter (Language.relevant ["cargo","rust"] o #1) (Inventory.sources files)
        val (manifests,rust) = List.partition (fn (f,_) => OS.Path.file f = "Cargo.toml") inputs
        val () = List.app (fn (f,_) => ignore (Owners.owner owners (Relative.loc f) f)) inputs
        fun resolve (p:Core.location,kind,target) =
          let val base = Relative.dir (#file p)
              val from = Owners.owner owners p (#file p)
              val dest = case target of
                Rust.Literal path =>
                  if Inventory.has files path then Owners.owner owners p path
                  else Core.reject "E140" p ("missing dependency " ^ path)
              | Rust.Output path =>
                  (case Relative.nearest (fn d =>
                     if Inventory.has files (Relative.join d "Cargo.toml") then SOME d else NONE) base of
                     SOME package => Owners.output owners p package path
                   | NONE => Core.reject "E140" p "no enclosing Cargo package")
          in {edge=(from,dest,valOf (Core.id kind)),site=p,input=p} end
        fun reference (p:Core.location,k,Rust.Literal s) =
              resolve (p,k,Rust.Literal (Relative.resolve p (Relative.dir (#file p)) s))
          | reference entry = resolve entry
        val cargo = map (fn (p,path) => resolve (p,"cargo",Rust.Literal path)) (Cargo.scan manifests)
        val sources = List.concat (map (fn f => map reference (Rust.scan f)) rust)
    in cargo @ sources end

  fun quote s = "\"" ^ String.translate (fn #"\"" => "\\\"" | #"\\" => "\\\\" | c => str c) s ^ "\""
  fun render observations =
    let fun line ({edge=(a,b,k),site={file,line,column},...}:Core.observation) =
          "  (edge " ^ String.concatWith " " [quote (Core.name a),quote (Core.name b),
            Core.name k,quote file,Int.toString line,Int.toString column] ^ ")\n"
    in "(observations (format 1)\n" ^ String.concat (map line observations) ^ ")\n" end
end
