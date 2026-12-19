structure Workspace :> sig
  val scan : string list -> string -> Owners.t -> string * Inventory.t
  val inventory : string -> Owners.t -> Inventory.t
end = struct
  structure F = OS.FileSys
  fun marker dir =
    let val path = OS.Path.concat (dir,".git")
    in if F.isLink path then Core.reject "E121" (Relative.loc dir) "symlinked Git metadata"
       else (ignore (Posix.FileSys.lstat path); true) end
    handle OS.SysErr (msg,SOME e) =>
      if e = Posix.Error.noent then false else raise OS.SysErr (msg,SOME e)
  fun inGit dir =
    (marker dir andalso (not (F.isDir (OS.Path.concat (dir,".git"))) orelse
      F.access (OS.Path.concat (dir,".git/HEAD"),[]))) orelse
    (dir <> "/" andalso inGit (OS.Path.dir dir))
  fun scan langs root owners =
    let val dir = F.fullPath root
        val repos = Owners.repositories owners
        val git = marker dir orelse inGit dir
        val base = if git then Git.scan langs dir else Inventory.scan langs dir repos
        fun mount (path,acc) =
          let val child = Inventory.directory dir path
          in if marker child then Inventory.mount path (Git.scan langs child) acc
             else Core.reject "E123" (Relative.loc path) "missing declared Git repository" end
    in (if git then "git-index" else "filesystem",List.foldl mount base repos) end
  fun inventory root owners = #2 (scan Language.all root owners)
end
