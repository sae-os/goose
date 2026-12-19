signature INVENTORY = sig
  type t
  val empty : t
  val mount : string -> t -> t -> t
  val add : t -> string -> string option -> t
  val has : t -> string -> bool
  val files : t -> string list
  val sources : t -> (string * string) list
  val relevant : string -> bool
  val directory : string -> string -> string
  val scan : string list -> string -> string list -> t
  val filesystem : string -> string list -> t
end

structure Inventory :> INVENTORY = struct
  structure F = OS.FileSys
  type t = string option Paths.map
  val empty = Paths.empty
  fun has t file = Paths.inDomain (t,file)
  fun relevant file = Language.relevant Language.all file
  fun files t = Paths.listKeys t
  fun add t file bytes =
    let val p = Relative.loc file
    in if not (Utf8.valid file) then Core.reject "E120" (Relative.loc ".") "invalid UTF-8 filename"
       else if has t file then Core.reject "E120" p "duplicate inventory path"
       else if relevant file andalso Option.isSome bytes then
         (ignore (Relative.checked p file);
          case bytes of SOME s =>
            if Utf8.valid s then Paths.insert (t,file,bytes)
            else Core.reject "E120" p "invalid UTF-8 source"
          | NONE => Core.reject "E120" p "missing source")
       else Paths.insert (t,file,NONE)
    end
  fun mount prefix child parent = Paths.foldli (fn (path,bytes,acc) =>
    add acc (Relative.join prefix path) bytes) parent child
  fun sources t = List.mapPartial (fn (f,SOME s) => SOME (f,s) | _ => NONE) (Paths.listItemsi t)
  fun directory root path =
    let fun descend (part,parent) =
          let val d = OS.Path.concat (parent,part)
          in if F.isLink d orelse not (F.isDir d) then
               Core.reject "E121" (Relative.loc path) "expected real directory"
             else d end
    in List.foldl descend root (String.tokens (fn c => c = #"/") path) end
  fun read file =
    let val stream = TextIO.openIn file
    in TextIO.inputAll stream before TextIO.closeIn stream
       handle e => (TextIO.closeIn stream; raise e) end
  fun entries dir =
    let val stream = F.openDir dir
        fun loop acc = case F.readDir stream of NONE => acc | SOME f => loop (f::acc)
    in loop [] before F.closeDir stream handle e => (F.closeDir stream; raise e) end
  fun scan langs root excluded =
    let fun visit (path,t) =
          let val file = OS.Path.concat (root,path)
          in if List.exists (fn x => x = path) excluded then t
             else if F.isLink file then Core.reject "E121" (Relative.loc path) "symlink in inventory"
             else if F.isDir file then
               List.foldl (fn (f,acc) =>
                 if f = ".git" then Core.reject "E121" (Relative.loc path) "undeclared nested repository"
                 else visit (Relative.join path f,acc)) t (entries file)
             else if Posix.FileSys.ST.isReg (Posix.FileSys.lstat file) then
               add t path (if Language.relevant langs path then SOME (read file) else NONE)
             else Core.reject "E121" (Relative.loc path) "unsupported filesystem entry"
          end
    in visit (".",empty) end
  val filesystem = scan Language.all
end
