(* Binary dependency tree with edges from each child to its parent. *)
fun name i = "\"n" ^ Int.toString i ^ "\""
fun generate n dir =
  let fun write file tag item =
        let val out = TextIO.openOut (OS.Path.concat (dir,file))
            fun put s = TextIO.output (out,s)
            fun loop i = if i >= n then () else (put (item i); loop (i+1))
        in put ("(" ^ tag ^ " (format 1)\n"); loop 0; put ")\n"; TextIO.closeOut out end
      fun component i = "(component " ^ name i ^ ")\n"
      fun edge 0 = ""
        | edge i = "(edge " ^ name i ^ " " ^ name ((i-1) div 2) ^
                   " cargo \"source\" " ^ Int.toString i ^ " 1)\n"
  in write "policy" "policy" component; write "obs" "observations" edge end
val () = case CommandLine.arguments () of
  [n,dir] => generate (valOf (Int.fromString n)) dir
| _ => raise Fail "expected size and directory"
