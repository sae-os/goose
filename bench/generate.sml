(* Each source imports the same data file. Unique sites test evidence retention. *)
fun write path text =
  let val stream = TextIO.openOut path
  in TextIO.output (stream,text); TextIO.closeOut stream end

fun generate root count =
  let fun at name = OS.Path.concat (root,name)
      fun loop 0 = ()
        | loop n = (write (at ("unit" ^ Int.toString n ^ ".rs"))
                     "const TEXT: &str = include_str!(\"data.txt\");\n";
                    loop (n-1))
  in write (at "data.txt") "example\n"; loop count end

val () = case CommandLine.arguments () of
    [root,n] => generate root (valOf (Int.fromString n))
  | _ => raise Fail "expected fixture directory and file count"
