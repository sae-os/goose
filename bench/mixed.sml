val samples = Vector.fromList [
 (".rs","const TXT: &str = include_str!(\"data.txt\");"),
 (".c","#include \"data.txt\""),(".mk","include data.txt"),
 (".py","open('data.txt')"),(".sh","cat data.txt"),
 (".nix","builtins.readFile ./data.txt"),(".ld","INPUT(data.txt)"),
 (".asm","%include \"data.txt\"")]
fun generate root n =
  let fun write name body =
        let val out = TextIO.openOut (OS.Path.concat (root,name))
        in TextIO.output (out,body ^ "\n"); TextIO.closeOut out end
      fun loop 0 = ()
        | loop i =
          let val (suffix,body) = Vector.sub (samples,i mod Vector.length samples)
          in write ("file" ^ Int.toString i ^ suffix) body; loop (i-1) end
  in write "data.txt" "input"; loop n end
val () = case CommandLine.arguments () of
  [root,n] => generate root (valOf (Int.fromString n))
  | _ => raise Fail "expected directory and count"
