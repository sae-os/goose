fun assert true = () | assert false = raise Fail "assertion failed"
val () = assert (Option.isSome (Core.id "a-1"))
val () = assert (not (Option.isSome (Core.id "1a")))
val () = assert (Core.path "./a//b" = SOME "a/b")
val () = List.app (fn s => assert (Core.path s = NONE)) ["", "/a", "../a", "C:/x"]
val pos = {file="input",line=2,column=4}
val () = assert (Core.display pos = "input:2:4")
val () = (Core.reject "E100" pos "bad" handle Core.Invalid d => assert (#at d = SOME pos))

val parse = Sexp.read "test"
val () = case parse "; heading\r\n (a \"b\\\"c\\\\d\" ())" of
  ({line=2,column=2,...}, Sexp.Form [(_,Sexp.Atom "a"),(_,Sexp.Quoted "b\"c\\d"),
                                    (_,Sexp.Form [])]) => ()
| _ => raise Fail "reader"
fun invalid f = (ignore (f ()); raise Fail "accepted invalid input")
                handle Core.Invalid _ => ()
val () = List.app (fn s => invalid (fn () => parse s))
  ["", "(", ")", "() ()", "\"", "\"\\q\"", String.implode (List.tabulate (129,fn _ => #"("))]

fun ident s = valOf (Core.id s)
fun link (a,b) = (ident a,ident b,ident "cargo")
val edges = map link [("a","b"),("b","c"),("c","a"),("a","b"),("q","q"),
                      ("a","x"),("x","y"),("y","x"),("z","w")]
val () = assert (Graph.cycles edges = [["a","b","c","a"],["x","y","x"]])
val () = assert (Graph.cycles edges = Graph.cycles (rev edges))
val () = assert (null (Graph.cycles (map link [("a","b"),("b","c")])))
