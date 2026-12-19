fun assert true = () | assert false = raise Fail "assertion failed"
val () = assert (Option.isSome (Core.id "a-1"))
val () = assert (not (Option.isSome (Core.id "1a")))
val () = assert (Core.path "./a//b" = SOME "a/b")
val () = List.app (fn s => assert (Core.path s = NONE)) ["", "/a", "../a", "C:/x"]
val pos = {file="input",line=2,column=4}
val () = assert (Core.display pos = "input:2:4")
val () = (Core.reject "E100" pos "bad" handle Core.Invalid d => assert (#at d = SOME pos))
