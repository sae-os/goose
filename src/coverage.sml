structure Coverage = struct
  open Result Reference
  fun report langs inputs mode refs edges =
    let fun count f xs = Number (List.foldl (fn (x,n) => if f x then n+1 else n) 0 xs)
        fun collector lang = (lang,count (fn (file,_) => Language.matches lang file) inputs)
        fun sites select = Array (List.mapPartial (fn ({site,dest,...}:Reference.t) =>
          Option.map (fn label => Object [("site",Text (Core.display site)),("label",Text label)])
            (select dest)) refs)
    in [("complete",Flag true),("mode",Text mode),("uniqueFiles",Number (length inputs)),
        ("collectors",Object (map collector langs)),("resolvedEdges",Number (length edges)),
        ("generated",sites (fn Generated (id,_) => SOME id | _ => NONE)),
        ("external",sites (fn External (id,_) => SOME id | _ => NONE)),
        ("runtime",sites (fn Runtime k => SOME k | _ => NONE)),
        ("directories",sites (fn Directory d => SOME d | _ => NONE)),
        ("unresolved",Array []),("unsupported",Array [])] end

  (* A failed scan stops at the first blocking diagnostic. *)
  fun failure entries =
    let fun issue (_, {at,code,message}:Core.diagnostic) =
          Object [("code",Text code),("location",Text (case at of NONE => "" | SOME p => Core.display p)),
                  ("message",Text message)]
        fun matches term (_, {message,...}:Core.diagnostic) = String.isSubstring term message
        val (unknown,rest) = List.partition (matches "unresolved") entries
        val (unsupported,other) = List.partition (matches "unsupported") rest
    in [("complete",Flag false),("unresolved",Array (map issue unknown)),
        ("unsupported",Array (map issue unsupported)),("errors",Array (map issue other))] end
end
