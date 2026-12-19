structure Regression :> sig
  val compare : bool -> Analysis.t -> Analysis.t -> Diff.change list
  val fails : Diff.change list -> bool
  val warning : string
end = struct
  open Result
  val warning = "DANGER: enforcing across different policies. Policy changes alone can change the verdict."
  fun fails changes = List.exists (fn (c:Diff.change) => #severity c = "error") changes
  fun metrics (a:Analysis.t) (b:Analysis.t) =
    let val old = Analysis.metrics (#graph a)
        val current = Analysis.metrics (#graph b)
        fun node (v,now,acc) =
          case Paths.find (old,v) of
            NONE => acc
          | SOME prior =>
            let fun compare ((key,x),(name,y),rest) =
                  if key <> name then raise Fail "metric schema mismatch"
                  else if IntInf.fromInt (#1 x) * IntInf.fromInt (#2 y) =
                          IntInf.fromInt (#1 y) * IntInf.fromInt (#2 x)
                          andalso (#2 x = 0) = (#2 y = 0) then rest
                  else let val level = Policy.metric (#policy b) key
                           val changed = Policy.metric (#policy a) key <> level
                       in {category="metric",key=v ^ " " ^ key,old=Ratio x,new=Ratio y,
                           severity=if Analysis.increased (x,y) then level else "info",
                           cause=if changed then "mixed" else "observations"}::rest end
            in ListPair.foldrEq compare acc (prior,now) end
    in Paths.foldri node [] current end

  (* A current group introduces cyclic pairs iff its members did not all
     belong to one previous group. This avoids materializing quadratic pairs. *)
  fun cycles (a:Analysis.t) (b:Analysis.t) =
    let val old = List.foldl (fn (xs,m) =>
          List.foldl (fn (v,m) => Paths.insert (m,v,hd xs)) m xs) Paths.empty (#groups a)
        val previous = Policy.severity (#policy a)
        val current = Policy.severity (#policy b)
        fun item xs =
          let val group = Paths.find (old,hd xs)
              val fresh = not (Option.isSome group) orelse
                          List.exists (fn x => Paths.find (old,x) <> group) xs
              val promoted = current = Policy.Error andalso previous <> Policy.Error
          in if not fresh andalso not promoted then NONE
             else SOME {category="cyclic-pairs",key=String.concatWith ", " xs,
                        old=Flag (not fresh),new=Flag true,
                        severity=case current of Policy.Error => "error" | Policy.Warning => "warning"
                                                | Policy.Off => "info",
                        cause=if not fresh then "policy" else if current <> previous then "mixed"
                              else "observations"} end
    in List.mapPartial item (#groups b) end
  fun compare exact a b = Diff.structural exact a b @ cycles a b @ metrics a b
end
