structure Reference = struct
  open Scan
  type env = {owners:Owners.t,files:Inventory.t,cfg:Resolution.t}
  datatype destination = Local of string | Generated of string * string
                       | External of string * string | Directory of string | Runtime of string
  type t = {site:Core.location,kind:string,dest:destination,context:string}
  fun refAt site kind dest : t = {site=site,kind=kind,dest=dest,context=""}
  fun direct site kind target = refAt site kind (Local target)
  fun resolve ({cfg,files,...}:env) (p:Core.location) lang kind key candidates =
    let val file = #file p
        val lookup = fn tag => Resolution.lookup cfg tag file (lang ^ ":" ^ key)
        fun localFile f = if Inventory.has files f then direct p kind f
                          else bad p ("missing mapped dependency " ^ f)
    in case List.find (Inventory.has files) candidates of
      SOME f => localFile f
    | NONE =>
      (case (lookup "map",lookup "generated",Resolution.external cfg file lang key) of
        (SOME f,NONE,NONE) => localFile f
      | (NONE,SOME name,NONE) => refAt p kind (Generated (name,key))
      | (NONE,NONE,SOME name) => refAt p kind (External (name,key))
      | (NONE,NONE,NONE) => bad p ("unresolved " ^ lang ^ ":" ^ key ^ " (declare a mapping or provider)")
      | _ => bad p ("ambiguous resolution for " ^ key))
    end
  fun observation ({owners,files,...}:env) ({site,kind,dest,...}:t) =
    let val from = Owners.owner owners site (#file site)
        fun edge target = SOME {edge=(from,target,valOf (Core.id kind)),site=site,input=site}
    in case dest of
      Local path => if Inventory.has files path then edge (Owners.owner owners site path)
                    else Core.reject "E140" site ("missing dependency " ^ path)
    | Generated (name,_) => edge (valOf (Core.id name))
    | _ => NONE end
end
