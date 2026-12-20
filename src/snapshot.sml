structure Snapshot = struct
  open Sexp Reference
  type t = {coverage:string list option,edges:Core.observation list,evidence:string list}
  (* Stable non-security comparison key. Never include raw variable values. *)
  fun fingerprint s =
    Word64.toString (CharVector.foldl (fn (c,w) =>
      Word64.* (Word64.xorb (w,Word64.fromInt (Char.ord c)),0wx100000001B3))
      0wxCBF29CE484222325 s)
  fun provenance ({cfg,owners,...}:env) langs mode profile contexts =
    [mode,String.concatWith "," (map (fn s => s ^ (if s="c" orelse s="make" orelse s="python" orelse s="shell" then "@2" else "@1")) langs),getOpt (profile,""),
     fingerprint (frame (Owners.declarations owners)),
     fingerprint (frame (Resolution.settings cfg)),fingerprint (frame contexts)]
  fun evidence ({site,kind,dest,context}:Reference.t) =
    let val target = case dest of
          Local path => ["local",path]
        | Directory path => ["directory",path]
        | Runtime key => ["runtime",key]
        | External (owner,k) => ["external",owner,k]
        | Generated (owner,k) => ["generated",owner,k]
    in frame (Core.display site::kind::context::target) end
  fun project multiple env coverage refs : t =
    let
        fun add (r:Reference.t,(seen,out)) =
          if #context r = "" orelse not multiple then (seen,r::out) else
          let val key = evidence {site= #site r,kind= #kind r,dest= #dest r,context=""}
          in if Paths.inDomain (seen,key) then (seen,out)
             else (Paths.insert (seen,key,()),r::out) end
        val (_,out) = List.foldl add (Paths.empty,[]) refs
    in {coverage=SOME coverage,edges=List.mapPartial (observation env) (rev out),
        evidence=map evidence refs} end
  val make = project true
  fun quoted (p,Quoted s) = s | quoted (p,_) = bad p "expected quoted metadata"
  fun validHash s = size s>0 andalso size s<=16 andalso CharVector.all Char.isHexDigit s
  fun collector s =
    let val (name,v) = first #"@" s
    in Option.isSome (Core.id name) andalso v<>"" andalso CharVector.all Char.isDigit v end

  (* Fields carry byte lengths. Reject malformed frames before replaying edges. *)
  fun detail item =
    let val p = #1 item
        val text = quoted item
        fun fail () = bad p "invalid observation evidence"
        fun fields s acc =
          if Substring.isEmpty s then rev acc
          else if length acc >= 6 then fail ()
          else
            let val (digits,tail) = Substring.splitl Char.isDigit s
                val () = if Substring.size digits>9 orelse not (Substring.isPrefix ":" tail)
                         then fail () else ()
                val n = case Int.fromString (Substring.string digits) of SOME x => x | NONE => fail ()
                val body = Substring.triml 1 tail
                val () = if n>Substring.size body then fail () else ()
                val (a,b) = Substring.splitAt (body,n)
            in fields b (Substring.string a::acc) end
    in case fields (Substring.full text) [] of
      site::kind::context::category::args =>
        if site<>"" andalso Option.isSome (Core.id kind) andalso
           (context="" orelse validHash context) andalso
           (case args of
              [target] => target<>"" andalso Language.member ["local","directory","runtime"] category
            | [provider,target] => Option.isSome (Core.id provider) andalso target<>"" andalso
                Language.member ["external","generated"] category
            | _ => false) then text else fail ()
    | _ => fail () end
  fun read pol (p,Form ((_,Atom "observations")::
                 (q,Form [(_,Atom "format"),(_,Atom "2")])::
                 (_,Form ((_,Atom "provenance")::fields))::
                 (_,Form ((_,Atom "evidence")::details))::items)) =
        let val meta = map quoted fields
            val () = case meta of
              [mode,langs,_,a,b,c] =>
                if Language.member ["git-index","filesystem"] mode andalso
                   List.all collector (String.fields (fn x => x= #",") langs) andalso List.all validHash [a,b,c] then ()
                else bad p "invalid provenance"
            | _ => bad p "missing provenance fields"
            val v1 = (q,Form [(q,Atom "format"),(q,Atom "1")])
        in {coverage=SOME meta,edges=Policy.observations pol (p,Form ((p,Atom "observations")::v1::items)),
            evidence=map detail details} end
    | read pol tree = {coverage=NONE,edges=Policy.observations pol tree,evidence=[]}

  fun write emit ({coverage,edges,evidence}:t) =
    let fun strings xs = String.concatWith " " (map Report.quote xs)
        fun line ({edge=(a,b,k),site={file,line,column},...}:Core.observation) =
          "  (edge " ^ strings [Core.name a,Core.name b] ^ " " ^ Core.name k ^ " " ^
          Report.quote file ^ " " ^ Int.toString line ^ " " ^ Int.toString column ^ ")\n"
        fun details [] = ()
          | details [x] = emit (Report.quote x)
          | details (x::xs) = (emit (Report.quote x); emit " "; details xs)
        val () = case coverage of NONE => emit "(observations (format 1)\n"
          | SOME values => (emit ("(observations (format 2)\n  (provenance " ^ strings values ^
              ")\n  (evidence "); details evidence; emit ")\n")
    in List.app (emit o line) edges; emit ")\n" end
  fun render doc =
    let val chunks = ref []
    in write (fn s => chunks:=s:: !chunks) doc; String.concat (rev (!chunks)) end
end
