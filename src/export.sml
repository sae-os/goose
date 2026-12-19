(* A single result tree keeps the human and machine reports in sync. *)
structure Result = struct
  datatype value = Object of (string * value) list | Array of value list
                 | Text of string | Number of int | Flag of bool | Ratio of Analysis.ratio
  fun strings xs = Array (map Text xs)
  fun ratio (_,0) = "null"
    | ratio (n,1) = Int.toString n
    | ratio (n,d) = Real.fmt (StringCvt.FIX (SOME 9)) (Real.fromInt n / Real.fromInt d)
  fun encode (Object fields) =
        "{" ^ String.concatWith "," (map (fn (k,v) => Report.quote k ^ ":" ^ encode v) fields) ^ "}"
    | encode (Array xs) = "[" ^ String.concatWith "," (map encode xs) ^ "]"
    | encode (Text s) = Report.quote s
    | encode (Flag b) = Bool.toString b
    | encode (Number n) = Int.toString n
    | encode (Ratio r) = ratio r
  fun json cmd status fields =
    encode (Object ([("version",Number 1),("command",Text cmd),("exit",Number status)] @ fields)) ^ "\n"

  fun human fields =
    let
      fun line pad s = pad ^ s ^ "\n"
      fun scalar (Text s) = s
        | scalar (Ratio (_,0)) = "undefined"
        | scalar v = encode v
      fun field pad ("path",Array xs) =
            line pad ("path: " ^ String.concatWith " -> " (map scalar xs))
        | field pad (k,Array []) = line pad (k ^ ": []")
        | field pad (k,Array xs) =
            if List.all (fn Text _ => true | _ => false) xs
            then line pad (k ^ ": " ^ String.concatWith ", " (map scalar xs))
            else line pad (k ^ ":") ^ String.concat (map (item (pad ^ "  ")) xs)
        | field pad (k,Object fields) = line pad (k ^ ":") ^ object (pad ^ "  ") fields
        | field pad (k,v) = line pad (k ^ ": " ^ scalar v)
      and object pad fields = String.concat (map (field pad) fields)
      and item pad (Array xs) =
            if List.all (fn Text _ => true | _ => false) xs
            then line pad (String.concatWith ", " (map scalar xs))
            else String.concat (map (item pad) xs)
        | item pad (Object [("file",f),("line",n),("column",c)]) =
            line pad (String.concatWith ":" (map scalar [f,n,c]))
        | item pad (Object [("from",a),("to",b),("kind",kind),("allowed",Flag ok),
                           ("count",count),("evidence",Array sites)]) =
            line pad (scalar a ^ " -> " ^ scalar b ^ "  " ^ scalar kind ^
                      (if ok then "  allowed" else "  forbidden") ^ "  x" ^ scalar count) ^
            String.concat (map (item (pad ^ "  ")) sites)
        | item pad (Object [("category",cat),("key",key),("before",x),("after",y),
                           ("severity",severity),("cause",cause)]) =
            line pad ("[" ^ scalar severity ^ "] " ^ scalar cat ^ "  " ^ scalar key ^
                      "  " ^ scalar x ^ " -> " ^ scalar y ^ " (" ^ scalar cause ^ ")")
        | item pad (Object [("component",v),("distance",n)]) =
            line pad (scalar n ^ "  " ^ scalar v)
        | item pad (Object xs) = object pad xs
        | item pad v = line pad (scalar v)
    in object "" fields end
  fun site ({file,line,column}:Core.location) =
    Object [("file",Text file),("line",Number line),("column",Number column)]
  fun edge ({src,dst,kind,allowed,sites}:Analysis.relationship) =
    Object [("from",Text src),("to",Text dst),("kind",Text kind),("allowed",Flag allowed),
            ("count",Number (length sites)),("evidence",Array (map site sites))]
end

structure Export :> sig
  val graph : string -> Analysis.t -> string
end = struct
  open Result
  fun graph format ({edges,groups,graph,...}:Analysis.t) =
    let val nodes = Graph.nodes graph
        val lookup = List.foldl (fn (xs,m) =>
          List.foldl (fn (x,m) => Paths.insert (m,x,hd xs)) m xs) Paths.empty groups
        fun group x = Paths.find (lookup,x)
        fun label x = case group x of NONE => x | SOME g => x ^ " (cycle " ^ g ^ ")"
        (* Component IDs have a restricted alphabet. Prefix and hex-encode
           Mermaid identifiers so keywords and punctuation cannot collide. *)
        fun key x = "n" ^ String.translate (fn c => Int.fmt StringCvt.HEX (Char.ord c)) x
        fun node x = case format of
            "dot" => "  " ^ Report.quote x ^ " [label=" ^ Report.quote (label x) ^ "];\n"
          | "mermaid" => "  " ^ key x ^ "[" ^ Report.quote (label x) ^ "]\n"
          | _ => "  " ^ label x ^ "\n"
        fun arc ({src,dst,kind,allowed,sites}:Analysis.relationship) =
          let val info = kind ^ " x" ^ Int.toString (length sites) ^
                         (if allowed then " allowed" else " forbidden")
          in case format of
               "dot" => "  " ^ Report.quote src ^ " -> " ^ Report.quote dst ^
                 " [label=" ^ Report.quote info ^ (if allowed then "" else ",color=red") ^ "];\n"
             | "mermaid" => "  " ^ key src ^ " -->|" ^ info ^ "| " ^ key dst ^ "\n"
             | _ => "  " ^ src ^ " -> " ^ dst ^ "  " ^ info ^ "\n"
          end
        val (prefix,postfix) = case format of
            "dot" => ("digraph goose {\n","}\n")
          | "mermaid" => ("flowchart LR\n","")
          | _ => ("Components\n","")
    in if format = "json" then json "graph" 0
          [("components",strings nodes),("cycles",Array (map strings groups)),
           ("relationships",Array (map edge edges))]
       else prefix ^ String.concat (map node nodes) ^
            (if format = "text" then "Dependencies\n" else "") ^
            String.concat (map arc edges) ^ postfix
    end
end
