signature REPORT = sig
  val quote : string -> string
  type entry = bool * Core.diagnostic
  val human : entry -> string
  val json : int -> entry list -> string
end

structure Report :> REPORT = struct
  type entry = bool * Core.diagnostic
  fun level true = "error" | level false = "warning"
  fun human (err,{code,message,at}:Core.diagnostic) =
    level err ^ "[" ^ code ^ "]: " ^ message ^ "\n" ^
    (case at of NONE => "" | SOME loc => "  --> " ^ Core.display loc ^ "\n")

  fun escape #"\"" = "\\\""
    | escape #"\\" = "\\\\"
    | escape c =
        if Char.ord c < 32 then
          "\\u00" ^ StringCvt.padLeft #"0" 2 (Int.fmt StringCvt.HEX (Char.ord c))
        else str c
  fun quote s = "\"" ^ (if CharVector.exists (fn c => Char.ord c < 32 orelse
    c = #"\"" orelse c = #"\\") s then String.translate escape s else s) ^ "\""
  fun location NONE = "null"
    | location (SOME {file,line,column}) =
        "{\"file\":" ^ quote file ^ ",\"line\":" ^ Int.toString line ^
        ",\"column\":" ^ Int.toString column ^ "}"
  fun diagnostic (err,{code,message,at}:Core.diagnostic) =
    "{\"severity\":" ^ quote (level err) ^ ",\"code\":" ^ quote code ^
    ",\"message\":" ^ quote message ^ ",\"location\":" ^ location at ^ "}"
  fun json status entries =
    "{\"version\":1,\"exit\":" ^ Int.toString status ^ ",\"diagnostics\":[" ^
    String.concatWith "," (map diagnostic entries) ^ "]}\n"
end
