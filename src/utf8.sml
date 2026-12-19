(* Reject truncated, overlong, surrogate and out-of-range sequences before
   input bytes can reach JSON strings. *)
structure Utf8 :> sig val valid : string -> bool end = struct
  fun valid s =
    let
      fun byte i = if i < size s then Char.ord (String.sub (s,i)) else ~1
      fun between n lo hi = lo <= n andalso n <= hi
      fun tail i = between (byte i) 128 191
      fun loop i =
        if i = size s then true
        else let val a = byte i and b = byte (i+1)
             in if a < 128 then loop (i+1)
                else if between a 194 223 then tail (i+1) andalso loop (i+2)
                else if between a 224 239 then
                  between b (if a = 224 then 160 else 128) (if a = 237 then 159 else 191)
                  andalso tail (i+2) andalso loop (i+3)
                else between a 240 244 andalso
                  between b (if a = 240 then 144 else 128) (if a = 244 then 143 else 191)
                  andalso tail (i+2) andalso tail (i+3) andalso loop (i+4)
             end
    in loop 0 end
end
