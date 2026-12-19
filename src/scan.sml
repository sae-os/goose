structure Scan = struct
  fun bad p s = Core.reject "E161" p s
  fun trim s = Substring.string (Substring.dropr Char.isSpace
                 (Substring.dropl Char.isSpace (Substring.full s)))
  fun drop n s = String.extract (s,Int.min (n,size s),NONE)
  fun take n s = String.substring (s,0,Int.min (n,size s))
  fun first c s =
    let val (a,b) = Substring.splitl (fn x => x <> c) (Substring.full s)
    in (Substring.string a,drop 1 (Substring.string b)) end
  fun split c s = String.tokens (fn x => x = c) s
  fun words s = String.tokens Char.isSpace s
  fun lines (file,text) =
    ListPair.map (fn (i,s) => ({file=file,line=i+1,column=1}:Core.location,s))
      (let val xs = String.fields (fn c => c = #"\n") text in (List.tabulate (length xs,fn i => i),xs) end)
  fun find sub s =
    let val (a,b) = Substring.position sub (Substring.full s)
    in if Substring.isEmpty b then NONE else SOME (Substring.size a) end
  fun at ({file,line,column}:Core.location) s sub =
    {file=file,line=line,column=column+getOpt (find sub s,0)}
  fun replace old new s =
    let fun loop rest acc =
          case find old rest of NONE => String.concat (rev (rest::acc))
          | SOME n => loop (drop (n+size old) rest) (new::take n rest::acc)
    in loop s [] end
  fun strip s =
    if size s >= 2 andalso Char.contains "\"'" (String.sub (s,0)) andalso
       String.sub (s,0) = String.sub (s,size s-1)
    then String.substring (s,1,size s-2) else s
  fun sorted xs = ListMergeSort.uniqueSort String.compare xs
  fun flat f xs = List.concat (map f xs)
  fun starts prefixes s = List.exists (fn k => String.isPrefix k s) prefixes
  fun ends suffixes s = List.exists (fn k => String.isSuffix k s) suffixes
  fun frame xs = String.concat (map (fn s => Int.toString (size s) ^ ":" ^ s) xs)
  fun clean p s =
    if s = "" orelse CharVector.exists Char.isCntrl s then bad p "invalid declaration" else s
end
