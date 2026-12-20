structure MakeScan = struct
  open Scan Syntax
  fun scan env (input as (file,_)) =
    let val root = getOpt (binding env file "CURDIR",".")
        val defs = ref Paths.empty
        val physical = Vector.fromList (lines input)
        fun scriptSite (p:Core.location) (offset:int*int) x =
          let fun loop i start =
                if i >= Vector.length physical then (p,offset)
                else let val (q,line) = Vector.sub (physical,i)
                     in case find x (drop start line) of
                       SOME n => ({file=file,line=i+1,column=start+n+1},(i,start+n+size x))
                     | NONE => if ends ["\\"] line then loop (i+1) 0 else (p,offset) end
          in loop (#1 offset) (#2 offset) end
        fun condition s =
          let val (opn,rest) = first #" " (trim s)
              val (a,b) = first #"," (unparen (trim rest))
              val key = unparen (drop 1 (trim a))
              fun test x = if opn="ifeq" then x=trim b else x<>trim b
          in case opn of
               "else" => Profile.Otherwise
             | "endif" => Profile.Leave
             | "ifdef" => Profile.Enter (Option.map (fn x => x<>"") (binding env file (trim rest)))
             | "ifndef" => Profile.Enter (Option.map (fn x => x="") (binding env file (trim rest)))
             | _ => if opn="ifeq" orelse opn="ifneq"
                    then Profile.Enter (Option.map test (binding env file key)) else Profile.Source end

        fun expand p depth args s =
          if depth > 24 orelse size s > 65536 then bad p "Make expansion limit"
          else
            let fun sub x = expand p (depth+1) args x
                fun lookup name =
                  case List.find (fn (k,_) => k=name) args of SOME (_,v) => v
                  | NONE => (case binding env file name of SOME v => v
                    | NONE => case Paths.find (!defs,name) of
                        SOME v => sub v | NONE => bad p ("bind Make variable " ^ name))
                fun evaluate expr =
                  let val (f,x) = first #" " expr
                      val (a,b) = first #"," x
                      fun affix opn =
                        let val prefix = sub a
                            val values = words (sub b)
                        in if size prefix > 65536 div Int.max (1,length values)
                           then bad p "Make expansion limit"
                           else String.concatWith " " (map (opn prefix) values) end
                  in case f of
                    "addprefix" => affix (fn pre => fn v => pre ^ v)
                  | "addsuffix" => affix (fn suf => fn v => v ^ suf)
                  | "strip" => trim (sub x)
                  | "abspath" => Relative.resolve p root (sub x)
                  | "subst" => let val (to,body) = first #"," b
                                   val from = sub a
                               in if from="" then bad p "empty substitution"
                                  else let val target = sub to
                                           val source = sub body
                                           fun check rest budget =
                                             let val (chunk,suffix) = Substring.position from rest
                                                 val left = budget - Substring.size chunk
                                             in if left<0 then bad p "Make substitution expansion limit"
                                                else if Substring.isEmpty suffix then ()
                                                else check (Substring.triml (size from) suffix) (left-size target)
                                             end
                                       in check (Substring.full source) 65536;
                                          replace from target source end end
                  | "call" =>
                      let val vals = map sub (String.fields (fn c => c = #",") b)
                          val params = ListPair.zip (List.tabulate (length vals,fn i => Int.toString (i+1)),vals)
                      in expand p (depth+1) (params @ args) ("$(" ^ a ^ ")") end
                  | _ => lookup (sub expr) end
                fun close i level =
                  if i >= size s then bad p "unclosed Make expression"
                  else case String.sub (s,i) of
                    #"(" => close (i+1) (level+1)
                  | #")" => if level=1 then i else close (i+1) (level-1)
                  | _ => close (i+1) level
            in case find "$(" s of NONE => s
             | SOME n => let val last = close (n+2) 1
                              val v = evaluate (String.substring (s,n+2,last-n-2))
                          in sub (take n s ^ v ^ drop (last+1) s) end end

        fun row (p,raw) =
          let val line = trim (#1 (first #"#" raw))
              fun emit k s = plain env (at p raw s) "make" k root s
              fun files s = words (expand p 0 [] s)
              fun prereq s = String.isSubstring "/" s orelse String.isSubstring "." s
              fun recipe s =
                let fun token x =
                      let val (_,rhs) = first #"=" x
                          val value = if rhs="" then x else rhs
                      in if starts ["\"","'"] value then drop 1 value else value end
                    val scripts = List.filter localScript (map token (fileTokens s))
                    fun walk _ [] = []
                      | walk offset (x::xs) =
                          let val (q,next) = scriptSite p offset x
                          in plain env q "make" "make-recipe" root (expand q 0 [] x)::walk next xs end
                in walk (#line p-1,0) scripts end
              val (lhs,rhs) = first #"=" line
              val name = trim (if ends [":","?","+"] lhs then take (size lhs-1) lhs else lhs)
          in case words line of [] => []
           | cmd::rest =>
             if starts ["\t"] raw then recipe (drop (if starts ["@","-"] line then 1 else 0) line)
             else if Language.member ["include","-include","sinclude"] cmd then
               map (emit "make-include") (files (String.concatWith " " rest))
             else if String.isSubstring "=" line andalso length (words name)=1
                      andalso not (String.isSubstring ":" name) then
               let val old = Paths.find (!defs,name)
                   val v = if ends ["?"] lhs then getOpt (old,trim rhs)
                           else if ends ["+"] lhs then getOpt (old,"") ^ " " ^ trim rhs else trim rhs
               in defs := Paths.insert (!defs,name,v); [] end
             else if String.isSubstring ":" line andalso not (starts [".PHONY","$("] line) then
               let val (deps,cmd) = first #";" (#2 (first #":" line))
                   fun dep x = if prereq x orelse starts ["$("] x then
                       map (emit "make-prerequisite") (List.filter prereq (files x)) else []
               in if String.isSubstring "=" deps then [] else flat dep (words deps) @ recipe cmd end
             else []
          end
        (* Keep correlated assignments together across unknown conditionals. *)
        fun merge p states =
          let fun insert (m,acc) =
                if List.exists (fn other => Paths.listItemsi m = Paths.listItemsi other) acc
                then acc else m::acc
              val xs = List.foldl insert [] states
          in if length xs > 256 then bad p "Make branch limit, select a profile" else rev xs end
        fun step ((p,s),(states,stack,acc)) =
          case condition s of
            Profile.Enter value =>
              let fun arm b = if value=SOME b then [] else states
              in (arm false,(arm true,[],false)::stack,acc) end
          | Profile.Otherwise =>
              (case stack of (pending,done,false)::rest =>
                 let val restCond = trim (#2 (first #" " (trim s)))
                     val completed = merge p (done @ states)
                     fun enter (value:bool option) =
                       let fun arm b = if value=SOME b then [] else pending
                       in (arm false,(arm true,completed,false)::rest,acc) end
                 in if restCond="" orelse starts ["#"] restCond then
                      (pending,([],completed,true)::rest,acc)
                    else case condition restCond of Profile.Enter v => enter v
                      | _ => bad p "invalid else condition" end
               | _ => bad p "unexpected else")
          | Profile.Leave =>
              (case stack of (other,done,_)::rest => (merge p (done @ other @ states),rest,acc)
               | [] => bad p "unexpected endif")
          | _ =>
              let fun apply state =
                    let val () = defs:=state
                        val refs = row (p,s)
                    in (!defs,refs) end
                  val results = map apply states
                  fun add (r,(seen,out)) =
                    let val k = Snapshot.evidence r
                    in if Paths.inDomain (seen,k) then (seen,out)
                       else (Paths.insert (seen,k,()),r::out) end
                  val out = case results of [(_,refs)] => List.revAppend (refs,acc)
                    | _ => #2 (List.foldl add (Paths.empty,acc) (flat #2 results))
              in (map #1 results,stack,out) end
        val (_,stack,acc) = List.foldl step ([Paths.empty],[],[]) (continuations (lines input))
    in if null stack then rev acc else bad (Relative.loc file) "unclosed Make conditional" end
end
