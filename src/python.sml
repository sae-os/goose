structure PythonScan = struct
  open Scan Syntax
  fun scan (env as {cfg,files,...}:Reference.env) (input as (file,_)) =
    let val dir = Relative.dir file
        val doc = ref ""
        fun row (p,line) =
          let val s = trim (#1 (first #"#" line))
              fun site x = at p line x
              fun module k =
                let val name = clean p k
                    fun ascend d t = if starts ["."] t then ascend (Relative.resolve p d "..") (drop 1 t)
                                     else (d,t)
                    val (roots,rest) = if starts ["."] name then
                      let val (d,t) = ascend dir (drop 1 name) in ([d],t) end
                      else (dir::Resolution.roots cfg file "python" @ ["."],name)
                    fun paths root =
                      let val x = Relative.join root (replace "." "/" rest)
                      in [x^".py",Relative.join x "__init__.py"] end
                in Reference.resolve env (site k) "python" "python-import" name (flat paths roots) end
              fun literal key =
                case find key s of NONE => NONE | SOME n =>
                  let val tail = trim (drop (n+size key) s)
                  in if starts ["\"","'"] tail then SOME (#1 (first (String.sub (tail,0)) (drop 1 tail)))
                     else NONE end
              fun readFile base x = plain env (site x) "python" "python-read" base x
              fun contains k = String.isSubstring k s
              fun calls () =
                if contains "importlib.import_module(" then
                  [module (getOpt (literal "importlib.import_module(","<dynamic>"))]
                else if contains "Path(__file__).with_name(" then
                  [readFile dir (getOpt (literal "Path(__file__).with_name(","<dynamic>"))]
                else if contains "runpy.run_path(" then
                  [readFile "." (getOpt (literal "runpy.run_path(","<dynamic>"))]
                else if contains "subprocess." then
                  map (readFile ".") (List.filter localScript (String.tokens (Char.contains "\"'") s))
                else if contains ".read_text(" orelse contains ".read_bytes(" then
                  flat (fn x => case declared env (site x) "python-read" ("python:"^x) of [] => [readFile "." x] | refs => refs) (List.mapPartial literal ["Path("])
                else if contains "open(" andalso not (contains ".open(") andalso
                        not (List.exists contains [", \"w",", 'w",", \"a",", 'a"]) then
                  map (readFile ".") (List.mapPartial literal ["open("])
                else []
          in if !doc<>"" then (if contains (!doc) then doc:="" else ();[])
             else if starts ["\"\"\"","'''"] s then
               (if String.isSubstring (take 3 s) (drop 3 s) then () else doc:=take 3 s;[])
             else case words s of
               "import"::_ => map (fn x => module (#1 (first #" " (trim x)))) (split #"," (drop 7 s))
             | "from"::k::"import"::rest =>
                 if List.all (fn c => c= #".") (explode k) then
                   map (fn x => module (k ^ #1 (first #" " (trim x))))
                     (split #"," (String.concatWith " " rest))
                 else [module k]
             | _ => calls ()
          end
    in flat row (continuations (lines input)) end
end
