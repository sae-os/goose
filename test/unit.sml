fun assert true = () | assert false = raise Fail "assertion failed"
val () = assert (Option.isSome (Core.id "a-1"))
val () = assert (not (Option.isSome (Core.id "1a")))
val () = assert (Core.path "./a//b" = SOME "a/b")
val () = List.app (fn s => assert (Core.path s = NONE)) ["", "/a", "../a", "C:/x"]
val pos = {file="input",line=2,column=4}
val () = assert (Core.display pos = "input:2:4")
val () = (Core.reject "E100" pos "bad" handle Core.Invalid d => assert (#at d = SOME pos))

val parse = Sexp.read "test"
val () = case parse "; heading\r\n (a \"b\\\"c\\\\d\" ())" of
  ({line=2,column=2,...}, Sexp.Form [(_,Sexp.Atom "a"),(_,Sexp.Quoted "b\"c\\d"),
                                    (_,Sexp.Form [])]) => ()
| _ => raise Fail "reader"
fun invalid f = (ignore (f ()); raise Fail "accepted invalid input")
                handle Core.Invalid _ => ()
val () = List.app (fn s => invalid (fn () => parse s))
  ["", "(", ")", "() ()", "\"", "\"\\q\"", String.implode (List.tabulate (129,fn _ => #"("))]

fun ident s = valOf (Core.id s)
fun link (a,b) = (ident a,ident b,ident "cargo")
val edges = map link [("a","b"),("b","c"),("c","a"),("a","b"),("q","q"),
                      ("a","x"),("x","y"),("y","x"),("z","w")]
val () = assert (Graph.cycles edges = [["a","b","c","a"],["x","y","x"]])
val () = assert (Graph.cycles edges = Graph.cycles (rev edges))
val () = assert (null (Graph.cycles (map link [("a","b"),("b","c")])))

fun policy extra = Policy.decode (parse ("(policy (format 1) " ^ extra ^
  " (component \"a\") (component \"b\"))"))
fun observe p s = Policy.observations p (parse ("(observations (format 1)\n" ^ s ^ ")"))
val ab = "(allow \"a\" \"b\" cargo)"
val ba = "(allow \"b\" \"a\" cargo)"
val p = policy ab
val sample = "(edge \"a\" \"b\" cargo \"src/x\" 9 2)"
val obs = hd (observe p sample)
val () = assert (#line (#input obs) = 2 andalso #line (#site obs) = 9)
val () = assert (Policy.permits p (#edge obs))
val () = List.app (fn s => invalid (fn () => policy s))
  [ab ^ ab, "(component \"a\")", "(exception x)", "(cycles warn)",
   "(cycles off)(cycles off)", "(allow \"a\" \"c\" cargo)"]
val () = List.app (fn s => invalid (fn () => observe p s))
  ["(waive x)", "(edge \"a\" \"c\" cargo \"x\" 1 1)",
   "(edge \"a\" \"b\" cargo \"x\" 1 999999999999999999999999999999)"]
val () = invalid (fn () => Policy.decode (parse "(policy (format 2))"))

fun check rules input =
  let val cfg = policy rules in Engine.check cfg (observe cfg input) end
val reverseEdge = "(edge \"b\" \"a\" cargo \"b/file\" 1 1)"
val both = sample ^ reverseEdge
fun codes fs = map (#code o Engine.describe) fs
val () = List.app (fn (mode,expected) =>
  let val setting = "(cycles " ^ mode ^ ")"
      val legal = check (ab ^ ba ^ setting) both
      val illegal = check (ab ^ setting) both
  in assert (codes legal = expected);
     assert (List.exists Engine.error legal = (mode = "error"));
     assert (codes illegal = "E201" :: expected andalso List.exists Engine.error illegal)
  end) [("error",["E202"]),("warning",["W202"]),("off",[])]
val () = assert (codes (check (ab ^ ba) both) = ["E202"])
val () = assert (codes (check "" (sample ^ sample)) = ["E201"])
val () = assert (null (check "" "(edge \"a\" \"a\" source-import \"x\" 1 1)"))
val wrong = "(edge \"a\" \"b\" source-import \"src/x\" 9 2)"
val other = "(edge \"a\" \"b\" source-import \"src/y\" 9 2)"
val () = assert (codes (check ab (wrong ^ other)) = ["E201","E201"])
val () = assert (map Engine.describe (check ab (wrong ^ other)) =
                 map Engine.describe (check ab (other ^ wrong)))

val () = assert (Utf8.valid "\240\159\170\191")
val () = List.app (fn s => invalid (fn () => parse s))
  ["\"\192\128\"", "\"\237\160\128\"", "\"\244\144\128\128\"", "\"\195\""]
val () = assert (Report.human (false,{code="W",message="warning",at=NONE}) =
                 "warning[W]: warning\n")

fun owners s = Owners.decode (parse ("(owners (format 1) " ^ s ^ ")"))
val own = Owners.merge (Policy.owners (policy "(own \".\" \"a\")"),
                        owners "(own \"src\" \"b\")(own \"src/.\" \"b\")")
val () = assert (Core.name (Owners.owner own pos "src/a") = "b")
val () = assert (Core.name (Owners.owner own pos "src2/a") = "a")
val () = invalid (fn () => Owners.merge (own,owners "(own \"src\" \"a\")"))
val () = invalid (fn () => policy "(own \"src\" \"c\")")
val () = invalid (fn () => Relative.resolve pos "a" "../../x")
val () = assert (Relative.resolve pos "a/b" "../x" = "a/x")

val tree = Inventory.filesystem "test/tree" []
val () = assert (Inventory.has tree "input.txt")
val () = assert (Inventory.sources tree = [("example.rs","fn main() {}\n")])
val () = invalid (fn () => Inventory.add tree "example.rs" (SOME ""))
val () = assert (null (Inventory.sources (Inventory.filesystem "test/tree" ["example.rs"])))

val () = case OS.Process.getEnv "GOOSE_FIXTURE" of
    NONE => ()
  | SOME root => assert (Inventory.sources (Git.snapshot root) =
      [("one.rs","committed\n"),("two.rs","staged\n")])

val () = Option.app (fn r =>
  assert (Inventory.has (Workspace.inventory r (owners "(repository \"sub\")")) "sub/lib.rs"))
  (OS.Process.getEnv "GOOSE_NESTED")
val () = Option.app (fn r => invalid (fn () => Workspace.inventory r Owners.empty))
  (OS.Process.getEnv "GOOSE_INTENT")
val () = invalid (fn () => Inventory.mount "." tree tree)

val cargoFiles = [("Cargo.toml","[workspace.dependencies]\nfoo = { path='foo' }"),
  ("app/Cargo.toml","[lib]\npath='src/lib.rs'\n[dependencies]\nfoo.workspace=true\n" ^
    "alias={package='bar',features=['a','b'], optional=true,path='../bar'}\n" ^
    "[target.'cfg(unix)'.dev-dependencies.demo]\npath='../demo'\n[build-dependencies]\nz='1'")]
val () = assert (map #2 (Cargo.scan cargoFiles) =
  ["foo/Cargo.toml","bar/Cargo.toml","demo/Cargo.toml"])
val () = invalid (fn () => Cargo.scan [("Cargo.toml","[dependencies]\nx.workspace=true")])
val () = invalid (fn () => Cargo.scan [("Cargo.toml","[dependencies]\nx={path=42}")])

fun rust s = Rust.scan ("src/main.rs",s)
val refs = rust ("/* /*nested*/ include!(x) */ // #[path = \"fake\"]\n" ^
  "r##\"include!(fake)\"## #[path =\n r#\"a.rs\"#] mod a;\n" ^
  "include_str!(\"x\"); include!(\"foo.rs\"); include_bytes!(\"data\");")
val () = assert (map #2 refs = ["source-import","data-import","source-import","data-import"])
val () = assert (#line (#1 (hd refs)) = 2)
val () = List.app (fn s => invalid (fn () => rust s))
  ["include!(input)", "mod m { #[path=\"x\"] mod n; }", "/*", "include_bytes!(env!(\"X\"))"]

val generated = "include_bytes!(concat!(env!(\"OUT_DIR\"),\"/out.bin\"))"
val pkg = Inventory.add Inventory.empty "app/Cargo.toml" (SOME "[package]\nname='app'")
val inputs = Inventory.add pkg "app/src/lib.rs" (SOME generated)
val outputs = owners "(generated \"app\" \"out.bin\" \"b\")"
val cfg = Owners.merge (outputs,owners "(own \"app\" \"a\")")
val entries = Collect.run cfg inputs
val () = assert (codes (Engine.check p entries) = ["E201"])
val () = assert (length (Policy.observations p (parse (Collect.render entries))) = 1)
val () = invalid (fn () => Collect.run (owners "(own \"app\" \"a\")") inputs)
val () = invalid (fn () => Owners.merge (outputs, owners "(generated \"app\" \"out.bin\" \"a\")"))
val () = invalid (fn () => Collect.run cfg (Inventory.add pkg "app/x.rs" (SOME "include!(\"absent\")")))

val () = assert (map #2 (Cargo.scan [
  ("Cargo.toml","[workspace.dependencies.demo]\npath='lib'"),
  ("consumer/Cargo.toml","[dependencies.demo]\nworkspace=true")]) = ["lib/Cargo.toml"])
val () = invalid (fn () => Cargo.scan [
  ("Cargo.toml","[workspace.dependencies.demo]\npath='a'\npath='b'")])

val graph = Graph.build ["a","b","c","d"] (map link [("a","b"),("b","a"),("a","c"),("c","b")])
val () = assert (Graph.outgoing graph "a" = ["b","c"])
val () = assert (Graph.incoming graph "b" = ["a","c"])
val () = assert (List.exists (fn xs => xs = ["a","b","c"]) (Graph.groups graph))
val () = assert (List.exists (fn xs => xs = ["d"]) (Graph.groups graph))
val () = assert (Policy.components p = ["a","b"])

val () = assert (Routes.shortest graph "a" "b" = SOME ["a","b"])
val () = assert (Routes.shortest graph "d" "a" = NONE)
val () = assert (Routes.impact graph "b" = [("a",1),("c",1)])
val () = assert (Routes.alternatives graph "a" "b" NONE =
  ([["a","b"],["a","c","b"]],false))
fun paths n =
  let val names = List.tabulate (n,fn i => "v" ^ Int.toString i)
      val g = Graph.build ("a"::"b"::names)
        (List.concat (map (fn v => map link [("a",v),(v,"b")]) names))
      val (routes,cut) = Routes.alternatives g "a" "b" (SOME 100)
  in assert (length routes = Int.min (n,100) andalso cut = (n > 100)) end
val () = List.app paths [99,100,101]

val summary = Analysis.build p (observe p (both ^ sample ^ wrong))
val () = assert (#raw summary = 4 andalso #unique summary = 3 andalso length (#edges summary) = 3)
val layered = Graph.build ["a","b","c","d","e"] (map link [("a","b"),("b","c"),("c","b"),("c","d")])
val ms = Analysis.metrics layered
fun metric v k = #2 (valOf (List.find (fn (name,_) => name = k) (valOf (Paths.find (ms,v)))))
val () = assert (metric "a" "depth" = (2,1) andalso metric "c" "depth" = (1,1))
val () = assert (metric "e" "instability" = (0,0))
val () = assert (metric "b" "transitive-dependencies" = (2,1))
val () = assert (Analysis.increased ((1,3),(1,2)) andalso not (Analysis.increased ((0,0),(1,1))))

val () = assert (Policy.settings p = Policy.settings (policy ("(metric depth error)" ^ ab)))
val () = assert (Policy.metric (policy "(metric fan-in info)") "fan-in" = "info")
val () = assert (Policy.settings (policy "(own \"x\" \"a\")") =
                 Policy.settings (policy "(own \"./x\" \"a\")"))
val () = assert (Policy.settings (policy "(own \"x\" \"b\")") <>
                 Policy.settings (policy "(own \"x\" \"a\")"))
val () = List.app (fn s => invalid (fn () => policy s))
  ["(metric depth warning)(metric depth error)","(metric unknown info)","(metric depth off)"]

val () = assert (String.isSubstring "color=red" (Export.graph "dot" summary))
val () = assert (String.isSubstring "flowchart LR" (Export.graph "mermaid" summary))
val () = assert (String.isSubstring "source-import x1 forbidden" (Export.graph "text" summary))
val () = assert (Export.graph "json" summary =
  Export.graph "json" (Analysis.build p (rev (observe p (both ^ sample ^ wrong)))))
val () = assert (Result.encode (Result.Text "a\"\\b") = "\"a\\\"\\\\b\"")

fun analyzed rules s =
  let val pol = policy rules in Analysis.build pol (observe pol s) end
val oldGraph = analyzed "" sample
val moved = analyzed "" "(edge \"a\" \"b\" cargo \"src/x\" 42 3)"
val () = assert (null (Diff.structural false oldGraph moved))
val () = assert (length (Diff.structural true oldGraph moved) = 4)
val () = assert (null (Diff.structural true summary summary))
val () = assert (List.exists (fn c => #category c = "forbidden" andalso #cause c = "policy")
                      (Diff.structural false oldGraph (analyzed ab sample)))
val () = assert (List.exists (fn c => #category c = "relationship")
                      (Diff.structural false oldGraph (analyzed "" wrong)))

fun fails a b = Regression.fails (Regression.compare false a b)
val () = assert (not (fails summary summary))
val () = assert (fails (analyzed ab sample) oldGraph)
val () = assert (not (fails oldGraph (analyzed ab sample)))
val () = assert (fails (analyzed (ab ^ ba ^ "(cycles warning)") both) (analyzed (ab ^ ba) both))
val () = assert (not (fails oldGraph moved))
val () = assert (Regression.fails (Regression.compare true oldGraph moved))
fun loss mode =
  let val rules = ab ^ ba ^ "(metric instability " ^ mode ^ ")(metric depth info)"
  in fails (analyzed rules both) (analyzed rules sample) end
val () = assert (loss "error" andalso not (loss "warning") andalso not (loss "info"))

val () = assert (Language.choose (SOME "rust,cargo") = ["cargo","rust"])
val () = invalid (fn () => Language.choose (SOME "rust,typo"))
val () = assert (Language.matches "linker" ".cargo/config.toml")
val () = assert (Language.matches "asm" "boot.S" andalso Language.matches "c" "boot.S")
val () = assert (null (Inventory.sources (Inventory.scan ["make"] "test/tree" [])))

fun resolution s = Resolution.decode (parse ("(resolution (format 1)" ^ s ^ ")"))
val cfg = resolution "(external \".\" \"python:http.*\" \"stdlib\")(bind \"src\" \"X\" \"a\")"
val () = assert (Resolution.external cfg "foo" "python" "http.server" = SOME "stdlib")
val () = assert (Resolution.external cfg "foo" "python" "httpx" = NONE)
val () = assert (Resolution.lookup cfg "bind" "src2/foo" "X" = NONE)
val () = invalid (fn () => resolution "(map \".\" \"key\" \"../foo\")")
val () = invalid (fn () => resolution "(bind \".\" \"k\" \"a\")(bind \".\" \"k\" \"b\")")

val profileDoc = parse "(resolution (format 1)(profile \"bios\" (bind \".\" \"BOOT\" \"bios\")))"
val () = invalid (fn () => Profile.select (SOME profileDoc) (SOME "missing"))
val () = assert (Resolution.lookup (Profile.select (SOME profileDoc) (SOME "bios"))
                  "bind" "Makefile" "BOOT" = SOME "bios")
fun conditional "if" = Profile.Enter NONE | conditional "else" = Profile.Otherwise
  | conditional "end" = Profile.Leave | conditional _ = Profile.Source
val () = assert (map #2 (Profile.filter conditional (Scan.lines ("test","if\na\nelse\nb\nend"))) = ["a","b"])
val env = {owners=own,files=tree,cfg=resolution "(external \".\" \"c:input.txt\" \"system\")"}
val () = case #dest (Reference.resolve env pos "c" "header" "input.txt" ["input.txt"]) of
  Reference.Local _ => () | _ => raise Fail "external shadowed local"

val snap = Collect.snapshot {owners=Owners.merge (outputs,owners "(own \"app\" \"a\")"),files=inputs,cfg=[]} ["rust"] "git-index" NONE Paths.empty
val replay = Snapshot.read p (parse (Snapshot.render snap))
val () = assert (#coverage replay = #coverage snap andalso #evidence snap = #evidence replay)
val () = assert (Snapshot.render replay = Snapshot.render snap)
val () = invalid (fn () => Snapshot.read p (parse "(observations (format 2))"))

val makeEnv = {owners=own,files=tree,cfg=[]}
fun makeRefs s = MakeScan.scan makeEnv ("Makefile",s)
val () = assert (length (makeRefs "name = input\ninclude $(name).txt\nx: input.txt") = 2)
val () = assert (length (makeRefs "f = $(1).txt\ninclude $(call f,input)") = 1)
val () = invalid (fn () => makeRefs "x=$(x)\ninclude $(x)")
val () = invalid (fn () => makeRefs "include $(shell touch marker)")

val cFiles = Inventory.add (Inventory.add tree "a/one.h" (SOME "")) "b/one.h" (SOME "")
val cEnv = {owners=own,files=cFiles,cfg=resolution "(search \".\" \"c\" \"b\")(search \".\" \"c\" \"a\")"}
val () = case Headers.scan cEnv ("x.c","/* #include \"no\" */\n# include <one.h>") of
  [{dest=Reference.Local "b/one.h",...}] => () | _ => raise Fail "include order"
val () = invalid (fn () => Headers.scan cEnv ("x.c","#include <unknown.h>"))
val () = assert (length (Headers.scan cEnv ("a/x.c","#include \"one.h\""))=1)

val database = Database.decode "/repo" (Relative.loc "commands") (JSON.ARRAY
  (map (fn arg => JSON.OBJECT [("file",JSON.STRING "x.c"),("directory",JSON.STRING "/repo"),
    ("command",JSON.STRING arg)]) ["cc -Ia","cc -I b","cc -I'a'"]))
val () = assert (length (Headers.collect cEnv (valOf (Paths.find (database,"x.c")))
  ("x.c","#include <one.h>"))=2)
val () = invalid (fn () => Database.tokenize (Relative.loc "commands") "cc $(touch marker)")

fun nixRefs s = NixScan.scan makeEnv ("default.nix",s)
val () = assert (length (nixRefs "let src = ./.; in builtins.readFile (src + \"/input.txt\")")=2)
val () = assert (null (nixRefs "# import ./bad\nx = ''echo ./bad'';"))
val () = invalid (fn () => nixRefs "import ./missing")
val () = assert (length (Native.scan "asm" makeEnv ("x.S",".incbin \"input.txt\", 4"))=1)
val () = assert (length (Native.scan "linker" makeEnv ("x.ld","GROUP(input.txt input.txt)"))=2)
val () = invalid (fn () => Native.scan "linker" makeEnv ("build.rs","println!(\"cargo:rerun-if-changed={}\")"))

fun shellRefs s = ShellScan.scan makeEnv ("x.sh",s)
val () = assert (length (shellRefs "src=.\nsource \"$src/input.txt\"\ncat input.txt")=2)
val () = assert (length (shellRefs ". \"$(dirname \"$0\")/input.txt\"")=1)
val () = invalid (fn () => shellRefs "source $unknown/path")

val pyEnv = {owners=own,files=Inventory.add tree "pkg/m.py" (SOME ""),cfg=[]}
fun pyRefs s = PythonScan.scan pyEnv ("pkg/main.py",s)
val () = assert (length (pyRefs "from . import m\nimport m\nimportlib.import_module('m')")=3)
val () = assert (length (pyRefs "'''ignore\nimport bad\n'''\nopen('input.txt')")=1)
val () = invalid (fn () => pyRefs "import unknown")
val () = assert (null (shellRefs "cat > out <<'END'\nsource missing\nEND"))
val () = assert (length (MakeScan.scan pyEnv ("Makefile","DIR := pkg\n\tpython3 $(DIR)/m.py"))=1)
val () = assert (null (makeRefs "target: export FLAG := $(ARG)"))
val () = assert (length (PythonScan.scan
  {owners=own,files=tree,cfg=resolution "(input \".\" \"python:root\" \"input.txt\")"}
  ("a.py","(Path('root') / item).read_text()"))=1)
val () = assert (length (makeRefs "key=x\nfile_x=input.txt\ninclude $(file_$(key))")=1)
val () = invalid (fn () => pyRefs "open('/etc/passwd')")
val () = assert (length (MakeScan.scan pyEnv ("Makefile","\tPOST=\"pkg/m.py --run\" cmd"))=1)
val () = assert (length (nixRefs "''echo ''${HOME}'';\nimport ./input.txt")=1)
val () = invalid (fn () => nixRefs "/*")
val () = assert (map (#line o #site) (MakeScan.scan pyEnv
  ("Makefile","\tpython3 pkg/m.py && \\\n\tpython3 pkg/m.py")) = [1,2])
val () = assert (length (Headers.traverse makeEnv database [])=0)
val nestedC = Inventory.add cFiles "common.h" (SOME "#include <one.h>")
val () = assert (length (Headers.traverse {owners=own,files=nestedC,cfg=[]} database
  [("common.h","#include <one.h>"),("x.c","#include \"common.h\"")])=4)

val branching = "ifdef BIOS\nH=a/one.h\nelse\nH=b/one.h\nendif\ninclude $(H)"
fun makeChoices cfg s = Scan.sorted (map (fn {dest=Reference.Local f,...} => f
  | _ => raise Fail "unexpected destination")
  (MakeScan.scan {files=cFiles,owners=own,cfg=cfg} ("Makefile",s)))
val () = assert (makeChoices [] branching = ["a/one.h","b/one.h"])
val () = assert (makeChoices (resolution "(bind \".\" \"BIOS\" \"1\")") branching = ["a/one.h"])
val () = assert (makeChoices [] "H=a/one.h\nifdef NEW\nH=b/one.h\nendif\ninclude $(H)"
                 = ["a/one.h","b/one.h"])
val () = assert (length (makeChoices [] (branching ^ "\ninclude input.txt"))=3)
val () = invalid (fn () => pyRefs "open(path)")
val () = invalid (fn () => pyRefs "Path(name).read_text()")
val () = assert (null (pyRefs "open(path, 'w')\nprint(\"open(path)\")"))
val () = assert (length (pyRefs "open('input.txt'); open('input.txt')")=2)
val readKey = "python:" ^ Reads.key "open(path)" 0
fun rules tag v = "(" ^ tag ^ " \"x.py\" \"" ^ readKey ^ "\" \"" ^ v ^ "\")"
fun classified r s = PythonScan.scan {owners=own,files=tree,cfg=resolution r} ("x.py",s)
val dynamicRule = rules "runtime" "temporary"
val () = assert (length (classified dynamicRule "open(path)")=1)
val () = invalid (fn () => classified dynamicRule "open(other)")
val () = invalid (fn () => classified (dynamicRule ^ rules "input" "input.txt") "open(path)")
val () = assert (length (classified (rules "input" "input.txt") "open(path)")=1)
val chain = "ifdef A\nH=a/one.h\nelse ifdef B\nH=b/one.h\nelse\nH=input.txt\nendif\ninclude $(H)"
val () = assert (length (makeChoices [] chain)=3)
val () = assert (makeChoices (resolution "(bind \".\" \"A\" \"yes\")") chain = ["a/one.h"])
val longQuote = CharVector.tabulate (100000,fn _ => #"a") ^ "\"\\last"
val () = case parse (Report.quote longQuote) of (_,Sexp.Quoted x) => assert (x=longQuote)
         | _ => raise Fail "long quoted value"
val () = List.app (fn frame => invalid (fn () => Snapshot.read p (parse (Snapshot.render
  {coverage= #coverage snap,edges=[],evidence=[frame]})))) ["", "999999999999999999:x","1:abc","3:ab"]
val () = List.app (fn text => assert (case parse (Report.quote text) of
  (_,Sexp.Quoted s) => text=s | _ => false)) ["simple","a\"b","a\\b",""]
val () = invalid (fn () => shellRefs "cat $input")
val shellKey = "shell:" ^ Reads.key "cat $input" 4
val shellConfig = resolution ("(runtime \"x.sh\" \"" ^ shellKey ^ "\" \"log\")")
val () = case ShellScan.scan {owners=own,files=tree,cfg=shellConfig} ("x.sh","cat $input") of
  [{dest=Reference.Runtime _,...}] => () | _ => raise Fail "expected a runtime read"
val () = invalid (fn () => ShellScan.scan {owners=own,files=tree,cfg=shellConfig}
  ("y.sh","cat $input"))
val () = invalid (fn () => makeRefs ("include $(subst x," ^
  CharVector.tabulate (500,fn _ => #"a") ^ "," ^ CharVector.tabulate (500,fn _ => #"x") ^ ")"))
val () = invalid (fn () => makeRefs (String.concat (List.tabulate (9,fn i =>
  "ifdef X" ^ Int.toString i ^ "\nV" ^ Int.toString i ^ "=yes\nendif\n"))))
