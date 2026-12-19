structure Language = struct
  val all = ["asm","c","cargo","linker","make","nix","python","rust","shell"]
  fun member xs x = List.exists (fn s:string => x=s) xs
  fun choose NONE = all
    | choose (SOME s) =
        let val names = String.fields (fn c => c = #",") s
        in if List.all (member all) names then List.filter (member names) all
           else Core.reject "E160" (Relative.loc "--collectors") "unknown collector" end
  fun matches name path =
    let val file = OS.Path.file path
        fun ext xs = List.exists (fn suffix => String.isSuffix suffix file) xs
    in case name of
        "cargo" => file = "Cargo.toml"
      | "rust" => ext [".rs"]
      | "c" => ext [".c",".h",".cc",".cpp",".cxx",".hpp",".hh",".hxx",".C",".S"]
      | "make" => member ["Makefile","makefile","GNUmakefile"] file orelse ext [".mk",".mak"]
      | "nix" => ext [".nix"]
      | "shell" => ext [".sh",".bash"]
      | "python" => ext [".py"]
      | "asm" => ext [".S",".s",".asm",".inc"]
      | "linker" => ext [".ld",".lds"] orelse file = "build.rs" orelse
                    path = ".cargo/config.toml" orelse String.isSuffix "/.cargo/config.toml" path
      | _ => false
    end
  fun relevant names file = List.exists (fn name => matches name file) names
end
