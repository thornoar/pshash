let lib = (import <nixpkgs> {}).lib;
    readFile = file: (lib.lists.partition
        (x: 0 < lib.strings.stringLength x) 
        (lib.strings.splitString "\n" (builtins.readFile file))).right;
in
    let srcContents = builtins.readDir ./src;
        subdirs = builtins.filter (name: srcContents.${name} == "directory") (builtins.attrNames srcContents);
     in "-I." + builtins.concatStringsSep "" (map (name: " -I${name}") subdirs)
