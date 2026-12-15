{ lib, srcDir }:
let
  listDirs = path:
    let entries = builtins.readDir path;
     in builtins.filter (n: entries.${n} == "directory") (builtins.attrNames entries);

  listSubdirsRec = dir:
    let dirPath = srcDir + "/${dir}";
        subdirs = listDirs dirPath;
     in [ dir ] ++ builtins.concatMap listSubdirsRec subdirs;

  dirs = [ "." ] ++ builtins.concatMap listSubdirsRec (listDirs srcDir);

  cFilesIn = dir:
    let dirPath = if dir == "." then srcDir else srcDir + "/${dir}";
        entries = builtins.readDir dirPath;
        rel = name: "${dir}/${name}";
     in map rel (builtins.filter (n: entries.${n} == "regular" && lib.hasSuffix ".c" n) (builtins.attrNames entries));

  cFiles = builtins.concatMap cFilesIn dirs;
in {
  srcfiles = builtins.concatStringsSep " " cFiles;
  libflags = builtins.concatStringsSep " " (map (d: "-I${d}") dirs);
}
