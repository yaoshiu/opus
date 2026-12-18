{
  mkDerivation,
  base,
  bytestring,
  containers,
  directory,
  file-embed,
  haskeline,
  lib,
  libffi,
  megaparsec,
  mtl,
  process,
  template-haskell,
  text,
  unix,
}:
let
  version = "0.1.0.0";
  core = mkDerivation {
    pname = "opus-core";
    inherit version;
    src = ./.;
    postUnpack = "sourceRoot+=/core; echo source root reset to $sourceRoot";
    isLibrary = true;
    libraryHaskellDepends = [
      base
      containers
      directory
      file-embed
      megaparsec
      mtl
      template-haskell
      text
    ];
    license = lib.licenses.bsd3;
  };
in
mkDerivation {
  pname = "opus-cli";
  inherit version;
  src = ./.;
  postUnpack = "sourceRoot+=/cli; echo source root reset to $sourceRoot";
  isLibrary = false;
  isExecutable = true;
  executableHaskellDepends = [
    base
    bytestring
    containers
    directory
    haskeline
    mtl
    process
    text
    unix
    core
  ];
  executableSystemDepends = [
    libffi
  ];
  license = lib.licenses.bsd3;
  mainProgram = "opus";
  homepage = "https://github.com/yaoshiu/opus";
  description = "Opus language Stage 0 interpreter & LLVM JIT";
  maintainers = [
    {
      name = "Fay Ash";
      github = "yaoshiu";
      githubId = 56054933;
    }
  ];
}
