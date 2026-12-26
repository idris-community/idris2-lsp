{ nixpkgs ? import <nixpkgs> {}
, buildIdris
, idris2
, idris2Api
, lspLib
, idris2Support
}:
let
  inherit (nixpkgs) lib;
  supportLibrariesPath = lib.makeLibraryPath [idris2Support];
  supportSharePath = lib.makeSearchPath "share" [idris2Support];

  globalLibraries = let
    idrName = "idris2-${idris2.version}";
  in [
    "\\$HOME/.nix-profile/lib/${idrName}"
    "/run/current-system/sw/lib/${idrName}"
    "${idris2}/${idrName}"
  ];
  globalLibrariesPath = builtins.concatStringsSep ":" globalLibraries;

  lspPkg = buildIdris {
    ipkgName = "idris2-lsp";
    inherit (idris2) version;
    src = ./.;
    idrisLibraries = [idris2Api lspLib];
    buildInputs = [nixpkgs.makeWrapper];
    postInstall = ''
      wrapProgram $out/bin/idris2-lsp \
        --run 'export IDRIS2_PREFIX=''${IDRIS2_PREFIX-"$HOME/.idris2"}' \
        --suffix IDRIS2_LIBS ':' "${supportLibrariesPath}" \
        --suffix IDRIS2_DATA ':' "${supportSharePath}" \
        --suffix IDRIS2_PACKAGE_PATH ':' "${globalLibrariesPath}"
    '';
  };
in
lspPkg.executable
