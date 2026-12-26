let
  pinned = inpt:
    let
      lock = builtins.fromJSON (builtins.readFile ./flake.lock);
      pinned = lock.nodes.${inpt}.locked;
      url = pinned.url or "https://api.github.com/repos/${pinned.owner}/${pinned.repo}/tarball/${pinned.rev}";
    in
      fetchTarball {
        inherit url;
        sha256 = pinned.narHash;
      };
in
{ nixpkgs ? import (pinned "nixpkgs") {}
, idris2 ? (import (pinned "idris")).default
, idris2Support ? nixpkgs.callPackage "${pinned "idris"}/nix/support.nix" { idris2Version = idris2.version; }
, buildIdris ? nixpkgs.callPackage "${pinned "idris"}/nix/buildIdris.nix" { idris2Version = idris2.version; inherit idris2; support = idris2Support; }
, idris2Api ? import "${pinned "idris"}/nix/idris2Api.nix" { idris2Version = idris2.version; inherit buildIdris; }
, lspLib ? import (pinned "lspLib_2")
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
