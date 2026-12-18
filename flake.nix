{
  description = "json-rpc built with Nix, for its tests";

  # The binary cache of the project (haskoin-store's docs/nix.md, "The binary
  # cache for development"). Nix reads it only from the flake itself.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
  };

  outputs = { self, nixpkgs, tools }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "json-rpc";
    root = ./.;
    library = [ ./README.md ./CHANGELOG.md ./src ./examples ];
    tests = [ ./test ];
    perSystem = pkgs: {
      # pkg-config and zlib: the C library that Stack's own builds (Hackage zlib) link
      shellTools = [ pkgs.pkg-config ];
      # C libraries that Stack's own builds (Hackage zlib) link
      shellLibraries = [ pkgs.zlib ];
    };
  };
}
