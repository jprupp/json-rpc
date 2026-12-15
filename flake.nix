{
  description = "json-rpc built with Nix, for its tests";

  # The binary cache of the project, named in every flake of jprupp's
  # Haskell packages. Nix takes these settings only from a user that the
  # machine trusts and who accepts them, or from nix.conf.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
  };

  outputs = { self, nixpkgs }:
    let
      inherit (nixpkgs) lib;
      # x86_64-linux is the one built and tested; aarch64-linux evaluates
      systems = [ "x86_64-linux" "aarch64-linux" ];
      perSystem = lib.genAttrs systems (system:
        let
          pkgs = nixpkgs.legacyPackages.${system};
          # Only what the build and the tests read, so that a change of
          # the README builds nothing.
          source = lib.fileset.toSource {
            root = ./.;
            fileset = lib.fileset.unions [
              ./json-rpc.cabal
              ./LICENSE
              ./README.md
              ./CHANGELOG.md
              ./src
              ./test
              ./examples
            ];
          };
          # Nix runs the tests in the build (doCheck, the default of nixpkgs)
          hs = pkgs.haskellPackages.extend (final: prev: {
            json-rpc = final.callCabal2nix "json-rpc" source { };
          });
        in {
          packages = {
            json-rpc = hs.json-rpc;
            default = hs.json-rpc;
          };
          # `nix flake check` builds the package, so it runs the tests
          checks.default = hs.json-rpc;
          devShells.default = hs.shellFor {
            packages = p: [ p.json-rpc ];
            nativeBuildInputs = [ pkgs.cabal-install pkgs.hpack pkgs.pkg-config ];
            # C libraries that Stack's own builds (Hackage zlib) link
            buildInputs = [ pkgs.zlib ];
          };
        });
    in {
      packages = lib.mapAttrs (_: s: s.packages) perSystem;
      checks = lib.mapAttrs (_: s: s.checks) perSystem;
      devShells = lib.mapAttrs (_: s: s.devShells) perSystem;
    };
}
