{
  description = "sediment built with Nix, for its tests and documentation";

  # The binary cache of the project (haskoin-store's docs/nix.md, "The binary
  # cache for development"). Nix reads it only from the flake itself.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
    # a cache that cannot be reached means a build, not a failure
    fallback = true;
  };

  inputs = {
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
    # TEMPORARY: bytewise, from its branch first-release until it is on
    # Hackage; stack.yaml names the same commit.
    bytewise = {
      url = "github:jprupp/bytewise/fe45fa16a74f89222ec010f3986bed4ff486966f";
      flake = false;
    };
  };

  outputs = { self, nixpkgs, tools, bytewise }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "sediment";
    root = ./.;
    library = [ ./src ./cbits ];
    tests = [ ./test ];
    perSystem = pkgs: {
      overlay = final: prev: {
        bytewise = final.callCabal2nix "bytewise" bytewise { };
      };
      cabalTools = hs: [ hs.hspec-discover ];
    };
  };
}
