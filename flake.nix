{
  description = "rfc1751 built with Nix, for its tests";

  # The binary cache of the project, named in every flake of jprupp's
  # Haskell packages. Nix takes these settings only from a user that the
  # machine trusts and who accepts them, or from nix.conf.
  nixConfig = {
    extra-substituters = [ "https://packages.haskoin.com/nix" ];
    extra-trusted-public-keys = [ "packages.haskoin.com-1:CAHD+6SfMfX9ecXXerqQDPUqBn/xLzjcTqecq9eI/eg=" ];
  };

  inputs = {
    # lib.haskellFlake, which makes the outputs
    tools.url = "github:jprupp/tools";
    # the nixpkgs of haskoin-store's flake, so that both share their builds
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.11";
  };

  outputs = { self, nixpkgs, tools }: tools.lib.haskellFlake {
    inherit nixpkgs;
    name = "rfc1751";
    root = ./.;
    library = [ ./src ];
    tests = [ ./tests ];
  };
}
