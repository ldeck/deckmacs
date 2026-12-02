{
  description = "deckmacs: Modular Emacs distribution and multi-agent workspace";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-25.11";
  };

  outputs = { self, nixpkgs, ... }:
    let
      lib = nixpkgs.lib;

      loadAll = dir:
        lib.filter (file: lib.hasSuffix ".nix" (toString file))
          (lib.filesystem.listFilesRecursive dir);

      homeModule = { ... }: {
        imports = loadAll ./modules/home;
      };

      darwinModule = ./modules/darwin/daemon.nix;
    in
    {
      homeModules.default = homeModule;
      homeManagerModules.default = homeModule;

      darwinModules.default = darwinModule;
      darwinModules.daemon = darwinModule;

      lib = {
        mkTestedPackage = import ./lib/mkTestedPackage.nix;
      };
    };
}
