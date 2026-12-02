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

      homeOptionAliases = [
        "enable"
        "package"
        "completion"
        "editing"
        "ui"
        "undo"
        "project"
        "development"
        "magit"
        "treemacs"
        "languages"
        "welcome"
        "lsp"
        "org"
        "http"
        "recording"
        "agentShell"
        "deckmacs"
      ];

      homeModule = { lib, ... }: {
        imports = (loadAll ./modules/home)
          ++ map (sub:
            lib.mkAliasOptionModule
              [ "programs" "deckmacs" sub ]
              [ "programs" "emacs" "decknix" sub ]
          ) homeOptionAliases;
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
        contract = builtins.fromJSON (builtins.readFile ./contract/decknix-contract.json);
      };
    };
}
