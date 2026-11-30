# deckmacs

Modular Emacs distribution and multi-agent workspace for [decknix](https://github.com/ldeck/decknix) and Home Manager.

## Usage with `decknix`

Add `deckmacs` to your `~/.config/decknix/flake.nix`:

```nix
{
  inputs = {
    decknix.url = "github:ldeck/decknix";
    deckmacs = {
      url = "github:ldeck/deckmacs";
      inputs.nixpkgs.follows = "decknix/nixpkgs";
    };
  };

  outputs = inputs@{ decknix, ... }:
    decknix.lib.mkSystem {
      inherit inputs;
      settings = import ./settings.nix;
    };
}
```

`decknix.lib.mkSystem` detects `inputs.deckmacs` automatically, sets `decknix.editors.emacs.flavour = "deckmacs"`, and imports `deckmacs.darwinModules.default` and `deckmacs.homeModules.default`.

## Standalone Usage (Home Manager + nix-darwin)

- **Home Manager module:** `deckmacs.homeManagerModules.default` (or `deckmacs.homeModules.default`)
- **nix-darwin daemon module:** `deckmacs.darwinModules.daemon` (or `deckmacs.darwinModules.default`)

## License

MIT
