# Update procedures

# sources.json

Run commands in project base (outside of `nix/`) directory.

```bash
# update niv
nix-shell -p niv --run "niv init"

# update packages
nix-shell -p niv --run "niv update nixpkgs"
nix-shell -p niv --run "niv update nixpkgs -b release-..."
```

## aspecs

```bash
# nix-env -i nix-prefetch-scripts
nix-prefetch-git https://github.com/zoranbosnjak/asterix-specs.git > nix/aspecs.json
# or
rev=... # complete hash is required
nix-prefetch-git --rev ${rev} https://github.com/zoranbosnjak/asterix-specs.git \
    > nix/aspecs.json
```

## haskell packages to nix

`cabal2nix` can be used instead of `nix-prefetch-git`, to get a `.nix`
file directly. For example.

```bash
rev=... # complete hash is required
cabal2nix --revision ${rev} https://github.com/user/proj.git > nix/proj.nix
```

## entangled

Unfortunately the `entangled` tool is not yet part of `nix` (see:
<https://github.com/entangled/entangled.py/issues/64>).
Manually created `./entangled.nix` is a workaround.

