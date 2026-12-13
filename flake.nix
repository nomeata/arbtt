{
  inputs.nixpkgs.url = github:NixOS/nixpkgs/release-26.11;
  description = "Haskell development environment";
  outputs = { self, nixpkgs }: {
    devShell.x86_64-linux =
     with nixpkgs.legacyPackages.x86_64-linux;
     mkShell rec {
       name = "env";
       packages = [ ghc cabal-install ghcid haskell-ci pkg-config ];
       buildInputs = [ libx11 libxext libxinerama libxrandr libxscrnsaver ];
       shellHook = ''
         export NIX_GHC=${ghc}/bin/ghc
         export NIX_GHC_LIBDIR=${ghc}/lib/ghc-${ghc.version}
       '';
     };
  };
}
