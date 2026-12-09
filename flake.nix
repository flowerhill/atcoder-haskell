{
  description = "AtCoder Haskell environment (GHC 9.8.4 + cabal)";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-25.05";
  };

  outputs = { self, nixpkgs }:
    let
      systems = [ "aarch64-darwin" "x86_64-darwin" "aarch64-linux" "x86_64-linux" ];
      forAllSystems = f: nixpkgs.lib.genAttrs systems (system:
        f nixpkgs.legacyPackages.${system});
    in
    {
      devShells = forAllSystems (pkgs:
        let
          # Makefile の `oj test` 用。
          # packages に python パッケージとして入れると setup hook が依存クロージャを
          # PYTHONPATH に export し、シェル内で起動する他の python ツール
          # （acc 経由の uv 版 oj など）を壊すため、自己完結の env にして PATH にだけ載せる。
          # lxml は AtCoder の HTML パースに必須（無いと oj download が Sample not found になる）。
          ojEnv = pkgs.python3.withPackages (ps: [
            ps.online-judge-tools
            ps.lxml
          ]);
        in
        {
          default = pkgs.mkShell {
            packages = [
              # cabal.project.local の with-compiler: ghc-9.8.4 に合わせる
              pkgs.haskell.compiler.ghc984
              pkgs.cabal-install
              pkgs.haskell.packages.ghc984.haskell-language-server
              # doctest は GHC API を静的リンクするため、boot package の unit-id が一致する
              # 「同じ GHC インストール」でビルドされたものでないと -package-id を解決できない。
              # ~/.cabal/bin/doctest は ghcup の GHC 製なので devshell 内では使えず、
              # ここで入れて PATH を先にすることで devshell 内外どちらでも make doctest が通る。
              pkgs.haskell.packages.ghc984.doctest
              # lean/ の証明用。nixpkgs の lean4 はバージョンが古いので elan を入れ、
              # lean/lean-toolchain で固定したバージョンを elan に取らせる。
              pkgs.elan
            ];
            shellHook = ''
              export PATH=${ojEnv}/bin:$PATH
            '';
          };
        });
    };
}
