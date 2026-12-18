{
  description = "Opus - Kernel-based Lisp with self-hosted AOT compiler (opusc) and Haskell Stage 0";

  inputs = {
    flake-parts.url = "github:hercules-ci/flake-parts";
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    ghc-wasm-meta = {
      url = "gitlab:ghc/ghc-wasm-meta?host=gitlab.haskell.org";
      inputs = {
        nixpkgs.follows = "nixpkgs";
      };
    };
  };

  outputs =
    inputs@{ flake-parts, ... }:
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [ ];
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
        "x86_64-darwin"
      ];
      perSystem =
        {
          config,
          self',
          inputs',
          pkgs,
          system,
          ...
        }:
        let
          opus-stage0 = pkgs.haskellPackages.callPackage ./. { };

          rtLibs = [
            pkgs.boehmgc
            pkgs.gmp
            pkgs.libffi
            pkgs.libuv
          ];

          rtCflags = pkgs.lib.concatMapStringsSep " " (p: "-I${pkgs.lib.getDev p}/include") rtLibs;
          rtLdflags =
            (pkgs.lib.concatMapStringsSep " " (p: "-L${pkgs.lib.getLib p}/lib") rtLibs)
            + " -Wl,-rpath,${pkgs.lib.makeLibraryPath rtLibs}";

          opusc = pkgs.stdenv.mkDerivation {
            pname = "opusc";
            version = "0.1.0.0";
            src = ./.;

            nativeBuildInputs = [
              opus-stage0
              pkgs.clang
              pkgs.makeWrapper
              pkgs.pkg-config
            ];

            buildInputs = rtLibs;

            buildPhase = ''
              runHook preBuild
              echo "==> [1/3] Precompiling Opus C11 runtime (opus_rt.c -> opus_rt.o)..."
              clang -O2 -pthread -DOPUS_USE_GC -Ibootstrap -c bootstrap/opus_rt.c -o opus_rt.o
              echo "==> [2/3] Bootstrapping Stage 1 opusc via Haskell Stage 0..."
              OPUS_RT_OBJ="$PWD/opus_rt.o" OPUS_CACHE_DIR="$TMPDIR/opus-s1-cache" opus bootstrap/opusc.op build bootstrap/opusc.op -o stage1
              echo "==> [3/3] Self-compiling Stage 2 native opusc..."
              OPUS_RT_OBJ="$PWD/opus_rt.o" OPUS_CACHE_DIR="$TMPDIR/opus-s2-cache" ./stage1 build bootstrap/opusc.op -o opusc
              echo "==> Done! Native opusc is ready."
              runHook postBuild
            '';

            installPhase = ''
              runHook preInstall
              mkdir -p $out/bin $out/share/opus/rt/rt $out/share/opus/std
              cp bootstrap/opus_rt.c bootstrap/opus_rt.h bootstrap/opus_rt_api.h opus_rt.o $out/share/opus/rt/
              cp bootstrap/rt/*.h $out/share/opus/rt/rt/
              cp -r std/* $out/share/opus/std/
              cp opusc $out/bin/.opusc-unwrapped
              UV_LIB="-luv"
              if [ -f "${pkgs.lib.getLib pkgs.libuv}/lib/libuv.a" ]; then
                UV_LIB="${pkgs.lib.getLib pkgs.libuv}/lib/libuv.a"
              fi
              makeWrapper $out/bin/.opusc-unwrapped $out/bin/opusc \
                --prefix PATH : ${pkgs.lib.makeBinPath [ pkgs.clang ]} \
                --set-default OPUS_RT_DIR "$out/share/opus/rt" \
                --set-default OPUS_RT_OBJ "$out/share/opus/rt/opus_rt.o" \
                --set-default OPUS_STD_DIR "$out/share/opus/std" \
                --set-default OPUS_READLINE_LIB "${pkgs.lib.getLib pkgs.libedit}/lib/libedit${pkgs.stdenv.hostPlatform.extensions.sharedLibrary}" \
                --set-default OPUS_CC "${pkgs.clang}/bin/clang" \
                --set-default OPUS_CFLAGS "${rtCflags}" \
                --set-default OPUS_LDFLAGS "${rtLdflags}" \
                --set-default OPUS_UV_LIB "$UV_LIB"
              runHook postInstall
            '';

            meta = {
              description = "Self-hosted native AOT compiler & toolchain for Opus";
              homepage = "https://github.com/yaoshiu/opus";
              license = pkgs.lib.licenses.bsd3;
              mainProgram = "opusc";
            };
          };

          opus-all = pkgs.symlinkJoin {
            name = "opus-0.1.0.0";
            paths = [
              opusc
              opus-stage0
            ];
            meta = {
              description = "Opus toolchain (self-hosted opusc + Stage 0 opus)";
              mainProgram = "opusc";
            };
          };
        in
        {
          packages = {
            default = opus-all;
            inherit opusc opus-stage0;
          };

          devShells.default = pkgs.mkShell {
            packages = with pkgs; [
              (haskellPackages.ghcWithPackages.override { } (
                ps: with ps; [
                  cabal-install
                  hoogle
                  haskell-language-server
                  cabal2nix
                  ghc-experimental
                ]
              ))
              clang
              boehmgc
              gmp
              libffi
              libuv
              pkg-config
              git
              inputs'.ghc-wasm-meta.packages.default
              deno
              screen
              superhtml
              tailwindcss-language-server
              python3
              svelte-language-server
              typescript
            ];
          };
        };
      flake = { };
    };
}
