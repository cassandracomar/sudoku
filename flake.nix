{
  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/haskell-updates";
    flake-parts.url = "github:hercules-ci/flake-parts";
    haskell-flake.url = "github:srid/haskell-flake";
    haskell-language-server.url = "github:haskell/haskell-language-server";
    # llvm-hs.url = "github:cassandracomar/llvm-hs/llvm-16";
  };

  outputs = inputs:
    inputs.flake-parts.lib.mkFlake {inherit inputs;} {
      systems = inputs.nixpkgs.lib.systems.flakeExposed;
      imports = [
        inputs.haskell-flake.flakeModule
      ];
      perSystem = {
        self',
        system,
        config,
        pkgs,
        ...
      }: let
        ghc = pkgs.haskell.compiler.ghc9142;
        # the programs ghc runs for `-fllvm`, from the llvm version this ghc supports. it only looks for them on the PATH,
        # so there's no need to rebuild ghc. these are linked individually because adding the clang package to a shell
        # would also make it the default C compiler.
        ghcLlvmTools = pkgs.linkFarm "ghc-llvm-tools" {
          "bin/llc" = pkgs.lib.getExe' ghc.llvmPackages.llvm "llc";
          "bin/opt" = pkgs.lib.getExe' ghc.llvmPackages.llvm "opt";
          "bin/clang" = pkgs.lib.getExe' ghc.llvmPackages.clang "clang";
        };
      in {
        _module.args.pkgs = import inputs.nixpkgs {
          inherit system;
          config = {
            problems.handlers = {
              retrie.broken = "warn"; # or "ignore"
            };
          };
          # overlays = [
          #   (final: prev: {
          #     gitMinimal = prev.gitMinimal.overrideAttrs {doInstallCheck = false;};
          #     git = prev.git.overrideAttrs {doInstallCheck = false;};
          #     mypy = prev.mypy.overrideAttrs {doCheck = false;};
          #   })
          # ];
        };
        haskellProjects.ghc914 = {
          defaults.packages = {}; # Disable scanning for local package
          devShell.enable = false; # Disable devShells
          autoWire = []; # Don't wire any flake outputs

          basePackages = pkgs.haskell.packages.ghc9142;

          packages = let
            hls-src = "${inputs.haskell-language-server}";
            singletons-src = pkgs.fetchFromGitHub {
              owner = "goldfirere";
              repo = "singletons";
              rev = "1572fce1260c8105e01eb73d0ebfebfde57a1c37";
              hash = "sha256-Rz7harX9lhhCGmBpZttYuMqJWKuN+Lif9dz5MyPwLTA=";
            };
            lsp = pkgs.fetchFromGitHub {
              owner = "haskell";
              repo = "lsp";
              rev = "c9a2cad9eaa9fe2c5804e56c24b6d2804dd9fb76";
              hash = "sha256-A+bQtWbLmBmjMOwy2lCq3gIfd+TY9XqwL0yALMkfSvM=";
            };
          in {
            singletons.source = "${singletons-src}/singletons";
            singletons-th.source = "${singletons-src}/singletons-th";
            singletons-base.source = "${singletons-src}/singletons-base";
            singletons-base-code-generator.source = "${singletons-src}/singletons-base-code-generator";
            th-desugar.source = "1.19";
            # data-default.source = pkgs.fetchgit {
            #   url = "https://codeberg.org/mauke/data-default.git";
            #   rev = "001b203d5e84cd7748d7a8a306e2dba0701d29b2";
            #   hash = "sha256-kA7gBYjUdA4418rY9RaQK0Ny/+YwYSTadDbdXGH+1Iw=";
            # };
            # cabal-fmt.source = pkgs.fetchFromGitHub {
            #   owner = "phadej";
            #   repo = "cabal-fmt";
            #   rev = "ecdbe8925ceeaf3a4c1c123f20d198e3376e3b6a";
            #   hash = "sha256-0S777PiZabqmXmYkTbDXZJ+Z1/SLV2fRHyvviwmqxbk=";
            # };
            haskell-language-server.source = hls-src;
            ghcide.source = "${hls-src}/ghcide";
            hls-test-utils.source = "${hls-src}/hls-test-utils";
            hls-graph.source = "${hls-src}/hls-graph";
            hls-plugin-api.source = "${hls-src}/hls-plugin-api";
            ghc-exactprint.source = pkgs.fetchFromGitHub {
              owner = "alanz";
              repo = "ghc-exactprint";
              tag = "v1.14.4";
              hash = "sha256-7YH1nzI2ngKS4A/GAzMy04p3jUqyNvU6shBwoPfEdcI=";
            };
            algebraic-graphs.source = "0.8";
            cabal-gild.source = "1.8.4.1";
            hiedb.source = "0.8.0.0";
            lsp.source = "${lsp}/lsp";
            lsp-types.source = "${lsp}/lsp-types";
            lsp-test.source = "${lsp}/lsp-test";
            hlint.source = pkgs.fetchFromGitHub {
              owner = "peti";
              repo = "hlint";
              rev = "c9499d60035d1a6d8c3ecb516cea5afc01335a48";
              hash = "sha256-a8YGCCYVTbhpHZXI62T8x2CcYhOy1rBo1REvQlFBOxg=";
            };
            tilia.source = pkgs.fetchFromGitHub {
              owner = "mrkkrp";
              repo = "tilia";
              rev = "v0.3.2.0";
              hash = "sha256-fSN1EUmRirV6KXHJ2z107mcu6Ta+FoQQ/4UpV2yIj4I=";
            };
            lynceus.source = pkgs.fetchFromGitHub {
              owner = "mrkkrp";
              repo = "lynceus";
              rev = "v0.0.1.0";
              hash = "sha256-EQCZj9tKDJBG+qH7+seJtYUw42ahndBWvYbequYvdBA=";
            };
          };

          settings = {
            # singletons-base-code-generator.broken = false;
            # cabal-fmt.jailbreak = true;
            cabal-install-parsers.jailbreak = true;
            cabal-install-solver.jailbreak = true;
            statistics.jailbreak = true;
            lsp-types.jailbreak = true;
            lsp-test.jailbreak = true;
            ormolu.jailbreak = true;
            retrie.jailbreak = true;
            data-clist.jailbreak = true;
            hw-prim.jailbreak = true;
            ghc-trace-events.jailbreak = true;
            regex-base.jailbreak = true;
            parallel.jailbreak = true;
            some.jailbreak = true;
            tagged.jailbreak = true;
            indexed-traversable.jailbreak = true;
            sop-core.jailbreak = true;
            hie-compat.jailbreak = true;
            assoc.jailbreak = true;
            generically.jailbreak = true;
            inspection-testing.jailbreak = true;
            regex-pcre-builtin.jailbreak = true;
            boring.jailbreak = true;
            dec.jailbreak = true;
            singleton-bool.jailbreak = true;
            optics-core.jailbreak = true;
            microlens-th.jailbreak = true;
            test-framework.jailbreak = true;
            finite-typelits.jailbreak = true;
            wherefrom-compat.jailbreak = true;
            integer-conversion.jailbreak = true;
            blaze-markup.jailbreak = true;
            generic-deriving.jailbreak = true;
            th-expand-syns.jailbreak = true;
            ChasingBottoms.jailbreak = true;
            th-compat.jailbreak = true;
            deriving-compat.jailbreak = true;
            blaze-html.jailbreak = true;
            OneTuple.jailbreak = true;
            async.jailbreak = true;
            data-fix.jailbreak = true;
            uuid-types.jailbreak = true;
            ordered-containers.jailbreak = true;
            these.jailbreak = true;
            time-compat.jailbreak = true;
            text-short.jailbreak = true;
            th-orphans.jailbreak = true;
            th-desugar.jailbreak = true;
            lukko.jailbreak = true;
            lifted-async.jailbreak = true;
            HTTP.jailbreak = true;
            bifunctors.jailbreak = true;
            tasty-hspec.jailbreak = true;
            scientific.jailbreak = true;
            lucid.jailbreak = true;
            hedgehog.jailbreak = true;
            megaparsec.jailbreak = true;
            co-log-core.jailbreak = true;
            tasty-hedgehog.jailbreak = true;
            falsify.jailbreak = true;
            unordered-containers.jailbreak = true;
            attoparsec.jailbreak = true;
            quickcheck-instances.jailbreak = true;
            invariant.jailbreak = true;
            config-ini.jailbreak = true;
            string-interpolate.jailbreak = true;
            text-show.jailbreak = true;
            text-iso8601.jailbreak = true;
            indexed-traversable-instances.jailbreak = true;
            brick.jailbreak = true;
            binary-orphans.jailbreak = true;
            semialign.jailbreak = true;
            algebraic-graphs.jailbreak = true;
            aeson.jailbreak = true;
            lens.jailbreak = true;
            rebase.jailbreak = true;
            deferred-folds.jailbreak = true;
            cborg.jailbreak = true;
            microstache.jailbreak = true;
            monoidal-containers.jailbreak = true;
            binary-instances.jailbreak = true;
            constraints-extras.jailbreak = true;
            dependent-map.jailbreak = true;
            serialise.jailbreak = true;
            hiedb.jailbreak = true;
            hie-bios.jailbreak = true;
            lsp.jailbreak = true;

            cabal-install-parsers.check = false;
            singletons-base.check = false;
            hie-bios.check = false;
            hiedb.check = false;
            retrie.check = false;
            cryptonite.check = false;
            test-ini-compat.check = false;
            config-ini.check = false;
            hedgehog.check = false;
            fast-logger.check = false;
            tls.check = false;
            inspection-testing.check = false;
            call-stack.check = false;
            integer-logarithms.check = false;
            doctest.check = false;
            text-show.check = false;
            enummapset.check = false;
            generic-lens.check = false;
            cabal-add.check = false;
            mono-traversable.check = false;
            regex-tdfa.check = false;
            # ghcide.check = false;
            hls-plugin-api.check = false;
            HTTP.check = false;
            lsp-test.check = false;

            fourmolu = {self, ...}: {
              jailbreak = true;
              check = false;
              custom = drv:
                drv.override {
                  Cabal-syntax = self.Cabal-syntax_3_18_2_0;
                };
            };
            tilia = {self, ...}: {
              check = false;
              custom = drv:
                drv.override {
                  Cabal-syntax = self.Cabal-syntax_3_18_2_0;
                };
            };
            doctest-parallel = {self, ...}: {
              # jailbreak = true;
              # check = false;
              custom = drv: (drv.override {
                Cabal = null;
              });
            };
            haskell-language-server = {self, ...}: {
              cabalFlags = {
                retrie = false;
                floskell = false;
                ormolu = false;
                fourmolu = true;
                stylishhaskell = false;
                hlint = false;
                semanticTokens = true;
                stan = false;
                ignore-plugins-ghc-bounds = true;
                splice = false;
              };
              staticLibraries = false;
              extraTestToolDepends = with pkgs; [git config.haskellProjects.ghc914.outputs.finalPackages.cabal-fmt];
              extraLibraries = with self; [fourmolu];
              custom = drv:
                pkgs.haskell.lib.compose.overrideCabal (old: {
                  postInstall =
                    (old.postInstall or "")
                    + (pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isDarwin ''
                      find $out/lib/ghc-${ghc.version}/lib/aarch64-osx-ghc-${ghc.version}* -name "*.dylib" -exec ln -sf {} $out/lib/links/ \;
                      find ${ghc}/lib/ghc-${ghc.version}/lib/aarch64-osx-ghc-${ghc.version}* -name "*.dylib" -exec ln -sf {} $out/lib/links/ \;
                    '')
                    + (pkgs.lib.optionalString pkgs.stdenv.hostPlatform.isLinux ''
                      find dist/build -name "*.so" -exec mv {} $out/lib/ \;
                    '');
                })
                (drv.overrideAttrs (old: {
                  patches = [./hls-9.14.patch];
                  nativeBuildInputs =
                    (old.nativeBuildInputs or [])
                    ++ pkgs.lib.optionals pkgs.stdenv.hostPlatform.isLinux [pkgs.autoPatchelfHook];
                }));
              check = false;
            };
          };
        };
        haskellProjects.default = {
          basePackages = config.haskellProjects.ghc914.outputs.finalPackages;
          projectRoot = ./.;

          settings = {
            text-show.extraConfigureFlags = ["--ghc-options=-fexpose-all-unfoldings"];
            tasty-falsify.check = false;
            simdy = {
              extraBuildTools = [ghcLlvmTools];
              cabalFlags.haswell = true;
            };
          };

          devShell = {
            hlsCheck.enable = pkgs.stdenv.isDarwin;
            hoogle = false;
            tools = hs: {
              inherit
                (config.haskellProjects.ghc914.outputs.finalPackages)
                cabal-install
                haskell-language-server
                graphviz
                fourmolu
                tilia
                hlint
                # cabal-hoogle
                # stylish-haskell
                cabal-gild
                cabal-fmt
                ;
            };
            mkShellArgs = {
              nativeBuildInputs = with pkgs; [pkg-config ghcLlvmTools];
              packages = with pkgs; [libz libz.dev];
              # shellHook = ''
              #   export LD="${pkgs.llvmPackages_16.libcxxStdenv.cc}/bin/clang"
              # '';
            };
          };
        };

        packages.ghc914 = ghc;
        # packages.llvm-hs = config.haskellProjects.ghc912.outputs.finalPackages.llvm-hs;
        packages.stdenv = pkgs.stdenv;
        packages.llvm = pkgs.llvmPackages.llvm;
        # packages.libcxxStdenv = libcxxStdenv;
        packages.vector = config.haskellProjects.ghc914.outputs.finalPackages.vector;

        packages.default = self'.packages.sudoku;
        formatter = inputs.nixpkgs.legacyPackages.${system}.alejandra;
      };
    };
}
