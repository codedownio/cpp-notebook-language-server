{
  inputs.flake-utils.url = "github:numtide/flake-utils";
  inputs.haskellNix.url = "github:input-output-hk/haskell.nix/1dde0b46d3daa5bf0ff3ea6332d579a1943b4a0c";
  inputs.gitignore = {
    url = "github:hercules-ci/gitignore.nix";
    inputs.nixpkgs.follows = "nixpkgs";
  };
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/7993f34ee47e28a3d607a525aadc6c94b73be728";
  inputs.linux-dynamic-bundler.url = "github:codedownio/linux-dynamic-bundler";

  outputs = { self, flake-utils, gitignore, haskellNix, nixpkgs, linux-dynamic-bundler }:
    flake-utils.lib.eachSystem ["x86_64-linux" "aarch64-linux" "x86_64-darwin" "aarch64-darwin"] (system:
      let
        compiler-nix-name = "ghc9124";

        overlays = [
          haskellNix.overlay

          # Set enableNativeBignum flag on compiler
          (import ./nix/overlays/native-bignum.nix { inherit compiler-nix-name; })

          # Configure hixProject
          (import ./nix/overlays/hix-project.nix { inherit compiler-nix-name gitignore system; })
        ];

        pkgs = import nixpkgs { inherit system overlays; inherit (haskellNix) config; };

        flake = (pkgs.hixProject compiler-nix-name).flake {};
        flakeStatic = (pkgs.pkgsCross.musl64.hixProject compiler-nix-name).flake {};
        flakeDarwin = (pkgs.pkgsCross.aarch64-darwin.hixProject compiler-nix-name).flake {};
        flakeAarch64Linux = (pkgs.pkgsCross.aarch64-multiplatform.hixProject compiler-nix-name).flake {};
        flakeStaticAarch64Linux = (pkgs.pkgsCross.aarch64-multiplatform-musl.hixProject compiler-nix-name).flake {};

        aarch64LinuxExe = flakeAarch64Linux.packages."cpp-notebook-language-server:exe:cpp-notebook-language-server";

        packageForGitHub = packageForGitHub' system;

        packageForGitHub' = systemToUse: cnls: pkgs.runCommand "cpp-notebook-language-server-${cnls.version}-${systemToUse}" {} ''
          name="cpp-notebook-language-server-${cnls.version}-${systemToUse}"

          mkdir -p to_zip
          cp -r ${cnls}/* to_zip
          mkdir -p $out
          tar -czvf $out/$name.tar.gz -C to_zip .
        '';

        # The C++ kernel (xeus-cpp) runs on CppInterOp's clang-repl backend, so parse
        # cells with the same clang and the same interpreter flags.
        inherit (pkgs) cpp-interop;
        llvmPackages = pkgs.llvmPackages_21;

        # Build our parser (unwrapped)
        cpp-cell-parser-unwrapped = llvmPackages.stdenv.mkDerivation {
          pname = "cpp-cell-parser";
          version = "0.2.0";

          src = ./cpp-cell-parser;

          nativeBuildInputs = [ pkgs.cmake ];
          buildInputs = [
            llvmPackages.llvm
            llvmPackages.clang-unwrapped
          ];

          cmakeBuildType = "Release";

          meta = with pkgs.lib; {
            description = "Minimal C++ cell parser using clang's incremental parser";
            license = licenses.bsd3;
            platforms = platforms.unix;
            mainProgram = "cpp-cell-parser";
          };
        };

        # Wrapped version with the resource dir and include paths the parser needs
        cpp-cell-parser = cpp-cell-parser-unwrapped.overrideAttrs (oldAttrs: {
          nativeBuildInputs = oldAttrs.nativeBuildInputs ++ [ pkgs.makeWrapper ];

          flags = cpp-interop.interpreterArgs;

          fixupPhase = ''
            runHook preFixup

            wrapProgram $out/bin/cpp-cell-parser \
              --add-flags "$flags"

            runHook postFixup
          '';

          passthru = (oldAttrs.passthru or { }) // {
            unwrapped = cpp-cell-parser-unwrapped;
          };
        });

        mkWrapped = cnls: pkgs.runCommand "cpp-notebook-language-server-${cnls.version}-wrapped" {
          nativeBuildInputs = [ pkgs.makeWrapper ];
        } ''
          mkdir -p $out/bin
          makeWrapper ${cnls}/bin/cpp-notebook-language-server $out/bin/cpp-notebook-language-server \
            --prefix PATH : ${cpp-cell-parser}/bin
        '';

        testExe = flake.packages."cpp-notebook-language-server:test:cpp-notebook-language-server-test";

        devShellInputs = with pkgs; [
          stack
          haskell.compiler.ghc9124

          pcre
          zlib

          cpp-cell-parser
        ];

      in
        {
          devShells = {
            default = pkgs.mkShell {
              NIX_PATH = "nixpkgs=${pkgs.path}";
              buildInputs = devShellInputs;
            };
          };

          packages = (rec {
            inherit (pkgs) cabal2nix stack;

            default = static;

            inherit cpp-cell-parser;

            dynamicWrapped = mkWrapped dynamic;
            staticWrapped = mkWrapped static;

            tests = pkgs.runCommand "cpp-notebook-language-server-tests" {
              nativeBuildInputs = [pkgs.makeWrapper];
            } ''
              mkdir -p $out/bin
              makeWrapper ${testExe}/bin/cpp-notebook-language-server-test $out/bin/cpp-notebook-language-server-test \
                --prefix PATH : ${cpp-cell-parser}/bin
            '';

            static = flakeStatic.packages."cpp-notebook-language-server:exe:cpp-notebook-language-server";
            dynamic = flake.packages."cpp-notebook-language-server:exe:cpp-notebook-language-server";
            darwin = flakeDarwin.packages."cpp-notebook-language-server:exe:cpp-notebook-language-server";
            aarch64Linux = let
              executable = aarch64LinuxExe;
            in linux-dynamic-bundler.lib.bundle {
              inherit pkgs;
              binaryDrv = executable;
              binaryName = "cpp-notebook-language-server";
            };
            staticAarch64Linux = flakeStaticAarch64Linux.packages."cpp-notebook-language-server:exe:cpp-notebook-language-server";

            grandCombinedGithubArtifacts = pkgs.symlinkJoin {
              name = "cpp-notebook-language-server-grand-combined-artifacts";
              paths = [
                (packageForGitHub' "x86_64-linux" self.packages.x86_64-linux.static)
                (packageForGitHub' "aarch64-linux" aarch64Linux)
                (packageForGitHub' "x86_64-darwin" self.packages.x86_64-darwin.dynamic)
                (packageForGitHub' "aarch64-darwin" self.packages.aarch64-darwin.dynamic)
              ];
            };

            # Print a trivial PATH that we can use to run kernel and LSP tests, to ensure
            # they aren't depending on anything on the test machine's PATH.
            print-basic-path = pkgs.writeShellScriptBin "basic-path.sh" ''
              echo ${pkgs.lib.makeBinPath (with pkgs; [coreutils bash])}
            '';

            # No GMP (we test the dynamic builds to make sure GMP doesn't end up in the static builds)
            verify-no-gmp = pkgs.writeShellScriptBin "verify-no-gmp.sh" ''
              echo "Checking for libgmp in ${dynamic}/bin/cpp-notebook-language-server"
              (echo "$(ldd ${dynamic}/bin/cpp-notebook-language-server)" | grep libgmp) && exit 1

              exit 0
            '';

            gcroots = let
              # Our own components rebuild on any source change, so only the deps are worth rooting.
              inputsOf = d: pkgs.lib.filter (p: !(pkgs.lib.hasInfix "cpp-notebook-language-server" (p.name or "")))
                              (d.buildInputs ++ d.nativeBuildInputs);
              # The cross builds can't be made from darwin, where the native build is what matters.
              hostInputs = if pkgs.stdenv.hostPlatform.isDarwin
                           then inputsOf dynamic
                           else inputsOf dynamic ++ inputsOf static ++ inputsOf aarch64LinuxExe;
            in pkgs.writeText "cpp-notebook-language-server-gc-roots" ''
              ${pkgs.symlinkJoin {
                name = "cpp-notebook-language-server-deps";
                paths = pkgs.lib.unique (hostInputs ++ devShellInputs);
              }}
            '';

            nixpkgsPath = pkgs.writeShellScriptBin "nixpkgsPath.sh" "echo -n ${pkgs.path}";
          });

          inherit flake;
        }
    );

  # nixConfig = {
  #   # This sets the flake to use the IOG nix cache.
  #   # Nix should ask for permission before using it,
  #   # but remove it here if you do not want it to.
  #   extra-substituters = ["https://cache.iog.io"];
  #   extra-tcpped-public-keys = ["hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="];
  #   allow-import-from-derivation = "true";
  # };
}
