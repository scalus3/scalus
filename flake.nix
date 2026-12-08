{
  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-26.05";
    flake-utils.url = "github:numtide/flake-utils";
    # Gives the `uplc` binary and the `plutus-conformance` test corpus. Keep it at the plutus-core
    # version of the latest production cardano-node. IOG caches `uplc` for Linux only, so on macOS a
    # bump compiles Plutus from source once (1-2 h).
    plutus.url = "github:IntersectMBO/plutus/1.70.0.0";
    # The sources of a later plutus, for its conformance corpus and reference cost models only:
    # `PlutusConformanceNextJvmTest` runs them at protocol version 12, the Dijkstra changes the
    # production node does not have yet. Linked as `plutus-next`; nothing is built from it.
    plutus-next = { url = "github:IntersectMBO/plutus/1.73.0.0"; flake = false; };
    # The C crypto libraries exactly as cardano-node 11.1.3 links them: its root iohkNix input
    # (iohk-nix 74bae4f8). Keep in step with CONTRIBUTING.md "Keeping crypto libraries in sync".
    sodium = { url = "github:input-output-hk/libsodium/dbb48cce5429cb6585c9034f002568964f1ce567"; flake = false; };
    secp256k1 = { url = "github:bitcoin-core/secp256k1/acf5c55ae6a94e5ca847e07def40427547876101"; flake = false; };
    blst = { url = "github:supranational/blst/6d960cd05d6fe2b5bc9ba161edf0c1a131b87c4c"; flake = false; };
    # cardano-node-flake.url = "github:input-output-hk/cardano-node/9.1.1";
  };

  outputs =
    { self
    , flake-utils
    , nixpkgs
    , plutus
      # , cardano-node-flake
    , ...
    } @ inputs:
    (flake-utils.lib.eachDefaultSystem (system:
    let
      pkgs = import nixpkgs {
        inherit system;
        config = {
          # Explicitly set WebKitGTK ABI version to avoid evaluation warning
          # WebKitGTK has multiple ABI versions (4.0, 4.1, 6.0) and Nix requires explicit selection
          webkitgtk.abi = "4.1";
        };
      };
      uplc = plutus.packages.${system}.uplc;

      # Z3 5.4.0, for the shells that run Lean, `ci-lean` in CI rather than `ci`. Lean-blaster
      # `main`, which Scalus pins at a069197, asks for 5.4.0 or later since #464: it sets
      # `smt.case_split_relevant_first`, which 5.3.1 does not have, and the Z3 simplifier
      # `recfun-finder`, without which Z3 5.x finds no counterexample of a recursive predicate
      # (Z3Prover/z3#10825).
      # PlutusCoreBlaster and IOG's CardanoLedgerApiBlaster `main` require that Blaster. The
      # `beta-lambda-cache-optimization` branch, which the USDCx workspace pins, needs 5.3.1 or
      # later (Lean-blaster 88588c5). nixpkgs 26.05 has 4.16.0 and unstable 5.1.0, so it is built
      # here from the release's source, as nixpkgs builds Z3. Blaster runs the `z3` executable
      # only: no Python bindings.
      blasterZ3 = (pkgs.z3.override { pythonBindings = false; }).overrideAttrs (finalAttrs: old: {
        version = "5.4.0";
        src = pkgs.fetchFromGitHub {
          owner = "Z3Prover";
          repo = "z3";
          rev = "z3-${finalAttrs.version}";
          hash = "sha256-rKoZyPQsbuxIsxOp8D4b33EcZ5iM5InnQWl0/4I7AFM=";
        };
        # nixpkgs' patch of `z3.pc.cmake.in` does not apply since Z3 rewrote that file
        # (Z3Prover/z3#10734). This does what it did: Nix's install directories are absolute,
        # so the file names them whole instead of joining them to the prefix, which the fixup
        # rejects (NixOS/nixpkgs#144170).
        patches = [ ];
        postPatch = (old.postPatch or "") + ''
          substituteInPlace z3.pc.cmake.in \
            --replace-fail 'libdir=''${exec_prefix}/@CMAKE_INSTALL_LIBDIR@' \
                           'libdir=@CMAKE_INSTALL_FULL_LIBDIR@' \
            --replace-fail 'includedir=''${prefix}/@CMAKE_INSTALL_INCLUDEDIR@' \
                           'includedir=@CMAKE_INSTALL_FULL_INCLUDEDIR@'
        '';
      });

      # secp256k1 with static library and required modules for JNI builds
      secp256k1Static = pkgs.secp256k1.overrideAttrs (old: {
        dontDisableStatic = true;
        configureFlags = (old.configureFlags or [ ]) ++ [
          "--enable-experimental"
          "--enable-module-schnorrsig"
          "--enable-module-extrakeys"
          "--enable-module-ecdh"
        ];
      });

      # Mirrors iohk-nix overlays/crypto/*.nix at 74bae4f8. Only packaging differs: static
      # archives with position-independent code, linked into one JNI library.
      # On macOS the archives target the same oldest release as the JNI library (Makefile
      # MACOS_MIN), or the linker warns about objects built for a newer macOS. The stdenv preHook
      # exports MACOSX_DEPLOYMENT_TARGET=darwinMinVersion (14.0), and darwinMinVersionHook can only
      # raise it, so lower it in preConfigure, which runs after preHook. The cc-wrapper reads the
      # variable on every call.
      macosTarget = stdenv: pkgs.lib.optionalAttrs stdenv.hostPlatform.isDarwin {
        preConfigure = "export MACOSX_DEPLOYMENT_TARGET="
          + (if stdenv.hostPlatform.isAarch64 then "11.0" else "10.15");
      };
      nodeSodium = { stdenv, lib, autoreconfHook }: stdenv.mkDerivation ({
        pname = "libsodium-vrf";
        version = "1.0.18";
        src = inputs.sodium;
        nativeBuildInputs = [ autoreconfHook ];
        configureFlags = [ "--enable-static" "--disable-shared" "--with-pic" ]
          ++ lib.optional stdenv.hostPlatform.isMinGW "CFLAGS=-fno-stack-protector";
        enableParallelBuilding = true;
        doCheck = !stdenv.hostPlatform.isMinGW;
      } // macosTarget stdenv);
      nodeSecp256k1 = { stdenv, autoreconfHook }: stdenv.mkDerivation ({
        pname = "secp256k1";
        version = "0.3.2";
        src = inputs.secp256k1;
        nativeBuildInputs = [ autoreconfHook ];
        configureFlags = [
          "--enable-benchmark=no"
          "--enable-module-recovery"
          "--enable-static"
          "--disable-shared"
          "--with-pic"
        ];
        enableParallelBuilding = true;
        doCheck = !stdenv.hostPlatform.isMinGW;
      } // macosTarget stdenv);
      nodeBlst = { stdenv, lib }: stdenv.mkDerivation ({
        pname = "blst";
        version = "0.3.15";
        src = inputs.blst;
        buildPhase = ''
          actual=$(grep -m1 -E '^version\s*=' bindings/rust/Cargo.toml | cut -d'"' -f2)
          [ "$actual" = "0.3.15" ] || { echo "blst version mismatch: $actual"; exit 1; }
          ./build.sh -D__BLST_PORTABLE__ -fPIC ${lib.optionalString stdenv.hostPlatform.isWindows "flavour=mingw64"}
        '';
        installPhase = ''
          mkdir -p $out/lib $out/include
          cp libblst.a $out/lib/
          cp bindings/blst.h bindings/blst_aux.h $out/include/
        '';
      } // macosTarget stdenv);
      mingw = pkgs.pkgsCross.mingwW64;
      cryptoHost = {
        sodium = pkgs.callPackage nodeSodium { };
        secp256k1 = pkgs.callPackage nodeSecp256k1 { };
        blst = pkgs.callPackage nodeBlst { };
      };
      cryptoWindows = {
        sodium = mingw.callPackage nodeSodium { };
        secp256k1 = mingw.callPackage nodeSecp256k1 { };
        blst = mingw.callPackage nodeBlst { };
      };
      # jni_md.h for win32: Linux JDKs ship only the linux variant; jni.h is platform-neutral.
      jniMdWin32 = pkgs.fetchurl {
        url = "https://raw.githubusercontent.com/openjdk/jdk11u/jdk-11.0.24+8/src/java.base/windows/native/include/jni_md.h";
        hash = "sha256-TAaWEHXV5FRIkrSQYehnTbhmPRdXy7Vlha5ePMXSteU=";
      };

      # Common JVM options for both app and sbt JVM
      commonDevJvmOpts = [
        # NO heap settings here. .jvmopts owns them, for sbt and for CI alike.
        # The sbt launcher puts SBT_OPTS after .jvmopts on the java command line,
        # so a heap flag here would silently override the committed one, and a
        # percentage of physical RAM oversubscribes a machine that runs one sbtn
        # server per worktree. Leaving SBT_OPTS free also makes it the place for
        # a personal override, via a gitignored .envrc.local.
        "-Xss64m" # Stack size for deep recursive calls in compiler

        # Enable native access for BLST JNI library (required for Java 22+)
        "--enable-native-access=ALL-UNNAMED"

        # Enable experimental features for Java 23
        "-XX:+UnlockExperimentalVMOptions" # Allow use of experimental VM options

        # Garbage Collection - ZGC for ultra-low latency
        #                "-XX:+UseZGC"                       # Use Z Garbage Collector (concurrent, low-latency)
        "-XX:+UseG1GC" # Use G1 Garbage Collector (stable, good for large heaps)

        # Memory optimizations
        "-XX:+UseStringDeduplication" # Deduplicate identical strings to save memory
        "-XX:+OptimizeStringConcat" # Optimize string concatenation operations

        # Code cache settings for better JIT performance
        "-XX:ReservedCodeCacheSize=512m" # Reserve more space for compiled native code
        "-XX:InitialCodeCacheSize=64m" # Start with larger initial code cache

        # Compilation settings
        "-XX:+TieredCompilation" # Use tiered compilation (C1 + C2 compilers)

        # Memory efficiency
        "-XX:+UseCompressedOops" # Use 32-bit pointers on 64-bit JVM (saves memory)

        # Java 23 preview features
        "--enable-preview" # Enable preview language features
      ] ++ pkgs.lib.optionals pkgs.stdenv.isLinux [
        # Linux-specific optimizations (not available on macOS)
        "-XX:+UseTransparentHugePages" # Use OS huge pages for better memory performance
      ];

      # The CI shells (devShells.ci, ci-native, ci-lean). JDK 21: Scala 3.8+ requires JDK 17+ to run
      # the compiler (3.3 LTS still supports JDK 8+), and ci-jvm cross-builds on 3.9.0/3.10.1. The
      # headless JDK leaves out GTK, X11 and ALSA, which no CI job uses.
      ciJdk = pkgs.jdk21_headless;
      ciSbt = pkgs.sbt.override { jre = ciJdk; };
      # Common JVM options for CI. NO heap settings here: .jvmopts caps the heap at 8g, for CI
      # and for developers alike. That leaves ~8GB for Node.js (Scala.js tests), Nix and the OS
      # on a 16GB GitHub Actions runner. Do not restore a percentage: MaxRAMPercentage=75% gave a
      # ~12GB heap and the OOM killer SIGTERMed the runner on every CI-JS run.
      ciCommonJvmOpts = [
        "-Xss64m" # Stack size for deep recursive calls in compiler
        "-XX:+UseG1GC" # Use G1 Garbage Collector (stable, good for large heaps)
        "-XX:+UseStringDeduplication" # Deduplicate identical strings to save memory
        "-XX:ReservedCodeCacheSize=512m" # Reserve space for compiled native code
        "-XX:InitialCodeCacheSize=64m" # Start with larger initial code cache
        "-XX:+TieredCompilation" # Use tiered compilation (C1 + C2 compilers)
        "-XX:+UseCompressedOops" # Use 32-bit pointers on 64-bit JVM (saves memory)
      ];
      ciSbtJvmOpts = ciCommonJvmOpts ++ [
        "-Dsbt.boot.lock=false" # Disable boot lock (faster in containerized CI)
        "-Dsbt.supershell=false" # Disable supershell for cleaner CI logs
      ];
      # The uplc of the plutus release that the `plutus` input pins: a static Linux binary. CI
      # takes it instead of plutus.packages.uplc, whose evaluation fetches haskell.nix, hackage
      # and CHaP (4.3 GB of flake inputs). The release has no macOS binary, so macOS keeps the
      # build from source. Bump it with the `plutus` input.
      uplcRelease = pkgs.runCommand "uplc-1.70.0.0"
        {
          src = pkgs.fetchurl {
            url = "https://github.com/IntersectMBO/plutus/releases/download/1.70.0.0/uplc-x86_64-linux-ghc96";
            hash = "sha256-+w3d9qxw9P3K89a+g8sdBgmNlFUhSaUm6DsvrJmTEjM=";
          };
        } ''install -Dm755 $src $out/bin/uplc'';
      ciUplc = if system == "x86_64-linux" then uplcRelease else uplc;
      mkCiShell = { mkShell ? pkgs.mkShellNoCC, packages, shellHook ? "" }: mkShell {
        JAVA_HOME = "${ciJdk}";
        JAVA_OPTS = builtins.concatStringsSep " " ciCommonJvmOpts;
        SBT_OPTS = builtins.concatStringsSep " " ciSbtJvmOpts;
        # Fixes issues with Node.js 20+ and OpenSSL 3 during webpack build
        # Limit Node.js heap to avoid OOM when running Scala.js tests alongside JVM
        NODE_OPTIONS = "--openssl-legacy-provider --max-old-space-size=2048";
        LC_ALL = "C";
        packages = [ ciJdk ciSbt ] ++ packages;
        shellHook = ''
          unlink plutus-conformance 2>/dev/null || true
          ln -s ${plutus}/plutus-conformance plutus-conformance
          unlink plutus-next 2>/dev/null || true
          ln -s ${inputs.plutus-next} plutus-next
        '' + shellHook;
      };

      # cardano-cli = cardano-node-flake.packages.${system}.cardano-cli;
    in
    {
      devShells = rec {
        default =
          let
            jdk = pkgs.openjdk25;
            # nixpkgs has no GraalVM for some platforms (e.g. x86_64-darwin); use the JDK there.
            graalvm =
              if pkgs.lib.meta.availableOn pkgs.stdenv.hostPlatform pkgs.graalvmPackages.graalvm-ce
              then pkgs.graalvmPackages.graalvm-ce
              else jdk;
            metals = pkgs.metals.override { jre = graalvm; };
            bloop = pkgs.bloop.override { jre = graalvm; };
            sbt = pkgs.sbt.override { jre = jdk; };
            visualvm = pkgs.visualvm.override { jdk = jdk; };

            # App-specific JVM options (runtime performance focused)
            appJvmOpts = commonDevJvmOpts ++ [
              # JIT compiler optimizations for better runtime performance
              "-XX:MaxInlineLevel=15" # Allow deeper method inlining (Scala benefits from this)
              "-XX:MaxInlineSize=270" # Allow larger methods to be inlined
              "-XX:CompileThreshold=1000" # Compile methods to native code after 1000 invocations
            ];

            # SBT-specific JVM options (optimized for long-running sbtn server)
            sbtJvmOpts = commonDevJvmOpts ++ [
              # NOTE: Do NOT use -XX:TieredStopAtLevel=1 here!
              # While it speeds up initial startup, it prevents C2 JIT optimization
              # which makes subsequent compilations 30-50% slower in long-running sbtn server

              # JIT settings optimized for compilation workloads
              "-XX:CompileThreshold=1000" # Compile hot methods after 1000 invocations

              # SBT-specific optimizations
              "-Dsbt.boot.lock=false" # Disable boot lock file (faster concurrent sbt instances)
              "-Dsbt.turbo=true" # Enable turbo mode for faster task execution
              "-Dsbt.supershell=false" # Disable supershell for cleaner output and slight speedup
            ];
          in
          pkgs.mkShell {
            JAVA_HOME = "${jdk}";
            JAVA_OPTS = builtins.concatStringsSep " " appJvmOpts;
            SBT_OPTS = builtins.concatStringsSep " " sbtJvmOpts;
            # Fixes issues with Node.js 20+ and OpenSSL 3 during webpack build
            NODE_OPTIONS = "--openssl-legacy-provider";
            # This fixes bash prompt/autocomplete issues with subshells (i.e. in VSCode) under `nix develop`/direnv
            buildInputs = [ pkgs.bashInteractive ];
            packages = with pkgs; [
              git
              gh
              jdk
              sbt
              mill
              metals
              scalafmt
              scalafix
              coursier
              bloop
              niv
              nixpkgs-fmt
              nodejs
              yarn
              uplc
              async-profiler
              visualvm
              llvm
              clang
              libsodium
              secp256k1
              blst
              pandoc
              texliveSmall
              # Lean 4 + Z3, as in the `lean` shell, so UplcBlasterTest can run its proofs
              # (after `lake build` in scalus-verification/src/main/lean).
              elan
              blasterZ3
              # cardano-cli
            ];
            shellHook = ''
              unlink plutus-conformance 2>/dev/null || true
              ln -s ${plutus}/plutus-conformance plutus-conformance
              unlink plutus-next 2>/dev/null || true
              ln -s ${inputs.plutus-next} plutus-next
              echo "${pkgs.secp256k1}"
              echo "${pkgs.libsodium}"
              echo "${pkgs.async-profiler}"
              # These libraries are for Scala Native only: blst in LIBRARY_PATH (link time) and
              # BLST_NATIVE_LIB_PATH (test run time, see build.sbt). The JVM does not use them:
              # scalus-crypto-jni links its own static copies at cardano-node's pins.
              export DYLD_LIBRARY_PATH="${pkgs.secp256k1}/lib:${pkgs.libsodium}/lib:$DYLD_LIBRARY_PATH"
              export LIBRARY_PATH="${pkgs.blst}/lib:${pkgs.secp256k1}/lib:${pkgs.libsodium}/lib:$LIBRARY_PATH"
              export LD_LIBRARY_PATH="${pkgs.secp256k1}/lib:${pkgs.libsodium}/lib:$LD_LIBRARY_PATH"
              # For Scala Native tests, provide blst path separately (used by build.sbt)
              export BLST_NATIVE_LIB_PATH="${pkgs.blst}/lib"
            '';
          };
        # Lean 4 + Z3 for the scalus-verification module. `elan` fetches the exact
        # toolchain named in scalus-verification/src/main/lean/lean-toolchain (v4.24.0).
        # The revision of Blaster `main` Scalus pins needs Z3 5.4.0 or later (see `blasterZ3`).
        lean = pkgs.mkShell {
          buildInputs = [ pkgs.bashInteractive ];
          packages = with pkgs; [
            elan
            blasterZ3
            git
          ];
        };
        # The `lean` shell under the name the USDCx example's workspace
        # (scalus-examples/jvm/src/test/lean/UsdcxMintingPolicy) and its documents give, from when
        # only it had Z3 5.x.
        lean-z3-5 = pkgs.mkShell {
          buildInputs = [ pkgs.bashInteractive ];
          packages = [
            pkgs.elan
            blasterZ3
            pkgs.git
          ];
        };
        bench =
          let
            jdk = pkgs.openjdk25;
            sbt = pkgs.sbt.override { jre = jdk; };
            # Common JVM options for both app and sbt JVM

            # App-specific JVM options (runtime performance focused)
            appJvmOpts = commonDevJvmOpts ++ [
              # JIT compiler optimizations for better runtime performance
              "-XX:MaxInlineLevel=15" # Allow deeper method inlining (Scala benefits from this)
              "-XX:MaxInlineSize=270" # Allow larger methods to be inlined
              "-XX:CompileThreshold=1000" # Compile methods to native code after 1000 invocations
            ];

          in
          pkgs.mkShell {
            JAVA_HOME = "${jdk}";
            JAVA_OPTS = builtins.concatStringsSep " " appJvmOpts;
            buildInputs = [ pkgs.bashInteractive ];
            packages = with pkgs; [
              git
              jdk
              sbt
            ];
          };
        # The CI shells hold what their jobs run and nothing more, so the Nix store cache of each
        # stays small (docs/superpowers/specs/2026-11-21-ci-speed-design.md, section 9). No
        # chromium: the browser test of CI-JS runs the runner's Google Chrome. No glibcLocales:
        # LC_ALL=C needs no locale archive.
        # `ci`: CI-JVM, CI-JS, and the it, nightly and release workflows. Z3 stays for
        # UsdcxMintingPolicyVerificationTest. Without elan the Lean tests are canceled, as they are
        # without a built workspace; the Lean-Proofs workflow runs them in `ci-lean`.
        ci = mkCiShell {
          packages = [ pkgs.nodejs ciUplc pkgs.z3 ];
        };
        # `ci-native`: CI-Native. Scala Native must compile and link with the nixpkgs toolchain.
        # Without it, sbt uses the runner's /usr/bin/clang and glibc, and the nixpkgs crypto
        # libraries (built on a newer glibc) fail at load time: GLIBC_ABI_DT_X86_64_PLT not found.
        # The native tests do not run uplc; Macros reads the conformance corpus at compile time.
        ci-native = mkCiShell {
          mkShell = pkgs.mkShell;
          packages = with pkgs; [ clang libsodium secp256k1 blst ];
          shellHook = ''
            export LIBRARY_PATH="${pkgs.blst}/lib:${pkgs.secp256k1}/lib:${pkgs.libsodium}/lib:$LIBRARY_PATH"
            export LD_LIBRARY_PATH="${pkgs.secp256k1}/lib:${pkgs.libsodium}/lib:$LD_LIBRARY_PATH"
            # For Scala Native tests, provide blst path separately (used by build.sbt)
            export BLST_NATIVE_LIB_PATH="${pkgs.blst}/lib"
          '';
        };
        # `ci-lean`: the Lean-Proofs workflow, with the Z3 that the pinned Lean-blaster needs
        # (`blasterZ3`). It is built from source, so it is not in `ci`: every other workflow would
        # build it first, where the Nix cache has not kept it, and run out of time.
        ci-lean = mkCiShell {
          packages = [ ciUplc pkgs.elan blasterZ3 ];
        };
        ci-secp =
          let
            jdk = pkgs.openjdk11;
            sbt = pkgs.sbt.override { jre = jdk; };
          in
          pkgs.mkShell {
            JAVA_HOME = "${jdk}";
            SECP256K1_HOME = "${secp256k1Static}";
            packages = [
              jdk
              sbt
              pkgs.clang
              secp256k1Static
            ];
          };
        ci-crypto =
          let
            jdk = pkgs.openjdk11;
            sbt = pkgs.sbt.override { jre = jdk; };
          in
          pkgs.mkShell {
            JAVA_HOME = "${jdk}";
            SODIUM_HOME = "${cryptoHost.sodium}";
            SECP256K1_HOME = "${cryptoHost.secp256k1}";
            BLST_HOME = "${cryptoHost.blst}";
            # Clear JVM options inherited from the main devshell: JDK 11 rejects some of them.
            JAVA_OPTS = "";
            SBT_OPTS = "";
            packages = [ jdk sbt pkgs.clang ];
          };
        ci-crypto-windows =
          let
            jdk = pkgs.openjdk11;
          in
          pkgs.mkShell {
            JAVA_HOME = "${jdk}";
            SODIUM_HOME = "${cryptoWindows.sodium}";
            SECP256K1_HOME = "${cryptoWindows.secp256k1}";
            BLST_HOME = "${cryptoWindows.blst}";
            JNI_MD_WIN32 = "${jniMdWin32}";
            packages = [ jdk mingw.stdenv.cc mingw.buildPackages.binutils ];
          };
      };
    })
    );

  nixConfig = {
    extra-substituters = [
      "https://cache.iog.io"
      "https://iohk.cachix.org"
      "https://cache.nixos.org/"
      "https://nix-community.cachix.org"
    ];
    extra-trusted-public-keys = [
      "hydra.iohk.io:f/Ea+s+dFdN+3Y/G+FDgSq+a5NEWhJGzdjvKNGv0/EQ="
      "iohk.cachix.org-1:DpRUyj7h7V830dp/i6Nti+NEO2/nhblbov/8MW7Rqoo="
      "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY="
      "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
    ];
    allow-import-from-derivation = true;
    experimental-features = [ "nix-command" "flakes" ];
    accept-flake-config = true;
  };
}
