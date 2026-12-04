{
  description = "Compositor for the COSMIC desktop environment";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    rust-overlay = {
      url = "github:oxalica/rust-overlay";
      inputs.nixpkgs.follows = "nixpkgs";
    };
  };

  outputs =
    {
      self,
      nixpkgs,
      rust-overlay,
    }:
    let
      supportedSystems = [
        "x86_64-linux"
        "aarch64-linux"
      ];
      forAllSystems = nixpkgs.lib.genAttrs supportedSystems;

      pkgsForSystem =
        system:
        import nixpkgs {
          inherit system;
          overlays = [ (import rust-overlay) ];
        };

      commonFor =
        system:
        let
          pkgs = pkgsForSystem system;
          rustToolchain = pkgs.pkgsBuildHost.rust-bin.fromRustupToolchainFile ./rust-toolchain.toml;
        in
        {
          inherit pkgs rustToolchain;

          buildInputs = with pkgs; [
            libdisplay-info_0_3
            libinput
            libgbm
            libxkbcommon
            pixman
            stdenv.cc.cc.lib
            seatd
            systemd
            udev
            wayland
          ];

          nativeBuildInputs = with pkgs; [
            autoPatchelfHook
            just
            makeBinaryWrapper
            pkg-config
          ];

          runtimeDependencies = with pkgs; [
            libglvnd
            wayland
            libx11
            libxcb
            libxcursor
            libxi
            libxkbcommon
            vulkan-loader
          ];
        };
    in
    {
      packages = forAllSystems (
        system:
        let
          common = commonFor system;
          rustPlatform = common.pkgs.makeRustPlatform {
            cargo = common.rustToolchain;
            rustc = common.rustToolchain;
          };
        in
        {
          default = self.packages.${system}.cosmic-comp;

          cosmic-comp = rustPlatform.buildRustPackage {
            pname = "cosmic-comp";
            version = "1.m.M-dev";

            src = common.pkgs.lib.fileset.toSource {
              root = ./.;
              fileset = common.pkgs.lib.fileset.unions [
                ./cosmic-comp-config
                ./cosmic-comp-ipc
                ./data
                ./resources
                ./src
                ./build.rs
                ./cargo.just
                ./Cargo.lock
                ./Cargo.toml
                ./justfile
                ./i18n.toml
              ];
            };

            cargoLock = {
              lockFile = ./Cargo.lock;
              allowBuiltinFetchGit = true;
            };

            # default recipe missing --target and --profile release already used.
            dontUseJustBuild = true;
            dontUseJustCheck = true; # no just test recipe.

            inherit (common) buildInputs nativeBuildInputs runtimeDependencies;

            postInstall = ''
              wrapProgram $out/bin/cosmic-comp \
              --prefix PATH : ${common.pkgs.lib.makeBinPath [ common.pkgs.xrdb ]}
            '';

            separateDebugInfo = true;
            __structuredAttrs = true;

            justFlags = [
              "--set"
              "prefix"
              (placeholder "out")
              "--set"
              "cargo-target-dir"
              "target/${common.pkgs.stdenv.hostPlatform.rust.cargoShortTarget}"
            ];

            meta = with common.pkgs.lib; {
              description = "Compositor for the COSMIC desktop environment";
              homepage = "https://github.com/pop-os/cosmic-comp";
              license = licenses.gpl3Only;
              platforms = platforms.linux;
              mainProgram = "cosmic-comp";
            };
          };
        }
      );

      devShells = forAllSystems (
        system:
        let
          common = commonFor system;
        in
        {
          default = common.pkgs.mkShell {
            inputsFrom = [ self.packages.${system}.cosmic-comp ];

            packages = with common.pkgs; [
              common.rustToolchain
              rust-analyzer
              just
            ];

            LD_LIBRARY_PATH = common.pkgs.lib.makeLibraryPath common.runtimeDependencies;

            shellHook = ''
              echo "COSMIC Compositor development environment"
              echo "Run 'cargo build' to build, 'cargo test' to test"
            '';
          };
        }
      );

      # Formatter for 'nix fmt'
      formatter = forAllSystems (system: (pkgsForSystem system).nixfmt-rfc-style);

      # Overlay for use in other flakes
      overlays.default = final: prev: {
        cosmic-comp = self.packages.${prev.stdenv.hostPlatform.system}.cosmic-comp;
      };
    };
}
