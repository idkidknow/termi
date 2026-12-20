{
  description = "termi, a GPU-accelerated Wayland terminal";
  inputs.nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
  inputs.mvn-trace-forge = {
    url = "github:Avimitin/mvn-trace-forge";
    inputs.nixpkgs.follows = "nixpkgs";
  };

  outputs = { self, nixpkgs, mvn-trace-forge, ... }: let
    version = nixpkgs.lib.trim (builtins.readFile ./VERSION);
    systems = [ "x86_64-linux" "aarch64-linux" ];
    eachSystem = f: nixpkgs.lib.genAttrs systems (system:
      let
        pkgs = nixpkgs.legacyPackages.${system}.extend mvn-trace-forge.overlays.default;
        mill = pkgs.callPackage ./nix/mill.nix { };
        buildDeps = {
          nativeBuildInputs = with pkgs; [ jdk25_headless llvmPackages.llvm which ncurses ];
          buildInputs = with pkgs; [
            wayland libglvnd libxkbcommon
            fcft pixman fontconfig freetype utf8proc
          ];
          env = {
            TERMI_UCD = "${pkgs.unicode-character-database}/share/unicode";
            TERMI_RGB = "${pkgs.xorg-rgb}/share/X11/rgb.txt";
          };
        };
      in f { inherit system pkgs mill buildDeps; });
  in {
    homeManagerModules = rec {
      default = termi;
      termi = import ./nix/home-manager.nix self.packages;
    };

    packages = eachSystem ({ pkgs, mill, buildDeps, ... }: rec {
      default = termi;
      termi = pkgs.callPackage ./nix/package.nix { inherit mill buildDeps version; };
      terminfo = pkgs.runCommand "termi-terminfo-${version}" {
        inherit version;
        nativeBuildInputs = [ pkgs.ncurses ];
      } ''
        mkdir -p "$out/share/terminfo"
        tic -x -o "$out/share/terminfo" ${./termi/termi.terminfo}
      '';
    });

    devShells = eachSystem ({ system, pkgs, mill, buildDeps }:
      let
        # Match the Unicode version of utf8proc and the UCD.
        emojiTest = pkgs.fetchurl {
          url = "https://www.unicode.org/Public/18.0.0/emoji/emoji-test.txt";
          hash = "sha256-jzc1zaH5KnedeK9nz4YGa7HwcUPcIvKsKTlNm8V6sho=";
        };
        clangShell = pkgs.mkShell.override { stdenv = pkgs.clangStdenv; };
        mkShell = attrs: clangShell (attrs // {
          inherit (buildDeps) env;
          TERMI_EMOJI_TEST = emojiTest;
          TERMI_WLROOTS_PROTOCOLS = "${pkgs.wlroots_0_20.src}/protocol";
          TERMI_TEXT_INPUT_XML = "${pkgs.wayland-protocols}/share/wayland-protocols/unstable/text-input/text-input-unstable-v3.xml";
        });
      in rec {
        default = mkShell {
          inherit (buildDeps) nativeBuildInputs buildInputs;
          packages = with pkgs; [ curl xdg-utils time ];
        };
        lock = pkgs.mkShell {
          packages = [
            mill
            (mvn-trace-forge.packages.${system}.mtf.override { zulu = pkgs.jdk25_headless; })
          ];
        };
        test = mkShell {
          inputsFrom = [ default ];
          # Only the differential tests load these libraries.
          TERMI_VTERM = "${pkgs.libvterm-neovim}/lib/libvterm.so";
          TERMI_GHOSTTY_VT = "${pkgs.libghostty-vt}/lib/libghostty-vt.so";
          # Pixel assertions require stable metrics and hinting.
          TERMI_TEST_FONTCONFIG = pkgs.writeText "termi-test-fonts.conf" ''
            <?xml version="1.0"?>
            <!DOCTYPE fontconfig SYSTEM "urn:fontconfig:fonts.dtd">
            <fontconfig>
              <dir>${pkgs.jetbrains-mono}/share/fonts</dir>
              <dir>${pkgs.fira-code}/share/fonts</dir>
              <dir>${pkgs.unifont}/share/fonts/opentype</dir>
              <cachedir prefix="xdg">fontconfig</cachedir>
            </fontconfig>
          '';
          packages = with pkgs; [
            weston wl-clipboard sway-unwrapped wtype grim vim
          ];
        };
      });
  };
}
