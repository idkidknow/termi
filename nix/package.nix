{
  lib,
  clangStdenv,
  version,
  buildDeps,
  mill,
  mkMavenRepository,
  makeBinaryWrapper,
  xdg-utils,
}:
let
  m2 = mkMavenRepository { lockFile = ./mtf.lock.json; };
in
clangStdenv.mkDerivation {
  pname = "termi";
  inherit version;

  src = lib.fileset.toSource {
    root = ../.;
    fileset = lib.fileset.unions [
      ../LICENSE
      ../VERSION
      ../build.mill
      ../termi/src
      ../termi/termi.terminfo
    ];
  };

  strictDeps = true;
  inherit (buildDeps) buildInputs env;
  nativeBuildInputs = buildDeps.nativeBuildInputs ++ [
    mill
    m2
    makeBinaryWrapper
  ];

  buildPhase = ''
    runHook preBuild
    mill --no-daemon termi.nativeLink
    runHook postBuild
  '';

  installPhase = ''
    runHook preInstall

    install -Dm644 LICENSE "$out/share/licenses/termi/LICENSE"
    install -Dm755 out/termi/nativeLink.dest/termi "$out/libexec/termi"
    cp -r out/termi/nativeLink.dest/terminfo "$out/share/terminfo"
    # Processes.bundledTerminfo resolves the directory next to /proc/self/exe.
    ln -s ../share/terminfo "$out/libexec/terminfo"
    makeBinaryWrapper "$out/libexec/termi" "$out/bin/termi" \
      --suffix PATH : "${lib.makeBinPath [ xdg-utils ]}"

    runHook postInstall
  '';

  doInstallCheck = true;
  installCheckPhase = ''
    runHook preInstallCheck
    test "$("$out/bin/termi" --version)" = "termi $version"
    "$out/bin/termi" -c /dev/null --check-config
    infocmp -A "$out/libexec/terminfo" -x termi > /dev/null
    runHook postInstallCheck
  '';

  meta = {
    description = "GPU-accelerated terminal for Wayland";
    mainProgram = "termi";
    platforms = [
      "x86_64-linux"
      "aarch64-linux"
    ];
  };
}
