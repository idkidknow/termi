{
  mill,
  jdk25_headless,
  fetchurl,
  stdenv,
}:
let
  source =
    {
      x86_64-linux = {
        arch = "amd64";
        hash = "sha256-QCLkY9aHkdtiu7gVUQ+RV15EUHiDupYqa9fAMFw2dGI=";
      };
      aarch64-linux = {
        arch = "aarch64";
        hash = "sha256-bx6fdIToVjXjf+TBEE62iPR4bXANCv+2yu6h2lTq00c=";
      };
    }
    .${stdenv.hostPlatform.system};
  dist = "mill-dist-native-linux-${source.arch}";
in
# The launcher and Maven lock must match build.mill, independently of nixpkgs updates.
(mill.override { jre = jdk25_headless; }).overrideAttrs (
  final: _: {
    version = "1.4.0";
    src = fetchurl {
      url = "https://repo1.maven.org/maven2/com/lihaoyi/${dist}/${final.version}/${dist}-${final.version}.exe";
      inherit (source) hash;
    };
  }
)
