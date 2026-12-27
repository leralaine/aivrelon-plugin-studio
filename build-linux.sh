#!/bin/bash
# Tests and builds Plugin Studio for Linux: an archive, and a package on Arch.
set -euo pipefail
cd "$(dirname "$(readlink -f "$0")")"
command -v scala-cli >/dev/null || { echo "Install scala-cli first: https://scala-cli.virtuslab.org/install"; exit 1; }
FX=(--dep org.openjfx:javafx-controls:27.0.1.1,classifier=linux --dep org.openjfx:javafx-graphics:27.0.1.1,classifier=linux --dep org.openjfx:javafx-base:27.0.1.1,classifier=linux)
if [[ "${1:-}" == "run" ]]; then exec scala-cli run . --jvm system --server=false "${FX[@]}"; fi
[[ -x "${JAVA_HOME:-}/bin/jpackage" ]] || { echo "Set JAVA_HOME to a full JDK 25"; exit 1; }
export PATH="$JAVA_HOME/bin:$PATH"
VERSION="${STUDIO_VERSION:-1.0.0}"
screen=()
if [[ -z "${DISPLAY:-}" ]]; then command -v xvfb-run >/dev/null || { echo "Install xorg-server-xvfb"; exit 1; }; screen=(xvfb-run -a); fi

"${screen[@]}" scala-cli test . --jvm system --server=false "${FX[@]}"
rm -rf release
mkdir -p release/input
scala-cli --power package . --assembly --jvm system --server=false "${FX[@]}" -o release/input/studio.jar --force
jpackage --type app-image --name aivrelon-plugin-studio --app-version "$VERSION" --icon resources/icon.png --dest release --input release/input \
  --main-jar studio.jar --main-class studio.Main --add-modules java.desktop,java.logging,java.prefs,java.management,jdk.unsupported,jdk.compiler \
  --java-options '--enable-native-access=ALL-UNNAMED'
tar -C release -czf "release/aivrelon-plugin-studio-$VERSION-linux-x86_64.tar.gz" aivrelon-plugin-studio

if command -v makepkg >/dev/null; then
  mkdir -p release/package
  cp packaging/PKGBUILD packaging/aivrelon-plugin-studio.desktop resources/icon.png release/package/
  cp -a release/aivrelon-plugin-studio release/package/app
  (cd release/package && STUDIO_VERSION="$VERSION" PKGDEST="$PWD/.." makepkg --force --nodeps)
fi
