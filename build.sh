#!/bin/zsh
# Tests and builds Plugin Studio for Mac: release/apps.noindex/aivrelon Plugin Studio.app and release/plugin-studio-mac.dmg
set -euo pipefail
ROOT="${0:A:h}"
# Tools of this folder, then of aivrelon beside it, then those installed on this Mac.
for tools in "$ROOT/.tools" "$ROOT/../aivrelon/.tools"; do
  if [[ -d "$tools/jdk25" && -x "$tools/scala-cli" ]]; then export JAVA_HOME="$tools/jdk25/Contents/Home"; SCALA_CLI="$tools/scala-cli"; break; fi
done
[[ -n "${SCALA_CLI:-}" ]] || SCALA_CLI="$(command -v scala-cli)" || { echo "Install scala-cli first: https://scala-cli.virtuslab.org/install"; exit 1; }
export JAVA_HOME="${JAVA_HOME:-$(/usr/libexec/java_home -v 25)}"
export PATH="$JAVA_HOME/bin:$PATH"
cd "$ROOT"
FX=(--dep org.openjfx:javafx-controls:27.0.1.1,classifier=mac-aarch64)
NAME="aivrelon Plugin Studio"

if [[ "${1:-}" == "run" ]]; then exec "$SCALA_CLI" run . --jvm system --server=false $FX; fi
"$SCALA_CLI" test . --jvm system --server=false $FX
STAGE="$(mktemp -d)"
trap 'rm -rf "$STAGE"' EXIT
mkdir -p "$STAGE/input" "$STAGE/disk" release/apps.noindex
"$SCALA_CLI" --power package . --assembly --jvm system --server=false $FX -o "$STAGE/input/studio.jar" --force
jpackage --type app-image --name "$NAME" --app-version "${STUDIO_VERSION:-1.0.0}" --icon native/icon.icns --dest "$STAGE" \
  --input "$STAGE/input" --main-jar studio.jar --main-class studio.Main --mac-package-identifier aivrelon.plugin.studio \
  --add-modules java.desktop,java.logging,java.prefs,java.management,jdk.unsupported,jdk.compiler --java-options '--enable-native-access=ALL-UNNAMED'
codesign --force --deep --sign - "$STAGE/$NAME.app"
codesign --verify --deep --strict "$STAGE/$NAME.app"
ditto "$STAGE/$NAME.app" "$STAGE/disk/$NAME.app"
ln -s /Applications "$STAGE/disk/Applications"
hdiutil create -quiet -volname "$NAME" -srcfolder "$STAGE/disk" -fs HFS+ -format ULMO -ov release/plugin-studio-mac.dmg
rm -rf "release/apps.noindex/$NAME.app"
mv "$STAGE/$NAME.app" "release/apps.noindex/$NAME.app"
echo "Built: $ROOT/release/plugin-studio-mac.dmg"
