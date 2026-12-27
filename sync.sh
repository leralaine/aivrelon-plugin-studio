#!/bin/zsh
# Copies the plugin format, the checks, the look and the examples from aivrelon, so both programs always agree.
# Usage: ./sync.sh [path to the aivrelon folder]     ./sync.sh --check [path]
set -euo pipefail
ROOT="${0:A:h}"
CHECK=0; [[ "${1:-}" == "--check" ]] && { CHECK=1; shift; }
FROM="${1:-$ROOT/../aivrelon}"
TO="$ROOT"; (( CHECK )) && TO="$(mktemp -d)"
SHARED=(AiAccess AppMenu BuildAndThemes CodeServer CSharp EditorIntelligence JetBrainsImport JsonContracts Launch LocalAI Models PluginBuild PluginCheck PluginCommands PluginFormat PluginManifest
  PluginPage PluginPanel PluginScript PluginScripts PluginStore PluginTry Services Snippets Theme Ui UiText KotlinHome Lines PluginSource PluginRepositories Problems Waiting Lexer MacAccessibility)
rm -rf "$TO/shared/forge" "$TO/shared/aivrelon" "$TO/resources/kit" "$TO/resources/examples"
mkdir -p "$TO/shared/forge" "$TO/resources/kit" "$TO/resources/examples"
for name in $SHARED; do cp "$FROM/src/forge/$name.scala" "$TO/shared/forge/"; done
mkdir -p "$TO/shared/aivrelon" && cp -R "$FROM/src/aivrelon/plugin" "$TO/shared/aivrelon/"
cp "$FROM"/plugin-kit/* "$TO/resources/kit/"
for dir in "$FROM"/examples/plugins/*(/); do cp -R "$dir" "$TO/resources/examples/"; done
cp "$FROM/resources/styles.css" "$TO/resources/styles.css"
(cd "$TO/resources" && find kit examples -type f ! -name '.*' | LC_ALL=C sort > files.txt)
if (( CHECK )); then
  diff -r "$TO/shared" "$ROOT/shared" && diff -r "$TO/resources/kit" "$ROOT/resources/kit" && diff -r "$TO/resources/examples" "$ROOT/resources/examples" \
    && diff "$TO/resources/styles.css" "$ROOT/resources/styles.css" && diff "$TO/resources/files.txt" "$ROOT/resources/files.txt" && echo "Same as aivrelon"
else echo "Copied from $FROM"; fi
