#!/bin/zsh
# Copies the plugin format, the checks, the look and the examples from aivrelon, so both programs always agree.
# Usage: ./sync.sh [--remove-examples] [path to the aivrelon folder]     ./sync.sh --check [path]
# The commit of aivrelon that the files came from is written into ide-revision, and GitHub compares them with that one
# before it builds anything. Files that no commit has are copied too, for a try, but GitHub refuses them.
# --remove-examples agrees that an example, or a file of one, which aivrelon does not have any more goes away here too.
# --check changes nothing: 0 means the same files from the very commit in ide-revision, 1 means different files, another
# commit or none, 2 means that it could not compare.
# A run that was killed leaves its journal in .sync-*; the next one first puts back what was there before it.
set -euo pipefail
ROOT="${0:A:h}"
REMOVE=0; [[ "${1:-}" == "--remove-examples" ]] && { REMOVE=1; shift; }
CHECK=0; [[ "${1:-}" == "--check" ]] && { CHECK=1; shift; }
FROM="${1:-$ROOT/../aivrelon}"
# Only what Studio needs. Nothing here may depend on the languages of aivrelon: they bring the compiler of Kotlin with them.
SHARED=(AiAccess BuildAndThemes CommandLine JetBrainsImport JsonContracts Lines LocalAI MacAccessibility Models Packages PluginBuild PluginCheck
  PluginDelivery PluginFiles PluginFormat PluginManifest PluginPanel PluginRepositories PluginScript PluginScripts PluginShortcut PluginSource PluginStore
  PluginTry Problems Processes Services Snippets Theme Threads Ui Waiting WindowSize)

fail() { print -u2 -- "$1"; exit 2; }

# Puts back what the run in this folder had moved away. Every part was written into the journal before it was touched, and
# what lies on the disk tells how far it came: a move on one disk is done or not done. LOST names what could not return.
restore() {
  local from="$1" line part new
  LOST=()
  new="$(mktemp -d "$from/new-XXXXXX")" || { LOST=("${(@f)$(<"$from/journal")}"); return 0; }
  for line in "${(@f)$(<"$from/journal")}"; do
    part="${line#* }"
    [[ -n "$part" ]] && [[ "$line" == "absent "* || -e "$from/old/$part" ]] || continue
    # Aside instead of away: a folder that cannot be removed can still be moved.
    if [[ -e "$ROOT/$part" ]] && ! mv "$ROOT/$part" "$new/${part//\//-}"; then LOST+=("$part"); continue; fi
    if [[ -e "$from/old/$part" ]] && ! mv "$from/old/$part" "$ROOT/$part"; then LOST+=("$part"); fi
  done
}

# One run at a time, also while an earlier one is put back. The system lets go of the lock when its program ends.
zmodload zsh/system || fail "Nothing was changed: this zsh cannot lock a file."
[[ -e "$ROOT/.sync-lock" ]] || : >> "$ROOT/.sync-lock" || fail "Nothing was changed: the lock could not be made."
zsystem flock -t 0 "$ROOT/.sync-lock" 2>/dev/null || fail "Another ./sync.sh is running. Wait for its end."

for earlier in "$ROOT"/.sync-*(N/); do
  if [[ -s "$earlier/journal" ]]; then
    (( ! CHECK )) || { print -u2 "An earlier ./sync.sh was interrupted, so the files may not fit together: run ./sync.sh"; exit 1; }
    restore "$earlier"
    (( ${#LOST} == 0 )) || fail "An earlier run was interrupted, and these parts could not be put back: $LOST. Their old copies are in $earlier/old"
    print -u2 "An earlier run was interrupted. What was there before it is back."
  fi
  (( CHECK )) || rm -rf "$earlier" || print -u2 "An unneeded copy stayed in $earlier"
done

# Everything is looked for before anything changes.
missing=()
for name in $SHARED; do [[ -s "$FROM/src/forge/$name.scala" ]] || missing+=("src/forge/$name.scala"); done
for file in plugin-kit/{plugin.json,plugin.schema.json,AGENTS.md,CLAUDE.md,PORTING.md} src/aivrelon/plugin/Plugin.scala resources/styles.css; do
  [[ -s "$FROM/$file" ]] || missing+=("$file")
done
examples=("$FROM"/examples/plugins/*(N/))
(( ${#examples} )) || missing+=("examples/plugins")
for dir in $examples; do
  name="examples/plugins/${dir:t}"
  [[ -s "$dir/plugin.json" ]] || { missing+=("$name/plugin.json"); continue; }
  # The program that the example starts, or the sources that its jar is built from.
  main="$(sed -nE 's/.*"main"[[:space:]]*:[[:space:]]*"([^"]+)".*/\1/p' "$dir/plugin.json" | head -1)"
  jar="$(sed -nE 's/.*"jar"[[:space:]]*:[[:space:]]*"([^"]+)".*/\1/p' "$dir/plugin.json" | head -1)"
  if [[ -n "$jar" ]]; then
    sources=("$dir"/src/**/*.java(N.L+0))
    [[ -s "$dir/$jar" ]] || (( ${#sources} )) || missing+=("$name/$jar or its sources")
  elif [[ -n "$main" && ! -s "$dir/$main" ]]; then missing+=("$name/$main"); fi
done
# An example or a file of it that Studio has goes away only when somebody says so: a half-made source looks the same.
if (( ! CHECK && ! REMOVE )); then
  for dir in "$ROOT"/resources/examples/*(N/); do
    if [[ ! -d "$FROM/examples/plugins/${dir:t}" ]]; then missing+=("examples/plugins/${dir:t} (--remove-examples if that is meant)"); continue; fi
    for file in "$dir"/**/*(ND.); do
      [[ "${file:t}" != .DS_Store ]] || continue
      name="examples/plugins/${file#$ROOT/resources/examples/}"
      [[ -e "$FROM/$name" ]] || missing+=("$name (--remove-examples if that is meant)")
    done
  done
fi
# The commit that holds all these files, or a word when there is none.
revision() {
  local commit top changed
  if ! commit="$(git -C "$FROM" rev-parse HEAD 2>/dev/null)" || ! top="$(git -C "$FROM" rev-parse --show-toplevel 2>/dev/null)" || [[ ! "$top" -ef "$FROM" ]]; then print unknown
  elif ! changed="$(git -C "$FROM" status --porcelain -- src/forge src/aivrelon/plugin plugin-kit examples/plugins resources/styles.css 2>/dev/null)" || [[ -n "$changed" ]]; then print uncommitted
  else print -r -- "$commit"; fi
}
SOURCE="$(revision)"
# Git knows which files belong there.
if tracked="$(git -C "$FROM" ls-files -- examples/plugins plugin-kit src/aivrelon/plugin 2>/dev/null)" && [[ -n "$tracked" ]]; then
  for file in ${(f)tracked}; do [[ -e "$FROM/$file" ]] || missing+=("$file"); done
fi
missing=(${(u)missing})
(( ${#missing} == 0 )) || fail "Nothing was changed. $FROM has no:
${(F)missing/#/  }"

# The copy is made aside, on the same disk, and takes the place of the old one only when it is complete.
TO="$(mktemp -d "$ROOT/.sync-XXXXXX")" || exit 2
# A flag and not "trap - EXIT": inside a function zsh takes that for the trap of the function.
KEEP=0
trap '(( KEEP )) || rm -rf "$TO"' EXIT
PARTS=(shared/forge shared/aivrelon resources/kit resources/examples resources/styles.css resources/files.txt)
copy() { cp -R "$@" || fail "Nothing was changed: the copy could not be made."; }
mkdir -p "$TO/shared/forge" "$TO/shared/aivrelon" "$TO/resources/kit" "$TO/resources/examples" "$TO/old" || fail "Nothing was changed: the copy could not be made."
for name in $SHARED; do copy "$FROM/src/forge/$name.scala" "$TO/shared/forge/"; done
copy "$FROM/src/aivrelon/plugin" "$TO/shared/aivrelon/"
copy "$FROM"/plugin-kit/* "$TO/resources/kit/"
for dir in $examples; do copy "$dir" "$TO/resources/examples/"; done
copy "$FROM/resources/styles.css" "$TO/resources/styles.css"
find "$TO" -name .DS_Store -delete || fail "Nothing was changed: the copy could not be made."
(cd "$TO/resources" && find kit examples -type f ! -name '.*' | LC_ALL=C sort > files.txt) || fail "Nothing was changed: the list of files could not be made."

if (( CHECK )); then
  same=1
  for part in $PARTS; do
    code=0
    diff -r -x .DS_Store "$TO/$part" "$ROOT/$part" || code=$?
    (( code <= 1 )) || fail "Could not compare $part."
    (( code == 0 )) || same=0
  done
  pinned="$(cat "$ROOT/ide-revision" 2>/dev/null)" || pinned=""
  if [[ ! "$pinned" =~ '^[0-9a-f]{40}$' ]]; then print -u2 "ide-revision names no commit of aivrelon: commit there and run ./sync.sh"; same=0
  elif [[ "$SOURCE" != "$pinned" ]]; then print -u2 "These files are said to come from $pinned, and $FROM is at: $SOURCE"; same=0; fi
  [[ "$(revision)" == "$SOURCE" ]] || fail "$FROM changed while it was being compared. Run this again."
  (( same )) || { print -u2 "Different from $FROM: run ./sync.sh"; exit 1; }
  echo "Same as aivrelon"
else
  # The files and the commit that they are said to come from take their places together.
  [[ "$(revision)" == "$SOURCE" ]] || fail "Nothing was changed: $FROM changed while it was being copied. Run this again."
  print -r -- "$SOURCE" > "$TO/ide-revision" || fail "Nothing was changed: the copy could not be made."
  PARTS+=(ide-revision)
  # The old parts wait in the copy until every new one is in its place.
  back() {
    KEEP=1
    trap '' INT TERM HUP
    if [[ -s "$TO/journal" ]]; then restore "$TO"; else LOST=(); fi
    (( ${#LOST} == 0 )) || fail "$1 These parts could not be put back: $LOST. Their old copies are in $TO/old"
    # Nothing is left to put back, whatever becomes of the folder.
    rm -f "$TO/journal"
    rm -rf "$TO" || print -u2 "An unneeded copy stayed in $TO"
    fail "Nothing was changed: $1"
  }
  trap 'back "it was interrupted."' INT TERM HUP
  for part in $PARTS; do
    mkdir -p "$ROOT/${part:h}" "$TO/old/${part:h}" || back "a folder could not be made."
    if [[ -e "$ROOT/$part" ]]; then state=there; else state=absent; fi
    print -r -- "$state $part" >> "$TO/journal" || back "the journal could not be written."
    if [[ -e "$ROOT/$part" ]]; then mv "$ROOT/$part" "$TO/old/$part" || back "$part could not be moved."; fi
    mv "$TO/$part" "$ROOT/$part" || back "$part could not be replaced."
  done
  # From here on the new files count.
  rm -f "$TO/journal" || back "the journal could not be closed."
  trap - INT TERM HUP
  case "$SOURCE" in
    unknown) print -u2 "This is not the folder of a Git repository, so GitHub will refuse these files.";;
    uncommitted) print -u2 "Some of these files are not committed in aivrelon yet: commit them there and run this again.";;
  esac
  echo "Copied from $FROM"
fi
