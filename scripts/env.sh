# Source this file (bash) to use the project-local egg repository:
#
#   . scripts/env.sh
#
# Eggs are installed into .chicken/eggs-<binary version>, so nothing is written to the
# (read-only) Guix store or to the user's home.

CHIP8_ROOT="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
export CHIP8_ROOT

# Remember the repository path set by the environment (e.g. by Guix) only
# once, so sourcing this file more than once does not keep growing it.
if [ -z "${CHIP8_ORIG_REPOSITORY_PATH+set}" ]; then
  export CHIP8_ORIG_REPOSITORY_PATH="${CHICKEN_REPOSITORY_PATH:-}"
fi

# Built-in repository of the chicken in PATH: holds the core modules
# (chicken.base, srfi-4, ...) and must stay in the search path.  Its last
# component is CHICKEN's binary version (11 for CHICKEN 5, 12 for CHICKEN 6).
CHIP8_CHICKEN_CORE_REPO="$(env -u CHICKEN_REPOSITORY_PATH -u CHICKEN_INSTALL_REPOSITORY chicken-install -repository)"
CHIP8_CHICKEN_CORE_REPO="${CHIP8_CHICKEN_CORE_REPO%/}"
CHIP8_CHICKEN_BINVER="${CHIP8_CHICKEN_CORE_REPO##*/}"

if [ "$CHIP8_CHICKEN_BINVER" != 11 ]; then
  echo "warning: the chicken in PATH is not CHICKEN 5 (binary version $CHIP8_CHICKEN_BINVER);" >&2
  echo "         enter the environment with: guix shell -m manifest.scm" >&2
fi

# One egg directory per binary version: eggs built by CHICKEN 6 cannot be
# loaded by CHICKEN 5 and vice versa.
export CHICKEN_INSTALL_REPOSITORY="$CHIP8_ROOT/.chicken/eggs-$CHIP8_CHICKEN_BINVER"
CHICKEN_REPOSITORY_PATH="$CHICKEN_INSTALL_REPOSITORY"

# Keep the inherited entries, except egg repositories of a different CHICKEN
# version (e.g. .../chicken/12 from a CHICKEN 6 in the user profile).
IFS=: read -r -a CHIP8_ENTRIES <<< "$CHIP8_ORIG_REPOSITORY_PATH"
for CHIP8_ENTRY in "${CHIP8_ENTRIES[@]}"; do
  CHIP8_ENTRY="${CHIP8_ENTRY%/}"
  case "$CHIP8_ENTRY" in
    "") continue ;;
    */chicken/[0-9]*)
      [ "${CHIP8_ENTRY##*/}" = "$CHIP8_CHICKEN_BINVER" ] || continue ;;
  esac
  CHICKEN_REPOSITORY_PATH="$CHICKEN_REPOSITORY_PATH:$CHIP8_ENTRY"
done
unset CHIP8_ENTRIES CHIP8_ENTRY

export CHICKEN_REPOSITORY_PATH="$CHICKEN_REPOSITORY_PATH:$CHIP8_CHICKEN_CORE_REPO"

mkdir -p "$CHICKEN_INSTALL_REPOSITORY"
