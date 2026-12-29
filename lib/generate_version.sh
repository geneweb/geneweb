set -eu
FILE="$1"
PROFILE="${2:-}"

patch_file () {
  if [ -n "${2:-}" ]; then
    escaped="$(echo "$2" | sed -e 's/[\/&]/\\&/g')"
    sed -e "s/let $1 = \".*\"/let $1 = \"$escaped\"/"
  else
    sed -e "s/let $1 = \"%.*%\"/let $1 = \"\"/"
  fi
}

VER_SHORT=$(sed -n 's/^let ver = "\(.*\)"$/\1/p' "$FILE")
VER=$(git describe --tags --long --always --dirty --abbrev=7 2>/dev/null | sed -e 's/^v//' -e 's/-0-g[0-9a-f]*$//' || echo "")
SOURCE=$(git remote get-url origin 2>/dev/null | sed -n 's|^.*github.com[:/]\([^/]\+/[^/.]\+\)\(\.git\)\?$|\1|p' || echo "")
SOURCE=${SOURCE:-geneweb/geneweb}
BRANCH=$(git symbolic-ref --quiet --short HEAD 2>/dev/null || git branch -r --contains HEAD 2>/dev/null | head -n1 | tr -d ' ' || echo "")
COMMIT_ID=$(git rev-parse --short HEAD 2>/dev/null || echo "")
COMMIT_DATE=$(git show -s --date=short --pretty=format:'%cd' 2>/dev/null || echo "")
COMPIL_DATE=$(date +'%Y-%m-%d')

cat "$FILE" \
  | patch_file "ver_short" "$VER_SHORT" \
  | patch_file "ver" "$VER" \
  | patch_file "src" "$SOURCE" \
  | patch_file "branch" "$BRANCH" \
  | patch_file "commit_id" "$COMMIT_ID" \
  | patch_file "commit_date" "$COMMIT_DATE" \
  | patch_file "compil_date" "$COMPIL_DATE" \
  | patch_file "profile" "$PROFILE"
