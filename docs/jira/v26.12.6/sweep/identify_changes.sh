#!/usr/bin/env bash
# identify_changes.sh - one read-only pass over every known repo, for the "identify changes and
# finish" tick.
#
#   1. census: branch, dirty count, untracked count, commits ahead of upstream - for every path in
#      the repo list
#   2. diff against the newest earlier census in /tmp (what moved since the last pass)
#   3. verify the worktree snapshots against their working trees, file by file
#   4. read the heads this pass is responsible for, local against remote
#
# It writes only /tmp/census-<stamp>.tsv. It never commits, pushes or edits a repo.
#
# Usage: identify_changes.sh            (env: REPOS=list KNOWN=dir ARCHIVE=dir)
# Exit 0 always - a census reports; it does not gate. Exit 2 only when its inputs are missing.
set -u
HERE=$(cd "$(dirname "$0")" && pwd)
REPOS=${REPOS:-$HERE/known-repos.txt}
ARCHIVE=${ARCHIVE:-$HOME/preservation-bundles/2026-12-07}
[ -f "$REPOS" ] || { echo "BLOCKED: repo list missing: $REPOS"; exit 2; }

stamp=$(date +%Y%m%d-%H%M%S)
cur=/tmp/census-$stamp.tsv
: > "$cur"
n=0
while IFS= read -r r; do
  [ -z "$r" ] && continue
  case "$r" in \#*) continue ;; esac
  if [ ! -e "$r/.git" ]; then printf '%s\tNOGIT\t-\t-\t-\n' "$r" >> "$cur"; continue; fi
  d=$(git -C "$r" status --porcelain 2>/dev/null | wc -l | tr -d ' ')
  u=$(git -C "$r" status --porcelain 2>/dev/null | grep -c '^??')
  a=$(git -C "$r" rev-list --count '@{u}..HEAD' 2>/dev/null || echo no-upstream)
  b=$(git -C "$r" branch --show-current 2>/dev/null)
  printf '%s\t%s\t%s\t%s\t%s\n' "$r" "$b" "$d" "$u" "$a" >> "$cur"
  n=$((n + 1))
done < "$REPOS"
echo "census: $n repos -> $cur"

prev=$(ls -t /tmp/census-2*.tsv 2>/dev/null | grep -v "^$cur$" | head -1)
if [ -n "$prev" ]; then
  /usr/bin/python3 - "$prev" "$cur" <<'PY'
import csv, sys
def load(p): return {r[0]: r for r in csv.reader(open(p), delimiter="\t") if r}
a, b = load(sys.argv[1]), load(sys.argv[2])
ch = []
for p, r in b.items():
    o = a.get(p)
    if o is None: ch.append(("NEW", p, f"branch {r[1]} dirty {r[2]} ahead {r[4]}")); continue
    if (o[1], o[2], o[4]) != (r[1], r[2], r[4]):
        ch.append(("CHANGED", p, f"dirty {o[2]}->{r[2]} ahead {o[4]}->{r[4]} branch {o[1]}->{r[1]}"))
gone = [p for p in a if p not in b and p != ""]
print(f"moved since {sys.argv[1]}: {len(ch)} repo(s), {len(gone)} no longer in the list")
for x in ch[:25]: print("   ", " | ".join(x))
PY
else
  echo "no earlier census in /tmp to diff against"
fi

if [ -d "$ARCHIVE/worktrees" ]; then
  repos=()
  while IFS=$'\t' read -r repo _rest; do [ -n "$repo" ] && [ "$repo" != "repo" ] && repos+=(--repo "$repo"); done < <(awk -F'\t' '$11=="VERIFIED"' "$ARCHIVE/worktrees/MANIFEST.tsv")
  # zsh does not word-split a scalar; bash arrays above keep every path intact.
  /usr/bin/python3 "$HERE/worktree_snapshot.py" --verify --out "$ARCHIVE/worktrees" "${repos[@]}" 2>&1 | tail -1
fi

for spec in "ggen:$HOME/ggen:refs/heads/preserve/sweep-2026-12-06" "fmam:$HOME/fmam:refs/heads/main"; do
  name=${spec%%:*}; rest=${spec#*:}; dir=${rest%%:*}; ref=${rest#*:}
  # Full SHAs on both sides: the first run compared an 8-character local short SHA with a
  # 9-character remote one and reported a healthy repo as "DIFFERS".
  lf=$(git -C "$dir" rev-parse HEAD 2>/dev/null)
  rf=$(git -C "$dir" ls-remote origin "$ref" 2>/dev/null | cut -f1)
  dirty=$(git -C "$dir" status --porcelain 2>/dev/null | wc -l | tr -d ' ')
  [ -n "$lf" ] && [ "$lf" = "$rf" ] && v="on remote" || v="DIFFERS from remote (${rf:0:10})"
  echo "$name: HEAD ${lf:0:10} $v, dirty=$dirty"
done
echo "backup drive: external disks $(diskutil list external physical 2>/dev/null | grep -c 'Disk from' | tr -d ' '), $(tmutil latestbackup 2>&1 | tail -1 | cut -c1-44)"
ls /tmp/FMAM_STOP >/dev/null 2>&1 && echo "converge guard: /tmp/FMAM_STOP present" || echo "converge guard: active (no /tmp/FMAM_STOP)"
