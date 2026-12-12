# Preservation sweep receipts — 2026-12-06 / 2026-12-07

Standing: PARTIAL_ALIVE

*What ran, what is verified on a remote, and what remains local-only by a typed reason. The receipts
are the TSVs beside this file. A row counts only with its SHA on a remote (`VERIFIED`) or with its
typed reason; the earlier copies lived in `/tmp` and were one reboot from being unrecoverable.*

## Files

| file | rows | what |
|---|---|---|
| `2026-12-06-final-receipt.tsv` | 1131 | the 2026-12-05/06 sweeps: per repo — branch, status, HEAD, push result, note (460 distinct repos) |
| `2026-12-07-repo-census.tsv` | 469 | read-only: branch, dirty count, untracked count, commits ahead of upstream |
| `2026-12-07-unpushed-census.tsv` | 469 | read-only: commits reachable from HEAD and from no remote-tracking ref; remote owner; sweep class |
| `2026-12-07-preserve-receipt.tsv` | 14 | this pass: 9 pushes `VERIFIED` by `git ls-remote` (the ninth is a filtered copy), plus 5 typed residues |
| `2026-12-07-bundle-manifest.tsv` | 127 | the local bundle archive: repo, class, HEAD, file, bytes, sha256, verdict, proof |
| `2026-12-07-worktree-manifest.tsv` | 16 | the working-tree snapshots (12 taken, 1 with nothing to copy, 3 live-session repos skipped): repo, branch, HEAD, files copied, tar, sha256, verdict, proof |
| `identify_changes.sh`, `known-repos.txt` | 469 paths | one read-only pass per tick: census every repo, diff against the previous census, verify the worktree snapshots, read both heads. Writes only `/tmp/census-<stamp>.tsv` |
| `bundle_archive.py`, `filter_unpushed.py`, `worktree_snapshot.py`, `preserve_targets.py`, `secret_scan_unpushed.py` | — | the read-only census, the masked credential scan, the bundle archive, the plumbing filter and the worktree snapshot - each proves its own output |

## The 2026-12-07 pass

The earlier sweeps committed dirty trees and pushed what they committed. A clean tree whose earlier
commits had never reached a remote got no push from them. Census: 125 repos (backup and fixture dirs
excluded) hold commits that exist on no remote. 110 of them point at third-party or local-path
remotes; 12 distinct repos under `seanchatmangpt` did.

Pushed to a new branch `preserve/sweep-2026-12-07` on each repo's own origin — no force, hooks
honored, each verified with `git ls-remote`:

| repo | commits preserved | note |
|---|---|---|
| `chatmangpt/OSA` | 30 | detached HEAD |
| `chatmangpt/canopy` | 14 | detached HEAD |
| `star-toml-wasm` | 6 | largest blob 29 MB |
| `SREGym` | 3 | branch `sota-trial-runner` |
| `chatmangpt/BusinessOS` | 1 | |
| `java-maven-template/yawl` | 1 | detached HEAD |
| `srve/xaas-eec7556a-court` | 1 | `preserve/sweep-2026-12-07-eec7556a-court`; six test files absent from canonical xaas |
| `srve/xaas-tip-eec7556a` | 4 source files | `preserve/sweep-2026-12-07-tip-eec7556a`, commit `47fd8f0`: a plumbing commit of the two preserve commits minus `_mix_build_conncase/` (751 build-artifact files, a 116 MB NIF library) |

Guards before each push: the remote owner is `seanchatmangpt`; the sweep class is not SKIPPED,
orphan or owned-elsewhere; credential-shaped added lines were scanned with values masked. The only
hits were test-fixture passwords and env-var config reads.

## Typed residue — commits still on one disk

| repo | commits | reason |
|---|---|---|
| `open-ontologies` (full `main` HEAD) | 11 as written | unpushable as written: `c22a37dc` carries a 155.4 MB blob and `.ggen/keys/signing.key` is in 8 commit trees. A filtered copy of the same 11 commits is pushed (`preserve/2026-12-07-unpushed-filtered`, `1e6e640e`); see below |
| `chicago-tdd-tools` | 29 | pre-push gate red (3 red-TDD rig tests; terminal diagnosis 2026-12-06) |
| `sos` | 1 | pre-push full tier runs `cargo make pre-commit`; the Makefile has no such task (`Task "pre-commit" not found`, cargo-make exit 404) - the hook names a task the repo no longer defines |
| `knhk` | 1 | another session's active branch `fix/workspace-compilation-2026-12-06` |
| `srve/xaas-tip-eec7556a` (full HEAD) | 2 | build artifacts over the blob limit; its source is preserved as `47fd8f0` |
| 110 third-party / local-remote checkouts | — | origin is an upstream project or a local path: pushing there is not lawful; archived locally (below) |
| the whole machine | — | Time Machine's destination ("Backup Drive") is not attached: `tmutil latestbackup` fails to mount it and `diskutil list external physical` is empty. Every repo, bundle and snapshot named here is on this one disk |
| 57 repos with no origin at all | 13,419 | no remote exists to push to (`dfcm-autonomous` 13,147, `tai` 84, `dev/pnet` 57, `tai-surface` 18); archived locally (below). Creating private remotes is an operator decision |

## open-ontologies: a filtered copy pushed, the originals kept

`filter_unpushed.py` rebuilt the 11 remote-less commits with plumbing (`commit-tree` over each
commit's own tree minus two paths, original message bytes, author and dates) into one new ref and
proved it before writing: commit count, message bytes and metadata per commit, no dropped path in
any new tree, largest blob a push would upload 0.2 MiB (was 155.4), and `HEAD` versus the new tip
differing only by the dropped file. Dropped: `.ggen/keys/signing.key` and
`research/open-ontologies-program-integration/emitted/program-graph.ttl`.

Pushed as `preserve/2026-12-07-unpushed-filtered` (`1e6e640e`, `VERIFIED`). `main` is untouched and
still holds the original 11 commits locally.

Found while checking what the push would upload: the signing key is already in 53 commit trees that
sit on the fork's pushed branches (origin has 48). The key was revoked on 2026-09-24; removing it
from pushed history would take a rewrite and force pushes, which is an operator decision and is not
done here. The filtered push uploads no key.

The first dry run failed its own proof on every commit: `log --format=%B` adds a terminator newline,
and `commit-tree` stored it, so every rewrite had one newline too many. The script now copies the
message bytes from `cat-file commit`.

## Local bundle archive (later the same day)

A repo with no origin cannot be pushed anywhere, and a third-party origin must not be pushed to. For
every such repo `bundle_archive.py` writes one file under `~/preservation-bundles/2026-12-07/` and
proves it: 58 full bundles (no origin - cloned back, every ref fetched, HEAD and commit count
compared with the source), 49 segment bundles (has an origin - `git bundle verify`), 14 patch series
(shallow clones - reverse-apply checked against an index loaded from HEAD), and 6 already on a
remote. 127 repos, 2.7 GiB, 0 failed. It is on the same disk as the repos: it protects against repo
damage, not disk loss.

Two things the first archive run got wrong, both caught by its own proofs: a shallow clone cannot be
bundled standalone (cloning the bundle fails at the grafted parent), and "everything after the
shallow boundary" is not the local work (one repo produced a 586-commit series for a single local
commit).

## Uncommitted work: twelve repos, snapshotted

A bundle cannot hold what was never committed. Twelve quiet repos carried 2,797 staged or modified
files that their pre-commit hooks had refused (COMMIT-REFUSED above) or that sat in branches with no
commit yet; the only copy was the working tree.

`worktree_snapshot.py` copies exactly the files `git status` reports as changed into one tar.gz per
repo (with the status list and both patches), then reads every file back and compares its hash: 12
snapshots, 184 MiB, all hash-equal. `lith`, `zcode-cli` and `wasm4pm` are not snapshotted - live
sessions are editing them. Deleted files are not copied; their content is in `HEAD`.

The first proof read 11 symlinks in `erlmcp` as missing: `TarInfo.isfile()` is false for a symlink.
Symlinks are now compared by target. The second run skipped every untracked directory: porcelain
collapses `dir/` to one line, and the code took it for a nested repository.

`--verify` compares each snapshot with the working tree file by file (changed, vanished, new): a
status-line count cannot show staleness, because deletions and collapsed directories make it differ
from the file list. On the first verify a plain prefix glob matched `chatmangpt/yawlv6`'s tar for
`chatmangpt`; names are now matched exactly. All twelve snapshots read FRESH at the end of the day.

## Lessons this pass paid for

- A detached HEAD cannot `git push` bare; five of the twelve were detached court or scratch
  checkouts.
- Two sweeps committed a build directory into a court checkout (`_mix_build_conncase`, 751 files).
  explicit paths, never `git add -A`.
- zsh applies the `:r` modifier to `$sha:refs/...`; write `${sha}:refs/...`. The failed attempt was
  a error, not a refusal, and the receipt says so.
- `git push --dry-run` runs the pre-push hook: it is a real gate probe, not a free one.
- A clone from a bundle materialises heads and tags only; fetch `refs/*:refs/*` before comparing
  commit counts, or a repo with `refs/preserve/*` reads as a mismatch.

## Reproduction

```
python3 docs/jira/v26.12.6/sweep/preserve_targets.py \
    --repos <repo list, one path per line> \
    --receipt docs/jira/v26.12.6/sweep/2026-12-06-final-receipt.tsv \
    --out /tmp/preserve-targets.tsv                                        # read-only census
python3 docs/jira/v26.12.6/sweep/secret_scan_unpushed.py <repo> ...   # masked credential scan
git -C <repo> push --dry-run origin "${sha}:refs/heads/preserve/sweep-2026-12-07"
git -C <repo> push origin "${sha}:refs/heads/preserve/sweep-2026-12-07"
git -C <repo> ls-remote origin refs/heads/preserve/sweep-2026-12-07      # must print the pushed sha
```

## See Also

- `../deliverables/10-lith-errc-register.md`, `../deliverables/11-lith-errc-gap-list.md` (the lith
  lanes)
- fmam `ops/build-physics-lock.toml` O19 / O24 (attribution: owner is the pid's cwd)