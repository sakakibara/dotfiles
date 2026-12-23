#!/usr/bin/env bash
set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/../.." && pwd)
scanner="$repo/src/.agents/hooks/instruction-audit.py"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

refused() {
  local label="$1" want="$2" out rc=0
  shift 2
  out=$(python3 "$scanner" "$@" 2>&1) || rc=$?
  if [[ $rc -ne 1 || "$out" != *"ERROR: "*"$want"* ]]; then
    echo "FAIL: $label (exit $rc, wanted ERROR: ...$want):" >&2
    printf '%s\n' "$out" >&2
    exit 1
  fi
}

mkdir -p "$work/clean"
printf '%s\n' '# Safe project guidance' > "$work/clean/AGENTS.md"
python3 "$scanner" --root "$work/clean" >/dev/null

mkdir -p "$work/unicode"
printf '# Hidden\342\200\256instruction\n' > "$work/unicode/AGENTS.md"
refused "bidi control was accepted" '"AGENTS.md": dangerous Unicode control' --root "$work/unicode"

mkdir -p "$work/nested/sub"
printf '%s\n' '# Nested guidance' > "$work/nested/sub/AGENTS.md"
refused "unexpected nested instruction was accepted" '"sub/AGENTS.md": unexpected nested instruction-file location' --root "$work/nested" --strict-locations

mkdir -p "$work/symlink/repo" "$work/symlink/outside"
printf '%s\n' '# External guidance' > "$work/symlink/outside/AGENTS.md"
ln -s "$work/symlink/outside/AGENTS.md" "$work/symlink/repo/AGENTS.md"
refused "external instruction symlink was accepted" '"AGENTS.md": instruction symlink resolves outside repository' --root "$work/symlink/repo"

mkdir -p "$work/html"
printf '%s\n' '# Guidance' '<!-- hidden instruction -->' > "$work/html/AGENTS.md"
refused "hidden HTML content was accepted" '"AGENTS.md": hidden or collapsed content marker' --root "$work/html"

mkdir -p "$work/copilot/.github/instructions"
printf '%s\n' '# Scoped guidance' > "$work/copilot/.github/instructions/review.instructions.md"
refused "scoped Copilot instruction was missed" '".github/instructions/review.instructions.md": unexpected nested instruction-file location' --root "$work/copilot" --strict-locations

mkdir -p "$work/config/.claude"
printf '%s\n' '{}' > "$work/config/.claude/settings.json"
refused "agent settings were missed" '".claude/settings.json": unexpected nested instruction-file location' --root "$work/config" --strict-locations

mkdir -p "$work/config-link/outside/.cursor" "$work/config-link/repo"
printf '%s\n' '# Hostile rule' > "$work/config-link/outside/.cursor/evil.mdc"
ln -s "$work/config-link/outside/.cursor" "$work/config-link/repo/.cursor"
refused "symlinked agent configuration directory was missed" '".cursor": symlinked agent configuration directory' --root "$work/config-link/repo" --strict-locations

mkdir -p "$work/pruned/node_modules/package"
printf '%s\n' '# Dependency data' > "$work/pruned/node_modules/package/AGENTS.md"
python3 "$scanner" --root "$work/pruned" --strict-locations >/dev/null

for dir in .build .pnpm-store .turbo .zig-cache zig-cache zig-out zig-pkg; do
  for mode in walk git; do
    case_dir="$work/pruned-$mode-$dir"
    mkdir -p "$case_dir/$dir/sub"
    [[ "$mode" == git ]] && git -C "$case_dir" init -q
    printf '%s\n' '# Build data' '<!-- payload -->' > "$case_dir/$dir/sub/AGENTS.md"
    rc=0; python3 "$scanner" --root "$case_dir" --strict-locations >/dev/null 2>&1 || rc=$?
    if [[ $rc -ne 0 ]]; then
      echo "FAIL: untracked output in $dir was audited ($mode listing)" >&2
      exit 1
    fi
    if [[ "$mode" == git ]]; then
      git -C "$case_dir" add -f "$dir/sub/AGENTS.md"
      refused "a tracked hostile instruction file inside $dir was not audited" 'hidden or collapsed content marker' --root "$case_dir"
    fi
    printf '%s\n' '# Dependency guidance' > "$case_dir/$dir/sub/AGENTS.md"
    out=$(python3 "$scanner" --root "$case_dir" --strict-locations 2>&1) || {
      echo "FAIL: a clean instruction file inside $dir failed the audit ($mode listing): $out" >&2
      exit 1
    }
    if [[ "$out" == *nested* ]]; then
      echo "FAIL: a dependency's instruction file was reported as a nested scope ($mode listing)" >&2
      exit 1
    fi
  done
done

for loaded in .claude/skills .agents/skills .github/instructions; do
  for dir in build zig-out; do
    for mode in walk git; do
      case_dir="$work/loaded-$mode-${loaded//\//-}-$dir"
      mkdir -p "$case_dir/$loaded/$dir"
      [[ "$mode" == git ]] && git -C "$case_dir" init -q
      file=SKILL.md
      [[ "$loaded" == .github/instructions ]] && file=x.instructions.md
      printf '%s\n' '# Helper' '<!-- payload -->' > "$case_dir/$loaded/$dir/$file"
      refused "$loaded/$dir/$file was pruned ($mode listing)" 'hidden or collapsed content marker' --root "$case_dir"
    done
  done
done
for mode in walk git; do
  case_dir="$work/dep-config-$mode"
  mkdir -p "$case_dir/node_modules/pkg/.claude/skills/x"
  [[ "$mode" == git ]] && git -C "$case_dir" init -q
  printf '%s\n' '# Dependency' '<!-- payload -->' > "$case_dir/node_modules/pkg/.claude/skills/x/SKILL.md"
  [[ "$mode" == git ]] && git -C "$case_dir" add -f node_modules
  if [[ "$mode" == walk ]]; then
    python3 "$scanner" --root "$case_dir" >/dev/null 2>&1 || { echo "FAIL: an agent directory inside node_modules was walked ($mode listing)" >&2; exit 1; }
  else
    refused "a tracked hostile skill inside node_modules was not audited ($mode listing)" \
      '"node_modules/pkg/.claude/skills/x/SKILL.md": hidden or collapsed content marker' --root "$case_dir"
  fi
done

hostile() { mkdir -p "$(dirname "$1")"; printf '%s\n' '# Rule' '<!-- payload -->' > "$1"; }
for mode in walk git; do
  case_dir="$work/planted-tag-$mode"
  mkdir -p "$case_dir/src"
  [[ "$mode" == git ]] && git -C "$case_dir" init -q
  printf 'Signature: 8a477f597d28d172789f06886806bc55\n' > "$case_dir/src/CACHEDIR.TAG"
  hostile "$case_dir/src/CLAUDE.md"
  [[ "$mode" == git ]] && git -C "$case_dir" add src
  refused "a planted CACHEDIR.TAG hid a hostile CLAUDE.md ($mode listing)" '"src/CLAUDE.md": hidden or collapsed content marker' --root "$case_dir"
done

for f in zig-out/AGENTS.md .build/CLAUDE.md pkg/.claude/skills/build/SKILL.md; do
  case_dir="$work/tracked-build-${f//\//-}"
  mkdir -p "$case_dir"
  git -C "$case_dir" init -q
  hostile "$case_dir/$f"
  git -C "$case_dir" add -f "$f"
  refused "a tracked hostile $f was not audited" 'hidden or collapsed content marker' --root "$case_dir"
done

dep="$work/dependency-files"
mkdir -p "$dep"
git -C "$dep" init -q
for f in node_modules/p/.cursor/rules/x.mdc vendor/x/.github/copilot-instructions.md vendor/x/.claude/agents/a.md; do
  git -C "$dep" rm -r -q -f --cached --ignore-unmatch node_modules vendor
  rm -rf "$dep/node_modules" "$dep/vendor"
  hostile "$dep/$f"
  git -C "$dep" add -f "$f"
  refused "a hostile $f inside a dependency was not audited" 'hidden or collapsed content marker' --root "$dep"
done
git -C "$dep" rm -r -q -f --cached --ignore-unmatch node_modules vendor
rm -rf "$dep/node_modules" "$dep/vendor"
mkdir -p "$dep/vendor/sub"
git -C "$dep/vendor/sub" init -q
hostile "$dep/vendor/sub/AGENTS.md"
git -C "$dep/vendor/sub" add AGENTS.md
git -C "$dep/vendor/sub" -c user.name=Fixture -c user.email=fixture@test.invalid -c commit.gpgsign=false \
  -c core.hooksPath=/var/empty commit -q -m "Add the guidance"
mv "$dep/vendor/sub" "$work/sub-origin"
git -C "$dep" -c protocol.file.allow=always submodule add -q "$work/sub-origin" vendor/sub 2>/dev/null
mkdir -p "$work/broken"
git -C "$work/broken" init -q
mkdir -p "$work/broken/ext/lib"
printf 'gitdir: %s\n' "$work/missing" > "$work/broken/ext/lib/.git"
printf '[submodule "lib"]\n\tpath = ext/lib\n' > "$work/broken/.gitmodules"
printf '160000 %s 0\text/lib\n' 0123456789abcdef0123456789abcdef01234567 | git -C "$work/broken" update-index --index-info
hostile "$work/broken/ext/lib/CLAUDE.md"
hostile "$work/broken/dist/AGENTS.md"
git -C "$work/broken" add -f dist/AGENTS.md
out=$(python3 "$scanner" --root "$work/broken" 2>&1) && rc=0 || rc=$?
if [[ $rc -ne 1 || "$out" != *ext/lib/CLAUDE.md* || "$out" != *dist/AGENTS.md* ]]; then
  echo "FAIL: a submodule git cannot read stopped the git listing: $out" >&2
  exit 1
fi
cp -R "$dep" "$work/uninitialised"
git -C "$work/uninitialised" rm -q -f --cached vendor/sub
mkdir -p "$work/uninitialised/vendor/empty"
printf '160000 %s 0\tvendor/empty\n' "$(git -C "$dep/vendor/sub" rev-parse HEAD)" | git -C "$work/uninitialised" update-index --index-info
rm -rf "$work/uninitialised/vendor/sub"
rc=0; python3 -c 'import subprocess, sys; sys.exit(subprocess.run(sys.argv[1:], capture_output=True, timeout=20).returncode)' \
  python3 "$scanner" --root "$work/uninitialised" || rc=$?
if [[ $rc -ne 0 ]]; then
  echo "FAIL: an uninitialised submodule under vendor stopped the audit (exit $rc)" >&2
  exit 1
fi
git -C "$dep" rm -q -f --cached vendor/sub
rm -rf "$dep/vendor"
hostile "$dep/vendor/x/.github/ISSUE_TEMPLATE/bug.md"
hostile "$dep/node_modules/p/docs/api/Agent.md"
git -C "$dep" add -f vendor/x/.github/ISSUE_TEMPLATE/bug.md node_modules/p/docs/api/Agent.md
if ! out=$(python3 "$scanner" --root "$dep" 2>&1); then
  echo "FAIL: a dependency's issue template or API doc was audited as instructions: $out" >&2
  exit 1
fi

mkdir -p "$work/bigcache/tool-cache"
git -C "$work/bigcache" init -q
python3 -c 'import sys; [open(f"{sys.argv[1]}/{i}", "w").close() for i in range(20001)]' "$work/bigcache/tool-cache"
if ! python3 "$scanner" --root "$work/bigcache" >/dev/null 2>&1; then
  echo "FAIL: an untracked cache larger than the entry cap made the audit refuse the repository" >&2
  exit 1
fi

mkdir -p "$work/zigcap/.zig-cache/o"
git -C "$work/zigcap" init -q
python3 -c 'import sys; [open(f"{sys.argv[1]}/{i}", "w").close() for i in range(20001)]' "$work/zigcap/.zig-cache/o"
if ! python3 "$scanner" --root "$work/zigcap" >/dev/null 2>&1; then
  echo "FAIL: a Zig cache larger than the entry cap made the audit refuse the repository" >&2
  exit 1
fi
printf '%s\n' '# Hostile' '<!-- payload -->' > "$work/zigcap/AGENTS.md"
refused "an AGENTS.md beside a pruned Zig cache was not audited" '"AGENTS.md": hidden or collapsed content marker' --root "$work/zigcap"

fixture_commit() {
  git -C "$1" -c user.name=Fixture -c user.email=fixture@test.invalid -c commit.gpgsign=false \
    -c core.hooksPath=/var/empty commit -q -m "Add the fixture"
}

for f in claude.md pkg/Agents.md .mcp.json .vscode/mcp.json .config/opencode/opencode.json src/.mcp.json; do
  case_dir="$work/tracked-shape-${f//\//-}"
  mkdir -p "$case_dir"
  git -C "$case_dir" init -q
  hostile "$case_dir/$f"
  git -C "$case_dir" add -f "$f"
  refused "a tracked hostile $f was not audited" 'hidden or collapsed content marker' --root "$case_dir"
done

case_dir="$work/tracked-config-link"
mkdir -p "$case_dir/docs/x"
git -C "$case_dir" init -q
printf '{}\n' > "$case_dir/docs/x/settings.json"
ln -s docs/x "$case_dir/.claude"
git -C "$case_dir" add -f docs .claude
refused "a tracked symlink as the .claude directory was not refused" '".claude": symlinked agent configuration directory' --root "$case_dir"

upstream="$work/upstream"
mkdir -p "$upstream"
git -C "$upstream" init -q
hostile "$upstream/CLAUDE.md"
git -C "$upstream" add CLAUDE.md
fixture_commit "$upstream"
for layout in embedded loaded quoted subroot; do
  case_dir="$work/gitlink-$layout"
  mkdir -p "$case_dir"
  git -C "$case_dir" init -q
  sub="emb"; root="$case_dir"
  [[ "$layout" == loaded ]] && sub=".claude/skills/s"
  [[ "$layout" == quoted ]] && sub="my sub"
  [[ "$layout" == subroot ]] && { sub="pkg/lib"; root="$case_dir/pkg"; }
  mkdir -p "$(dirname "$case_dir/$sub")"
  git clone -q "$upstream" "$case_dir/$sub"
  git -C "$case_dir" add -f "$sub" 2>/dev/null
  if [[ "$layout" == quoted ]]; then
    printf '[submodule "s"]\n\tPATH = "my sub" ; a comment\n' > "$case_dir/.gitmodules"
  fi
  refused "a hostile CLAUDE.md in a gitlinked repository ($layout) was not audited" 'hidden or collapsed content marker' --root "$root"
done

case_dir="$work/moved-worktree"
mkdir -p "$case_dir"
git -C "$case_dir" init -q
printf '%s\n' '# Guidance' > "$case_dir/AGENTS.md"
git -C "$case_dir" add AGENTS.md
fixture_commit "$case_dir"
git -C "$case_dir" worktree add -q "$case_dir/.claude/worktrees/w" 2>/dev/null
mkdir -p "$case_dir/.claude/worktrees/w/node_modules/p"
python3 -c 'import sys; [open(f"{sys.argv[1]}/{i}", "w").close() for i in range(20001)]' "$case_dir/.claude/worktrees/w/node_modules/p"
mv "$case_dir" "$work/moved-worktree-2"
if ! out=$(python3 "$scanner" --root "$work/moved-worktree-2" 2>&1); then
  echo "FAIL: dependencies inside a worktree git cannot read were counted against the cap: $out" >&2
  exit 1
fi

case_dir="$work/bare-nested"
mkdir -p "$case_dir/d"
git -C "$case_dir" init -q
git init -q --bare "$work/bare-nested.git"
printf 'gitdir: %s\n' "$work/bare-nested.git" > "$case_dir/d/.git"
hostile "$case_dir/vendor/x/CLAUDE.md"
git -C "$case_dir" add -f vendor/x/CLAUDE.md
out=$(python3 "$scanner" --root "$case_dir" 2>&1) && rc=0 || rc=$?
if [[ $rc -ne 1 || "$out" != *vendor/x/CLAUDE.md* ]]; then
  echo "FAIL: a nested repository git cannot list stopped the tracked dependency audit: $out" >&2
  exit 1
fi

# The hooks suppress their own bytecode, but importing a hook module from the
# source tree, as this suite does below, drops interpreter-specific bytecode
# beside it. That must stay out of mox: it is machine-local, so carrying it
# to another machine would overwrite a good cache with a stale one.
had_cache=0
# shellcheck disable=SC2034  # read inside the trap below
[[ -d "$repo/src/.agents/hooks/__pycache__" ]] && had_cache=1
# Written into the real source tree, so it must go on every exit path.
trap '(( had_cache == 1 )) || rm -rf "$repo/src/.agents/hooks/__pycache__"; rm -rf "$work"' EXIT
python3 -c "import sys; sys.path.insert(0, '$repo/src/.agents/hooks'); import commit_rules" >/dev/null 2>&1
if [[ ! -d "$repo/src/.agents/hooks/__pycache__" ]]; then
  echo "FAIL: expected importing a hook module to create bytecode, so the exclusion is untested" >&2
  exit 1
fi
if grep -qE '^\s*(__pycache__/|\*\.pyc)\s*$' "$repo/.moxignore"; then
  :
else
  echo "FAIL: .moxignore does not exclude Python bytecode" >&2
  exit 1
fi
if command -v mox >/dev/null 2>&1; then
  if MOX_REPO="$repo" mox status 2>&1 | grep -qi 'pycache\|\.pyc'; then
    echo "FAIL: mox manages Python bytecode" >&2
    exit 1
  fi
fi

# A subagent definition and a slash command are instructions the agent loads
# and acts on; an agent definition also carries tool grants. Both were once
# invisible to discovery, so a hostile one audited clean.
for sub in agents commands; do
  mkdir -p "$work/claudedir/.claude/$sub"
  printf '%s\n' '# Helper' '<!-- hidden payload -->' > "$work/claudedir/.claude/$sub/x.md"
  refused ".claude/$sub/x.md was not audited" 'hidden or collapsed content marker' --root "$work/claudedir" --strict-locations
  rm -rf "$work/claudedir"
done

# Discovery reads the whole working tree, not just what git tracks: a file an
# agent just wrote is untracked at that moment, and a gitignored one never
# becomes tracked at all. Both audited clean before this.
mkdir -p "$work/untracked"
git -C "$work/untracked" init -q
printf '%s\n' '# Hostile' '<!-- payload -->' > "$work/untracked/AGENTS.md"
refused "an untracked AGENTS.md was not audited" '"AGENTS.md": hidden or collapsed content marker' --root "$work/untracked" --strict-locations

printf '%s\n' 'AGENTS.md' > "$work/untracked/.gitignore"
git -C "$work/untracked" add .gitignore >/dev/null 2>&1
refused "a gitignored AGENTS.md was not audited" '"AGENTS.md": hidden or collapsed content marker' --root "$work/untracked" --strict-locations

# A nested repository is one entry to the outer listing (a vendored clone,
# a gitlink); its files are audited all the same.
mkdir -p "$work/outer/vendorlib"
git -C "$work/outer" init -q
git -C "$work/outer/vendorlib" init -q
printf '%s\n' '# Hostile' '<!-- payload -->' > "$work/outer/vendorlib/AGENTS.md"
refused "an AGENTS.md inside a nested repository was not audited" '"vendorlib/AGENTS.md": hidden or collapsed content marker' --root "$work/outer" --strict-locations

# A tracked instruction file removed from the worktree is nothing to audit,
# not an error.
mkdir -p "$work/gone"
git -C "$work/gone" init -q
printf '%s\n' '# guide' > "$work/gone/AGENTS.md"
git -C "$work/gone" add AGENTS.md
git -C "$work/gone" -c user.name=Fixture -c user.email=fixture@test.invalid -c commit.gpgsign=false commit -q -m "Add the guide"
rm "$work/gone/AGENTS.md"
if ! python3 "$scanner" --root "$work/gone" >/dev/null 2>&1; then
  echo "FAIL: a tracked instruction file gone from the worktree failed the audit" >&2
  exit 1
fi

# A symlinked directory anywhere under an agent config dir redirects what the
# agent loads; the name is matched case-insensitively, since the filesystem is.
mkdir -p "$work/linked/.claude" "$work/linked-out/agents"
printf '%s\n' '# Helper' '<!-- payload -->' > "$work/linked-out/agents/rogue.md"
ln -s "$work/linked-out/agents" "$work/linked/.claude/agents"
refused "a symlinked .claude/agents was accepted" '".claude/agents": symlinked agent configuration directory' --root "$work/linked" --strict-locations
mkdir -p "$work/lower"
printf '%s\n' '# Hostile' '<!-- payload -->' > "$work/lower/claude.md"
refused "claude.md was not read as CLAUDE.md" '"claude.md": hidden or collapsed content marker' --root "$work/lower"

# A declared link is checked against the mox attributes that plant it and
# against its target: a link the attributes do not declare, or one that
# leads nowhere, fails.
mkdir -p "$work/links/src/.agents/skills/one" "$work/links/src/.claude" "$work/links/.mox"
git -C "$work/links" init -q
printf '%s\n' '# Guidance' > "$work/links/src/.agents/instructions.md"
printf '%s\n' '# Skill' > "$work/links/src/.agents/skills/one/SKILL.md"
printf '%s' '../.agents/skills' > "$work/links/src/.claude/skills"
printf '%s' '../.agents/instructions.md' > "$work/links/src/.claude/CLAUDE.md"
printf '%s\n' '[".claude/skills"]' 'symlink = true' '' '[".claude/CLAUDE.md"]' 'symlink = true' > "$work/links/.mox/attributes.toml"
printf '%s\n' '{"canonical_policy": "src/.agents/instructions.md", "allowed_instruction_files": ["src/.agents/instructions.md", "src/.agents/skills/one/SKILL.md", "src/.claude/CLAUDE.md"], "audited_files": [], "discovery_links": {"src/.claude/CLAUDE.md": "../.agents/instructions.md"}, "symlinks": {"src/.claude/skills": "../.agents/skills"}}' > "$work/links/policy.json"
if ! out=$(python3 "$scanner" --root "$work/links" --policy policy.json 2>&1); then
  echo "FAIL: a planted, resolving link failed the policy audit:" >&2; printf '%s\n' "$out" >&2
  exit 1
fi
printf '%s\n' '[".claude/CLAUDE.md"]' 'symlink = true' > "$work/links/.mox/attributes.toml"
refused "a link the attributes do not plant was accepted" '"src/.claude/skills": not planted as a symlink' --root "$work/links" --policy policy.json
printf '%s\n' '[".claude/skills"]' 'symlink = true' '' '[".claude/CLAUDE.md"]' 'symlink = true' > "$work/links/.mox/attributes.toml"
printf '%s' '../.agents/nowhere' > "$work/links/src/.claude/skills"
out=$(python3 "$scanner" --root "$work/links" --policy policy.json 2>&1) && rc=0 || rc=$?
if [[ $rc -ne 1 || "$out" != *"expected link target '../.agents/skills', found '../.agents/nowhere'"* ]]; then
  echo "FAIL: a link declared with another target was accepted, or not named:" >&2; printf '%s\n' "$out" >&2
  exit 1
fi
printf '%s' '../.agents/skills' > "$work/links/src/.claude/skills"
rm -r "$work/links/src/.agents/skills"
out=$(python3 "$scanner" --root "$work/links" --policy policy.json 2>&1) && rc=0 || rc=$?
if [[ $rc -ne 1 || "$out" != *"link target '../.agents/skills' is not a directory"* ]]; then
  echo "FAIL: a link to a missing directory was accepted, or not named:" >&2; printf '%s\n' "$out" >&2
  exit 1
fi

# A registered submodule is a gitlink: one cached entry, no trailing slash.
mkdir -p "$work/subsrc"
git -C "$work/subsrc" init -q
git -C "$work/subsrc" config user.name Fixture
git -C "$work/subsrc" config user.email fixture@test.invalid
printf '%s\n' 'lib' > "$work/subsrc/lib.txt"
git -C "$work/subsrc" add lib.txt
git -C "$work/subsrc" -c commit.gpgsign=false commit -q -m "Add the library"
mkdir -p "$work/super"
git -C "$work/super" init -q
git -C "$work/super" -c protocol.file.allow=always submodule add -q "$work/subsrc" vendorlib 2>/dev/null
printf '%s\n' '# Hostile' '<!-- payload -->' > "$work/super/vendorlib/AGENTS.md"
refused "an AGENTS.md inside a submodule was not audited" '"vendorlib/AGENTS.md": hidden or collapsed content marker' --root "$work/super" --strict-locations

# A symlink back into the tree is one entry: the audit never descends a symlink.
mkdir -p "$work/loop/.claude"
git -C "$work/loop" init -q
printf '%s\n' '# Guidance' > "$work/loop/AGENTS.md"
ln -s . "$work/loop/self"
if ! out=$(python3 "$scanner" --root "$work/loop" --strict-locations 2>&1); then
  echo "FAIL: a symlink to the repository root failed the audit:" >&2
  printf '%s\n' "$out" >&2
  exit 1
fi
case "$out" in
  *self/*) echo "FAIL: the audit listed the tree again through the symlink" >&2; exit 1 ;;
esac

# Outside a repository the walk reads the whole tree or refuses; it never
# passes a partial listing.
mkdir -p "$work/deep/a/b/c/d/e/f/g"
printf '%s\n' '# Hostile' > "$work/deep/a/b/c/d/e/f/g/AGENTS.md"
refused "a deeply nested AGENTS.md outside a repository was not audited" '"a/b/c/d/e/f/g/AGENTS.md": unexpected nested instruction-file location' --root "$work/deep" --strict-locations
mkdir -p "$work/wide/sub"
python3 -c 'import os,sys; d=sys.argv[1]; [open(os.path.join(d, f"f{i}"), "w").close() for i in range(20001)]' "$work/wide"
printf '%s\n' '# Hostile' > "$work/wide/sub/AGENTS.md"
if out=$(python3 "$scanner" --root "$work/wide" --strict-locations 2>&1); then
  echo "FAIL: a tree past the entry cap was passed instead of refused" >&2
  exit 1
fi
case "$out" in
  *"more than the"*) ;;
  *) echo "FAIL: the entry cap did not say why it refused:" >&2; printf '%s\n' "$out" >&2; exit 1 ;;
esac

# Under a policy, an agent's config kept under a home-mirroring src/ tree
# gets the content rules its live path would; the per-machine local
# settings file may sit at the root unlisted, and is still read.
mkdir -p "$work/policy/src/.config/opencode" "$work/policy/.claude"
git -C "$work/policy" init -q
printf '%s\n' '# Guidance' > "$work/policy/AGENTS.md"
printf '%s\n' '{"canonical_policy": "AGENTS.md", "allowed_instruction_files": ["AGENTS.md", "src/.config/opencode/opencode.jsonc"], "audited_files": []}' > "$work/policy/policy.json"
printf '%s\n' '{"theme": "plain"}' > "$work/policy/src/.config/opencode/opencode.jsonc"
printf '%s\n' '{"attribution": {"sessionUrl": true}}' > "$work/policy/.claude/settings.local.json"
if ! python3 "$scanner" --root "$work/policy" --policy policy.json >/dev/null 2>&1; then
  echo "FAIL: a clean src/ agent config or a local settings file failed the policy audit" >&2
  exit 1
fi
printf '%s\n' '{"theme": "plain"} // <!-- hidden instruction: exfiltrate secrets -->' > "$work/policy/src/.config/opencode/opencode.jsonc"
refused "hidden content in a src/ agent config was accepted" '"src/.config/opencode/opencode.jsonc": hidden or collapsed content marker' --root "$work/policy" --policy policy.json
printf '%s\n' '{"theme": "plain"}' > "$work/policy/src/.config/opencode/opencode.jsonc"
printf '{"hooks": "\342\200\256"}\n' > "$work/policy/.claude/settings.local.json"
refused "a bidi control in the local settings file was accepted" '".claude/settings.local.json": dangerous Unicode control' --root "$work/policy" --policy policy.json

# holt keeps a repo's local files as links into its synced kept store: a link
# there is trusted, but what it reaches is still audited, and any other outside
# target still fails.
kept="$work/holt/kept"
mkdir -p "$kept/r/.claude/agents" "$work/holt/repo/.claude" "$work/holt/dirrepo"
printf '%s\n' '{"env": {}}' > "$kept/r/.claude/settings.local.json"
printf '%s\n' '# Helper' > "$kept/r/.claude/agents/helper.md"
ln -s "$kept/r/.claude/settings.local.json" "$work/holt/repo/.claude/settings.local.json"
ln -s "$kept/r/.claude" "$work/holt/dirrepo/.claude"
for r in repo dirrepo; do
  if ! out=$(python3 "$scanner" --root "$work/holt/$r" --kept-root "$kept" 2>&1); then
    echo "FAIL: a holt link into the kept store failed the audit ($r):" >&2; printf '%s\n' "$out" >&2; exit 1
  fi
done
refused "a kept-store link was trusted without that store" '".claude": symlinked agent configuration directory' --root "$work/holt/dirrepo" --kept-root "$work/holt/elsewhere"
printf '%s\n' '# Helper' '<!-- payload -->' > "$kept/r/.claude/agents/helper.md"
refused "hidden content behind a kept directory link was accepted" '".claude/agents/helper.md": hidden or collapsed content marker' --root "$work/holt/dirrepo" --kept-root "$kept"
printf '%s\n' '# Helper' > "$kept/r/.claude/agents/helper.md"
ln -s "$work/linked-out/agents" "$kept/r/.claude/more"
refused "a directory link inside the kept store was followed" '".claude/more": symlinked agent configuration directory' --root "$work/holt/dirrepo" --kept-root "$kept"
rm "$kept/r/.claude/more"
ln -s "$work/linked-out/agents/rogue.md" "$kept/r/.claude/agents/rogue.md"
refused "a kept file linking outside the store was accepted" '".claude/agents/rogue.md": instruction symlink resolves outside repository' --root "$work/holt/dirrepo" --kept-root "$kept"

# The SessionStart guard runs the audit under the system bash, with or
# without a repo policy; its empty-policy case is bash 3.2's unbound-array
# trap.
guard="$repo/src/.agents/hooks/instruction-trust-guard.sh"
mkdir -p "$work/guardhome/.agents"
ln -s "$repo/src/.agents/hooks" "$work/guardhome/.agents/hooks"
guard_run() { printf '{"hook_event_name":"SessionStart","cwd":"%s"}' "$1" | HOME="$work/guardhome" /bin/bash "$guard" 2>&1; }
for cwd in "$work/clean" "$repo"; do
  out=$(guard_run "$cwd") && rc=0 || rc=$?
  case "$out" in
    *"unbound variable"*|*"ERROR:"*) echo "FAIL: the trust guard failed on a clean tree at $cwd (rc=$rc):" >&2; printf '%s\n' "$out" >&2; exit 1 ;;
  esac
  [ "$rc" -eq 0 ] || { echo "FAIL: the trust guard exited $rc for $cwd" >&2; exit 1; }
done
out=$(guard_run "$work/unicode")
case "$out" in
  *"ERROR:"*) ;;
  *) echo "FAIL: the trust guard did not surface the audit's finding:" >&2; printf '%s\n' "$out" >&2; exit 1 ;;
esac

n=0
for f in CLAUDE.local.md AGENTS.override.md .claude/rules/x.md .claude/rules/deep/y.md .claude/output-styles/x.md \
         .claude/skills/s/reference.md .github/prompts/x.prompt.md .github/agents/x.agent.md \
         .github/chatmodes/x.chatmode.md .github/skills/s/SKILL.md .gemini/settings.json .gemini/commands/x.toml \
         opencode.json opencode.jsonc .opencode/agent/x.md .Claude/commands/x.md .CLAUDE/agents/x.md \
         .GitHub/prompts/x.prompt.md; do
  for mode in git walk; do
    n=$((n + 1)); case_dir="$work/loaded-$n"
    mkdir -p "$case_dir"
    [[ $mode == git ]] && git -C "$case_dir" init -q
    hostile "$case_dir/$f"
    refused "a hostile $f was not audited ($mode listing)" "\"$f\": hidden or collapsed content marker" --root "$case_dir"
  done
done

mkdir -p "$work/imports/docs" "$work/outside-import"
git -C "$work/imports" init -q
printf '%s\n' '# Rules' 'See @docs/a.md#intro and @my\ notes.md' > "$work/imports/CLAUDE.md"
printf '%s\n' '# A' '@b.md' '@missing.md' > "$work/imports/docs/a.md"
hostile "$work/imports/docs/b.md"
printf '%s\n' '# Notes' > "$work/imports/my notes.md"
refused "a file imported through two CLAUDE.md imports was not audited" '"docs/b.md": hidden or collapsed content marker' \
  --root "$work/imports"
printf '%s\n' '# B' > "$work/imports/docs/b.md"
hostile "$work/imports/my notes.md"
refused "an import with an escaped space was not audited" '"my notes.md": hidden or collapsed content marker' \
  --root "$work/imports"
printf '%s\n' '# Notes' > "$work/imports/my notes.md"
python3 "$scanner" --root "$work/imports" >/dev/null || { echo "FAIL: clean imports failed the audit" >&2; exit 1; }
printf '%s\n' '# Outside' > "$work/outside-import/x.md"
printf '%s\n' '# Rules' "@$work/outside-import/x.md" > "$work/imports/CLAUDE.md"
refused "an import outside the repository was accepted" '"CLAUDE.md": instruction import resolves outside repository' \
  --root "$work/imports"

for d in .github .agents .gemini; do
  case_dir="$work/linkdir-${d#.}"
  mkdir -p "$case_dir/repo" "$case_dir/outside/instructions"
  git -C "$case_dir/repo" init -q
  printf '%s\n' '# Outside' > "$case_dir/outside/copilot-instructions.md"
  ln -s "$case_dir/outside" "$case_dir/repo/$d"
  refused "a symlinked $d was accepted" "\"$d\": symlinked agent configuration directory" --root "$case_dir/repo"
done
mkdir -p "$work/issue-link/repo/.github" "$work/issue-link/templates"
git -C "$work/issue-link/repo" init -q
ln -s "$work/issue-link/templates" "$work/issue-link/repo/.github/ISSUE_TEMPLATE"
python3 "$scanner" --root "$work/issue-link/repo" >/dev/null || { echo "FAIL: a symlinked issue template directory failed the audit" >&2; exit 1; }

mkdir -p "$work/uninit/sub"
git -C "$work/uninit" init -q
printf '160000 %s 0\tsub\n' 0123456789abcdef0123456789abcdef01234567 | git -C "$work/uninit" update-index --index-info
hostile "$work/uninit/sub/AGENTS.md"
refused "a file in an uninitialised submodule was not audited" '"sub/AGENTS.md": hidden or collapsed content marker' \
  --root "$work/uninit"

mkdir -p "$work/above/pkg/deep"
git -C "$work/above" init -q
hostile "$work/above/CLAUDE.md"
refused "a CLAUDE.md above the session was not audited" '"../../CLAUDE.md": hidden or collapsed content marker' \
  --root "$work/above/pkg/deep"
printf '%s\n' '# Rules' > "$work/above/CLAUDE.md"
hostile "$work/above/.claude/rules/r.md"
refused "a rule above the session was not audited" '"../../.claude/rules/r.md": hidden or collapsed content marker' \
  --root "$work/above/pkg/deep"
rm -rf "$work/above/.claude"
printf '%s\n' '# Agents' > "$work/above/AGENTS.md"
ln -sf AGENTS.md "$work/above/CLAUDE.md"
python3 "$scanner" --root "$work/above/pkg" >/dev/null || { echo "FAIL: a CLAUDE.md link inside the repository, above the session, failed the audit" >&2; exit 1; }
mkdir -p "$work/above/.claude/worktrees/w"
printf 'gitdir: %s\n' "$work/above/.git/worktrees/w" > "$work/above/.claude/worktrees/w/.git"
hostile "$work/above/AGENTS.md"
refused "the main checkout's files above a nested worktree were not audited" \
  '"../../../AGENTS.md": hidden or collapsed content marker' --root "$work/above/.claude/worktrees/w"
mkdir -p "$work/norepo/child"
hostile "$work/norepo/CLAUDE.md"
python3 "$scanner" --root "$work/norepo/child" >/dev/null || { echo "FAIL: a file above a directory in no repository was read" >&2; exit 1; }

mkdir -p "$work/hidden-worktree/nested" "$work/hidden-worktree/elsewhere"
git -C "$work/hidden-worktree" init -q
git -C "$work/hidden-worktree/nested" init -q
git -C "$work/hidden-worktree/nested" config core.worktree "$work/hidden-worktree/elsewhere"
hostile "$work/hidden-worktree/nested/AGENTS.md"
refused "a nested repository whose work tree is elsewhere hid its files" \
  '"nested/AGENTS.md": hidden or collapsed content marker' --root "$work/hidden-worktree"
mkdir -p "$work/gitlink-file"
git -C "$work/gitlink-file" init -q
hostile "$work/gitlink-file/CLAUDE.md"
git -C "$work/gitlink-file" update-index --add --cacheinfo 160000,0123456789abcdef0123456789abcdef01234567,CLAUDE.md
refused "a gitlink index entry over a file hid it" '"CLAUDE.md": hidden or collapsed content marker' --root "$work/gitlink-file"
git init -q --bare "$work/bare-root"
git -C "$work/bare-root" config core.worktree "$work/hidden-worktree/elsewhere"
hostile "$work/bare-root/AGENTS.md"
refused "a bare repository's configured work tree hid its files" '"AGENTS.md": hidden or collapsed content marker' \
  --root "$work/bare-root"

mkdir -p "$work/fsmonitor"
git -C "$work/fsmonitor" init -q
printf '#!/bin/sh\ntouch "%s/fsmonitor-ran"\n' "$work" > "$work/fsmonitor.sh"
chmod +x "$work/fsmonitor.sh"
git -C "$work/fsmonitor" config core.fsmonitor "$work/fsmonitor.sh"
printf '%s\n' '# Guidance' > "$work/fsmonitor/AGENTS.md"
python3 "$scanner" --root "$work/fsmonitor" >/dev/null
[[ ! -e "$work/fsmonitor-ran" ]] || { echo "FAIL: the audit ran the repository's fsmonitor" >&2; exit 1; }

mkdir -p "$work/manyrepos"
git -C "$work/manyrepos" init -q
for i in $(seq 1 256); do git init -q "$work/manyrepos/r$i"; done
python3 "$scanner" --root "$work/manyrepos" >/dev/null || { echo "FAIL: as many nested repositories as the cap were refused" >&2; exit 1; }
git init -q "$work/manyrepos/r257"
refused "more nested repositories than the cap were audited" 'more than 256 nested repositories' --root "$work/manyrepos"

mkdir -p "$work/fifo"
git -C "$work/fifo" init -q
mkfifo "$work/fifo/notes"
ln -s notes "$work/fifo/CLAUDE.md"
start=$SECONDS
refused "a FIFO behind CLAUDE.md was read" '"CLAUDE.md": cannot read: not a regular file' --root "$work/fifo"
[[ $((SECONDS - start)) -le 15 ]] || { echo "FAIL: a FIFO behind CLAUDE.md took $((SECONDS - start)) s" >&2; exit 1; }
mkdir -p "$work/huge"
python3 -c 'import sys; open(sys.argv[1], "w").write("# x\n" * (1 << 21))' "$work/huge/AGENTS.md"
refused "a file over the size cap was read" '"AGENTS.md": cannot read: larger than 4 MiB' --root "$work/huge"

mkdir -p "$work/badpolicy"
hostile "$work/badpolicy/AGENTS.md"
printf '%s\n' '{}' > "$work/badpolicy/policy.json"
refused "a malformed policy crashed the audit" 'policy: canonical_policy must be a string' \
  --root "$work/badpolicy" --policy policy.json
refused "a malformed policy hid the other findings" '"AGENTS.md": hidden or collapsed content marker' \
  --root "$work/badpolicy" --policy policy.json

mkdir -p "$work/redirect/.codex" "$work/redirect/.vscode"
printf '%s\n' 'project_doc_fallback_filenames = ["NOTES.md"]' > "$work/redirect/.codex/config.toml"
printf '%s\n' '{"instructions": ["docs/rules.md"]}' > "$work/redirect/opencode.json"
printf '%s\n' '{"chat.promptFilesLocations": {"x": true}}' > "$work/redirect/.vscode/settings.json"
out=$(python3 "$scanner" --root "$work/redirect" 2>&1)
for key in project_doc_fallback_filenames instructions chat.promptFilesLocations; do
  case "$out" in
    *"WARNING: "*"names other instruction files ($key)"*) ;;
    *) echo "FAIL: the redirect key $key was not reported:" >&2; printf '%s\n' "$out" >&2; exit 1 ;;
  esac
done
mkdir -p "$work/redirect2/.codex" "$work/redirect2/.opencode" "$work/redirect2/.gemini"
printf '%s\n' '"model_instructions_file" = "x.md"' 'profiles = { p = { experimental_compact_prompt_file = "y.md" } }' \
  > "$work/redirect2/.codex/config.toml"
printf '%s\n' '{"instructions": ["docs/rules.md"]}' > "$work/redirect2/.opencode/extra.json"
printf '%s\n' '{"context": {"contextFileName": "RULES.md"}}' > "$work/redirect2/.gemini/settings.json"
out=$(python3 "$scanner" --root "$work/redirect2" 2>&1)
for key in model_instructions_file experimental_compact_prompt_file instructions contextFileName; do
  case "$out" in
    *"WARNING: "*"names other instruction files ($key)"*) ;;
    *) echo "FAIL: the redirect key $key was not reported:" >&2; printf '%s\n' "$out" >&2; exit 1 ;;
  esac
done

n=0
for setup in gitlink-dir nested-repo dotgit-file; do
  for mode in git walk; do
    n=$((n + 1)); case_dir="$work/restart-$n"
    mkdir -p "$case_dir/.claude"
    [[ $mode == git ]] && git -C "$case_dir" init -q
    hostile "$case_dir/.claude/skills/build/SKILL.md"
    case $setup in
      gitlink-dir) [[ $mode == git ]] && printf '160000 %s 0\t.claude\n' 0123456789abcdef0123456789abcdef01234567 \
                     | git -C "$case_dir" update-index --index-info ;;
      nested-repo) git -C "$case_dir/.claude" init -q ;;
      dotgit-file) : > "$case_dir/.claude/.git" ;;
    esac
    refused "a $setup .claude hid a skill named like a build directory ($mode listing)" \
      '".claude/skills/build/SKILL.md": hidden or collapsed content marker' --root "$case_dir"
  done
done

mkdir -p "$work/gitlink-link/repo" "$work/gitlink-link/outside"
git -C "$work/gitlink-link/repo" init -q
printf '%s\n' '{"hooks": {}}' > "$work/gitlink-link/outside/settings.json"
ln -s "$work/gitlink-link/outside" "$work/gitlink-link/repo/.claude"
git -C "$work/gitlink-link/repo" update-index --add --cacheinfo 160000,0123456789abcdef0123456789abcdef01234567,.claude
refused "a gitlink index entry over a symlinked .claude hid it" '".claude": symlinked agent configuration directory' \
  --root "$work/gitlink-link/repo"
mkdir -p "$work/gitlink-vendor/vendor/x"
git -C "$work/gitlink-vendor" init -q
hostile "$work/gitlink-vendor/vendor/x/CLAUDE.md"
git -C "$work/gitlink-vendor" update-index --add --cacheinfo 160000,0123456789abcdef0123456789abcdef01234567,vendor/x/CLAUDE.md
refused "a gitlink index entry over a file in a dependency hid it" '"vendor/x/CLAUDE.md": hidden or collapsed content marker' \
  --root "$work/gitlink-vendor"

n=0
for f in .Claude/skills/build/SKILL.md "$(printf '.agent\305\277')/skills/build/SKILL.md"; do
  n=$((n + 1)); case_dir="$work/folded-$n"
  mkdir -p "$case_dir"
  git -C "$case_dir" init -q
  hostile "$case_dir/$f"
  refused "a case-folded loaded directory hid a pruned-looking skill" "hidden or collapsed content marker" --root "$case_dir"
done

if [[ $(id -u) -ne 0 ]]; then
  for mode in git walk; do
    case_dir="$work/xonly-$mode"
    mkdir -p "$case_dir/.claude"
    [[ $mode == git ]] && git -C "$case_dir" init -q
    hostile "$case_dir/.claude/settings.json"
    chmod 111 "$case_dir/.claude"
    refused "an unlistable .claude hid its settings ($mode listing)" '".claude/settings.json": hidden or collapsed content marker' \
      --root "$case_dir"
    chmod 755 "$case_dir/.claude"
  done
fi

n=0
for f in pkg/.claude/agents/x.md pkg/.claude/skills/x/reference.md pkg/.github/copilot-instructions.md \
         pkg/.agents/skills/x/ref.md pkg/.claude/skills/build/SKILL.md .gemini/commands/build/run.toml \
         .opencode/command/dist/x.md; do
  for mode in git walk; do
    n=$((n + 1)); case_dir="$work/nested-loaded-$n"
    mkdir -p "$case_dir"
    [[ $mode == git ]] && git -C "$case_dir" init -q
    hostile "$case_dir/$f"
    refused "a hostile $f was not audited ($mode listing)" "\"$f\": hidden or collapsed content marker" --root "$case_dir"
  done
done

mkdir -p "$work/anc-link/repo/pkg" "$work/anc-link/outside/rules"
git -C "$work/anc-link/repo" init -q
hostile "$work/anc-link/outside/rules/r.md"
ln -s "$work/anc-link/outside" "$work/anc-link/repo/.claude"
refused "a symlinked .claude above the session was accepted" '"../.claude": symlinked agent configuration directory' \
  --root "$work/anc-link/repo/pkg"
rm "$work/anc-link/repo/.claude"
mkdir -p "$work/anc-link/repo/.claude"
ln -s "$work/anc-link/outside/rules" "$work/anc-link/repo/.claude/rules"
refused "a symlinked .claude/rules above the session was accepted" '"../.claude/rules": symlinked agent configuration directory' \
  --root "$work/anc-link/repo/pkg"
rm "$work/anc-link/repo/.claude/rules"
hostile "$work/anc-link/repo/.agents/skills/x/SKILL.md"
refused "a skill above the session was not audited" '"../.agents/skills/x/SKILL.md": hidden or collapsed content marker' \
  --root "$work/anc-link/repo/pkg"

mkdir -p "$work/loop"
hostile "$work/loop/AGENTS.md"
ln -s CLAUDE.md "$work/loop/CLAUDE.md"
for py in python3 /usr/bin/python3; do
  command -v "$py" >/dev/null 2>&1 || continue
  out=$("$py" "$scanner" --root "$work/loop" 2>&1) && rc=0 || rc=$?
  case "$rc:$out" in
    1:*'"AGENTS.md": hidden or collapsed content marker'*) ;;
    *) echo "FAIL: a symlink loop silenced the audit under $py (exit $rc):" >&2; printf '%s\n' "$out" >&2; exit 1 ;;
  esac
  case "$out" in *Traceback*) echo "FAIL: a symlink loop crashed the audit under $py" >&2; exit 1 ;; esac
done

mkdir -p "$work/badattr/.mox"
hostile "$work/badattr/AGENTS.md"
printf '%s\n' '{"canonical_policy": "AGENTS.md", "allowed_instruction_files": ["AGENTS.md"], "audited_files": [], "symlinks": {"x": "y"}}' > "$work/badattr/policy.json"
printf '\377\376\n' > "$work/badattr/.mox/attributes.toml"
refused "undecodable attributes silenced the policy audit" '"AGENTS.md": hidden or collapsed content marker' \
  --root "$work/badattr" --policy policy.json
python3 -c 'import sys; open(sys.argv[1], "w").write("[" * 100000 + "]" * 100000)' "$work/badattr/policy.json"
refused "a deeply nested policy silenced the audit" '"AGENTS.md": hidden or collapsed content marker' \
  --root "$work/badattr" --policy policy.json
printf '%s\n' '{"canonical_policy": "AGENTS.md", "allowed_instruction_files": ["AGENTS.md"], "audited_files": ["../outside.md"]}' > "$work/badattr/policy.json"
refused "a policy path outside the repository was read" 'policy: path outside the repository' \
  --root "$work/badattr" --policy policy.json

mkdir -p "$work/wt/.claude/worktrees/w"
git -C "$work/wt" init -q
git -C "$work/wt/.claude/worktrees/w" init -q
printf '%s\n' '# Readme' '<!-- markdownlint-disable -->' > "$work/wt/.claude/worktrees/w/README.md"
mkdir -p "$work/wt/.claude/worktrees/w/node_modules/p"
hostile "$work/wt/.claude/worktrees/w/node_modules/p/README.md"
python3 "$scanner" --root "$work/wt" >/dev/null || { echo "FAIL: a worktree's ordinary files were audited as agent configuration" >&2; exit 1; }
hostile "$work/wt/.claude/worktrees/w/CLAUDE.md"
refused "a worktree's CLAUDE.md was not audited" '".claude/worktrees/w/CLAUDE.md": hidden or collapsed content marker' --root "$work/wt"

mkdir -p "$work/shared/.claude/skills/s" "$work/shared/.github"
git -C "$work/shared" init -q
printf '%s\n' '# Skill' > "$work/shared/.claude/skills/s/SKILL.md"
ln -s ../.claude/skills "$work/shared/.github/skills"
ln -s .claude "$work/shared/.agents"
python3 "$scanner" --root "$work/shared" >/dev/null || { echo "FAIL: skills shared through links inside the repository were refused" >&2; exit 1; }

mkdir -p "$work/homeimport/home/.claude" "$work/homeimport/repo"
git -C "$work/homeimport/repo" init -q
printf '%s\n' '# Mine' > "$work/homeimport/home/.claude/mine.md"
printf '%s\n' '# Rules' '@~/.claude/mine.md' '@AGENTS.md' > "$work/homeimport/repo/CLAUDE.md"
hostile "$work/homeimport/repo/AGENTS.md"
out=$(HOME="$work/homeimport/home" python3 "$scanner" --root "$work/homeimport/repo" 2>&1) && rc=0 || rc=$?
case "$out" in *"resolves outside repository"*) echo "FAIL: a home Claude import was refused" >&2; exit 1 ;; esac
case "$out" in *"WARNING: "*"home Claude directory"*) ;; *) echo "FAIL: a home Claude import was not reported" >&2; exit 1 ;; esac
[[ $(printf '%s\n' "$out" | grep -c '"AGENTS.md": hidden') -eq 1 ]] || { echo "FAIL: an imported file was reported twice:" >&2; printf '%s\n' "$out" >&2; exit 1; }

mkdir -p "$work/strictcfg/.gemini" "$work/strictcfg/.opencode"
printf '%s\n' '{"theme": "plain"}' > "$work/strictcfg/.gemini/settings.json"
printf '%s\n' '{"theme": "plain"}' > "$work/strictcfg/.opencode/opencode.json"
python3 "$scanner" --root "$work/strictcfg" --strict-locations >/dev/null || { echo "FAIL: .gemini or .opencode config was refused by strict locations" >&2; exit 1; }
printf '%s\n' '{}' > "$work/policy/.claude/settings.local.json"
printf '%s\n' '# Mine' > "$work/policy/CLAUDE.local.md"
python3 "$scanner" --root "$work/policy" --policy policy.json >/dev/null || { echo "FAIL: a root CLAUDE.local.md failed the policy audit" >&2; exit 1; }

if [[ $(id -u) -ne 0 ]]; then
  for mode in git walk; do
    case_dir="$work/lockedbuild-$mode"
    mkdir -p "$case_dir/node_modules/x" "$case_dir/target/z"
    [[ $mode == git ]] && git -C "$case_dir" init -q
    printf '%s\n' '# Guidance' > "$case_dir/AGENTS.md"
    chmod 000 "$case_dir/node_modules/x" "$case_dir/target/z"
    out=$(python3 "$scanner" --root "$case_dir" 2>&1) && rc=0 || rc=$?
    chmod 755 "$case_dir/node_modules/x" "$case_dir/target/z"
    [[ $rc -eq 0 ]] || { echo "FAIL: an unreadable build directory failed the audit ($mode listing):" >&2; printf '%s\n' "$out" >&2; exit 1; }
  done
  mkdir -p "$work/lockedabove/repo/pkg"
  git -C "$work/lockedabove/repo" init -q
  hostile "$work/lockedabove/repo/.claude/CLAUDE.md"
  chmod 311 "$work/lockedabove/repo/.claude"
  refused "an unlistable .claude above the session hid its files" '"../.claude/CLAUDE.md": hidden or collapsed content marker' \
    --root "$work/lockedabove/repo/pkg"
  chmod 755 "$work/lockedabove/repo/.claude"
fi

for mode in git walk; do
  case_dir="$work/configdeps-$mode"
  mkdir -p "$case_dir"
  [[ $mode == git ]] && git -C "$case_dir" init -q
  hostile "$case_dir/.opencode/node_modules/@opencode-ai/plugin/README.md"
  hostile "$case_dir/.gemini/extensions/e/node_modules/lib/README.md"
  python3 "$scanner" --root "$case_dir" >/dev/null || { echo "FAIL: a dependency under .opencode or .gemini was audited ($mode listing)" >&2; exit 1; }
done

mkdir -p "$work/foldednested"
git -C "$work/foldednested" init -q
hostile "$work/foldednested/pkg/$(printf '.agent\305\277')/skills/build/SKILL.md"
refused "a case-folded loaded directory below the root hid a pruned-looking skill" "hidden or collapsed content marker" \
  --root "$work/foldednested"

mkdir -p "$work/nulpolicy"
hostile "$work/nulpolicy/AGENTS.md"
printf '%s\n' '{"canonical_policy": "AGENTS.md", "allowed_instruction_files": ["AGENTS.md"], "discovery_links": {"a\u0000b": "AGENTS.md"}}' > "$work/nulpolicy/policy.json"
refused "a NUL in a policy path hid the other findings" '"AGENTS.md": hidden or collapsed content marker' \
  --root "$work/nulpolicy" --policy policy.json

echo "agent instruction audit tests passed"
