---
name: repo-workflow
description: Land changes only by squash-merged PRs whose CI passed on the head's own tree; set up and maintain a repo's CI workflow, ruleset, Dependabot, and security settings; create release branches; and land contributor and Dependabot PRs. Use before pushing to a repo of the user's, when creating a repo, a release branch, or changing CI or repo settings, and when landing a PR.
---

# Repo workflow

Applies to the user's published repos (as the global instructions define them). Other repos follow their own flow.

The guarantee: every branch in the release-branch set changes only by a squash-merged PR whose required `ci-ok` passed, and a passing `ci-ok` means CI tested the PR head's own tree; the squash lands that tree. So every commit on such a branch is one maintainer-written, GitHub-signed commit holding a tested tree, in a linear history, and every release tag points at one, proven per commit ("Releases"). A ruleset with no bypass actors enforces it. Auto-merge and every merge method but squash stay off.

`ci-ok` is only as honest as the workflow files the PR carries, since a PR's run uses them: the user reads every change to `.github/`, to the build's test step, or to a script CI runs before the PR merges, and, for a fork PR, before its workflows are approved to run.

Every outward step needs the user's yes. The landing yes and a PR's merging yes (below) are the only combined yeses; each lapses when the session ends, and an unmerged PR then waits for a new one. Landing needs GitHub credentials: inside agent-sandbox, queue it for the host session. Every landing waits for a full CI run, documentation fixes included.

## The release-branch set

Each repo has one list of branches that release: the default branch, its lines (`zig-<major>.<minor>`), series branches (`v<major>.x`, `v<major>.<minor>.x`), and version branches (`<toolchain>-<version>`), as `published-compatibility` names them. The ruleset's targets express exactly this list; the release workflow's branch regex expresses it without version branches, which have no tags. Version branches exist only in a repo without releases, which has no release workflow, so a Zig line and a Zig version branch (both `zig-0.16`) never meet in one repo; before a repo holding a version branch adopts releases, ask the user. Topic branch names never begin with `v` followed by a digit or with a toolchain name followed by `-`, so no topic is protected or released.

## Landing

The target is a branch in the release-branch set.

1. Work on a local topic branch cut from the target's tip (`git fetch origin`), one per change, holding exactly one commit; local branches of the release-branch set only mirror origin (fast-forward them, never commit on them). Run the local checks: formatter and linter, the full test suite, shell tests under the OS's own `/bin/bash`. Commit, signed (`%G?` prints `G`) and checked by the commit hook. Its message is the squash message, so the repo's conventions apply to it as the global instructions say (72 columns, `!` for a break, bodies or none, `Fixes #N`/`Refs #N`, and in a subject-only repo ` (#N)` naming an issue, never the PR, which GitHub links anyway); never a skip marker such as `[skip ci]`. A change that reads best as several commits is several PRs.
2. Write the PR: its title is the commit's subject; its description is the commit body's content written as GitHub markdown, adding nothing the commit does not say, plus, in a subject-only repo, a `Fixes #N` line for each issue the merge closes (closing keywords in a description close issues when the PR merges into the default branch, and never enter the squash message). GitHub renders every newline in a description as a line break and drops text that looks like an HTML tag, so the description puts each paragraph on one line and puts code, paths, key names and anything in `<...>` in backticks. It is laid out for reading, not copied paragraph for paragraph: a summary sentence first, then short paragraphs with one point per sentence, and parallel changes as a list (always once there are three or more items). The commit keeps its 72-column plain text, since the squash message comes from it (step 5). Write the description to a file, render it with `gh api markdown -f mode=gfm -f text="$(cat desc.md)"`, read the result, and pass the file with `--body-file`.
3. Ask the landing yes. Show the target, `git log -1 --format='%h %G? %an%n%B' <topic>`, the PR description where it adds closing lines, the issues the merge will close, and any change to `.github/` (any workflow's `permissions:` included), to the build's test step, or to a script CI runs. One yes may name one PR per target branch of one fix, for PRs whose commits exist when it is asked; each merges as its own `ci-ok` passes, and a failure on one does not hold the others. The yes covers: `git push origin <topic>`, `gh pr create --base <target> --head <topic>` with that title and description, waiting for `ci-ok`, one rerun of a setup failure, the merge, and the re-push of step 6.
4. Find the run (`gh run list --commit <head> --event pull_request --workflow ci.yml --json databaseId,status,conclusion`), polling at most 5 minutes; if none appears, report the cause (a disabled workflow, an outage) and stop. Wait with `gh run watch <id> --exit-status` (every job sets `timeout-minutes`, which bounds the wait), then decide by its `ci-ok`: `gh run view <id> --json jobs --jq '.jobs[] | select(.name == "ci-ok") | .conclusion'`.
5. `success`: merge with the one merge command, given the PR number `$n`, the head `$head` whose `ci-ok` passed, the target `$base` the yes named, a file `msg` holding the hook-checked message (subject, blank line, body), and `$email` set to `git config user.email` for the agent's own PR and empty otherwise:

   ```sh
   [ -n "$n" ] && [ -n "$head" ] && [ -n "$base" ] &&
   [ "$(gh pr view "$n" --json baseRefName --jq .baseRefName)" = "$base" ] &&
   gh pr merge "$n" --squash --match-head-commit "$head" \
     --subject "$(sed -n 1p msg)" --body "$(sed 1,2d msg)" \
     ${email:+--author-email="$email"}
   ```

   For the agent's own PR, `$head` is the commit the agent last pushed, and `git log -1 --format=%B "$head" > msg` writes `msg`. A head the agent did not push (an "Update branch" click) fails `--match-head-commit` and waits for a new yes. `$email` must be a verified address of the merging account, so the user's commits on main carry one identity; if it is not, stop and ask.
6. The target moved (the merge is refused as behind, or `gate` failed): rebase the local commit onto the target's new tip and push it with `git push --force-with-lease=<topic>:<the commit last pushed> origin <topic>`, provided the rebase applies without conflict, `git range-diff` prints the commit as unchanged (`=`), and `%G?` prints `G`; then step 4 again. Anything else needs a new yes.
7. Anything else: read the jobs. A failed setup step (toolchain or tool install, checkout) or a lost runner gets one `gh run rerun <id> --failed`, then step 4 again. A failed build or test step is real: fix it, amend the fix into the one commit, on the target's tip, and push it as step 6 does, with a new yes; so does any other change to the content, a conflict resolution included. A cancelled job is reported, not retried silently. The agent's own topic branch is the only branch the agent force-pushes.
8. After the merge: fetch the target, switch to it (fast-forwarding it), then `git diff --quiet <topic> <squash commit> && git branch -D <topic>` (the commit stays reachable at `refs/pull/<n>/head`). GitHub deletes the remote topic branch.

Never create a commit status or check run by hand.

## Creating a release branch

A new line, series branch, or version branch (`published-compatibility`): in a repo with CI, first confirm the ruleset targets the new name (`gh api 'repos/{owner}/{repo}/rules/branches/<name>'` lists the `pull_request`, `required_status_checks`, `non_fast_forward`, and `deletion` rules); if it does not, extend its targets with the user's yes and verify again. Creating the branch is a push needing its own yes, naming the branch and the commit. A line or series branch starts at the last release tag: `git push origin '<tag>^{commit}:refs/heads/<name>'`. A version branch has no tags, so creating it is its release: it starts at the commit `published-compatibility` names, and in a repo with CI only when that commit passes the check of "Releases" (a toolchain leaves main only after bring-in, so that commit is a squash commit), in one command, `<check> && git push origin "$sha:refs/heads/<name>"`; without CI, as "Repos without CI" says.

In a repo with CI, its first PR (Landing) sets `ci.yml` to the current standard with the branch's toolchain pinned, and, except on a version branch, the release workflow's check. A backport is the fix's commit cherry-picked with `-x` onto a topic cut from the release branch, landed by its own PR, one fix per PR. Its message keeps the original's; since the merge makes the user its author, a backport of a commit the user did not write adds a `Co-authored-by:` trailer for the original's author (addressed as "Contributor and Dependabot PRs" says).

## Repository settings and the ruleset

Always applied, each change with the user's yes:

- Merge methods: squash only, with `squash_merge_commit_title: COMMIT_OR_PR_TITLE` and `squash_merge_commit_message: COMMIT_MESSAGES` (a merge clicked by hand then takes a one-commit PR's own message); "Update branch" allowed; head branches deleted after merge; auto-merge off: `gh api -X PATCH 'repos/{owner}/{repo}' -F allow_squash_merge=true -F allow_merge_commit=false -F allow_rebase_merge=false -F allow_auto_merge=false -F allow_update_branch=true -F delete_branch_on_merge=true -f squash_merge_commit_title=COMMIT_OR_PR_TITLE -f squash_merge_commit_message=COMMIT_MESSAGES`.
- Fork-PR workflow approval for all external contributors: `gh api -X PUT 'repos/{owner}/{repo}/actions/permissions/fork-pr-contributor-approval' -f approval_policy=all_external_contributors`.
- Workflow token: read-only, unable to approve pull requests (`gh api -X PUT 'repos/{owner}/{repo}/actions/permissions/workflow' -f default_workflow_permissions=read -F can_approve_pull_request_reviews=false`). The app pin on `ci-ok` excludes statuses set by people and other apps; it cannot stop a workflow holding a write token from creating a passing `ci-ok` itself, which the read-only token and the CI workflow's `permissions:` prevent.

A repo with CI has one branch ruleset, no bypass actors, targeting the release-branch set: require a pull request (0 approvals, `allowed_merge_methods: ["squash"]`); require status check `ci-ok` from GitHub Actions (`integration_id` 15368) with `strict_required_status_checks_policy: true` and `do_not_enforce_on_create: true`; block force pushes; restrict deletions. Strict up-to-date and the `gate` job are one mechanism, and neither is removed alone: strict keeps the merge refused while the head lacks the base tip, and `gate` covers what strict cannot see, a retargeted base, which starts no run. The status check does not gate branch creation ("Creating a release branch" does). No signed-commit or linear-history rule: squash gives both. An optional tag ruleset targeting `v*` only restricts updates and deletions; the release workflow's check is the release gate. Creating, changing (targets included), or disabling a ruleset is a security setting needing the user's yes each time.

Verify read-only: `gh api 'repos/{owner}/{repo}/rulesets/{id}'` shows `enforcement: active`, `bypass_actors: []`, `current_user_can_bypass: never`, targets equal to the release-branch set, and the rules above with their parameters; `gh api 'repos/{owner}/{repo}' --jq '[.allow_squash_merge, .allow_merge_commit, .allow_rebase_merge, .allow_auto_merge, .allow_update_branch, .delete_branch_on_merge, .squash_merge_commit_title, .squash_merge_commit_message]'` shows `[true,false,false,false,true,true,"COMMIT_OR_PR_TITLE","COMMIT_MESSAGES"]`; the fork-PR approval shows `all_external_contributors`; the workflow permissions show `read` and `false`.

## CI workflow

- `.github/workflows/ci.yml` runs only `on: pull_request`: the squash commit's tree is the tree the PR run tested, so nothing runs after the merge. No `paths:` filter. It sets `permissions: {}` at the top and gives each job only what it reads (`contents: read`; `ci-ok` adds `actions: read`); no workflow that runs on `pull_request` grants any write permission. No workflow uses `pull_request_target`, or a `workflow_run` that checks out or runs PR code: both run with the base repo's privileges. Every job sets `timeout-minutes`. Scheduled, fuzz, docs-deploy, and benchmark jobs live in other workflows.
- The first job, `gate`, proves the run tests the head's own tree. A `pull_request` run checks out the test merge of `refs/pull/<n>/merge`, whose second parent is the head; its tree equals the head's whenever the head contains the base tip, so a PR behind its base fails here in seconds:

  ```yaml
  gate:
    runs-on: ubuntu-latest
    timeout-minutes: 5
    permissions: {contents: read}
    steps:
      - uses: actions/checkout@<sha> # v5
        with: {fetch-depth: 2}
      - shell: bash
        env: {HEAD_SHA: "${{ github.event.pull_request.head.sha }}"}
        run: |
          h=$(git rev-parse --verify -q "$HEAD_SHA^{tree}") && [ "$(git rev-parse 'HEAD^{tree}')" = "$h" ] ||
            { echo "the tested merge differs from the PR head: update the branch"; exit 1; }
  ```

  Every repo's `gate` job is byte for byte the same.
- Every other job lists `gate` in its `needs`. When `gate` passes every job runs; nothing is skipped, and no job uses `continue-on-error`. Every job is in `ci-ok`'s `needs`, so `ci-ok` starts after all of them.
- The final job, `ci-ok`, the only required check, checks every other job of the run as of its latest attempt, so a job missing from `needs`, skipped after a failed `gate`, or skipped by a partial rerun still fails it:

  ```yaml
  ci-ok:
    if: always()
    needs: [gate, lint, test, cross]
    runs-on: ubuntu-latest
    timeout-minutes: 5
    permissions: {actions: read}
    steps:
      - shell: bash
        env: {GH_TOKEN: "${{ github.token }}"}
        run: |
          set -o pipefail
          gh api "repos/$GITHUB_REPOSITORY/actions/runs/$GITHUB_RUN_ID/jobs?filter=all&per_page=100" --paginate --jq '.jobs[]' \
            | jq -rs '[.[] | select(.name != "ci-ok")] | group_by(.name) | map(max_by(.run_attempt).conclusion) | unique[]' > c
          [ "$(cat c)" = success ] || { echo "jobs ended:"; cat c; exit 1; }
  ```

  `if: always()` exactly, since with `!cancelled()` a cancelled run skips `ci-ok` and a skipped check counts as success.
- Concurrency: `group: ci-${{ github.ref }}`, `cancel-in-progress: true`, so a newer push to a PR cancels its older run.
- Toolchain: every version `published-compatibility` requires CI to test (the range's oldest and newest on a compatible toolchain; a breaking toolchain's one toolchain series, each line its own), pinned and cached, from the official source; a mirror download is verified with minisign against the pinned Zig key, and an unverified download fails the job.
- Matrix: every platform the project claims - Linux x64 and arm64, macOS arm64, Windows x64 - plus cross builds for 32-bit, big-endian, wasm, and Windows arm64 where the language allows; shell code also under macOS's `/bin/bash`. The README claims nothing CI does not test.
- `.gitattributes` `* text=auto eol=lf` (check `git ls-files --eol` first where CRLF fixtures are intentional).
- Actions pinned by full commit SHA with a version comment (`uses: actions/checkout@<sha> # v5`): this forgoes Dependabot's security alerts for Actions, which cover only version-tag refs, in exchange for refs nobody can move; Dependabot version updates keep them current.

Nothing re-runs CI on a release branch, so a test that depends on something outside the tree (a runner image, a downloaded tool) can break between a PR run and a release; the next PR's run shows it.

## Releases

A commit is tested when it is the squash commit of a merged PR whose head has a passing `ci-ok` and the same tree. GitHub links a squash commit to its PR a few seconds after the merge, so the check asks again while it finds none. Tag only a tested commit on a branch of the release-branch set that has tags (not a version branch), and check it first; a tag can follow its merge at once. The check, given `$sha`, `$repo` (`owner/name`), and a token with `contents`, `checks`, and `pull-requests` read:

```sh
[ -n "$repo" ] && r=repos/$repo &&
for i in 1 2 3 4 5 6; do
  head=$(gh api "$r/commits/$sha/pulls" --jq \
    ".[] | select(.merged_at != null and .merge_commit_sha == \"$sha\") | .head.sha") || { head=; break; }
  [ -n "$head" ] && break
  [ "$i" = 6 ] || sleep 10
done &&
[ -n "$head" ] &&
ok=$(gh api "$r/commits/$head/check-runs?check_name=ci-ok&app_id=15368" \
  --jq '[.check_runs[] | select(.conclusion == "success")] | length') &&
[ "$ok" -gt 0 ] &&
t1=$(gh api "$r/git/commits/$sha" --jq .tree.sha) &&
t2=$(gh api "$r/git/commits/$head" --jq .tree.sha) &&
[ -n "$t1" ] && [ "$t1" = "$t2" ]
```

The release workflow repeats it, with its branch check, before publishing anything:

```yaml
permissions: {contents: write, checks: read, pull-requests: read}
steps:
  - uses: actions/checkout@<sha> # v5
    with: {fetch-depth: 0}
  - env: {GH_TOKEN: "${{ github.token }}", sha: "${{ github.sha }}", repo: "${{ github.repository }}"}
    run: |
      b=$(git branch -r --contains "$sha" --format='%(refname:lstrip=3)' | grep -Ex 'main|zig-[0-9]+\.[0-9]+|v[0-9]+(\.[0-9]+)?\.x' || true)
      [ -n "$b" ] || { echo "tag is on no branch that releases"; exit 1; }
      [ -n "$repo" ] && r=repos/$repo &&
      for i in 1 2 3 4 5 6; do
        head=$(gh api "$r/commits/$sha/pulls" --jq \
          ".[] | select(.merged_at != null and .merge_commit_sha == \"$sha\") | .head.sha") || { head=; break; }
        [ -n "$head" ] && break
        [ "$i" = 6 ] || sleep 10
      done &&
      [ -n "$head" ] &&
      ok=$(gh api "$r/commits/$head/check-runs?check_name=ci-ok&app_id=15368" \
        --jq '[.check_runs[] | select(.conclusion == "success")] | length') &&
      [ "$ok" -gt 0 ] &&
      t1=$(gh api "$r/git/commits/$sha" --jq .tree.sha) &&
      t2=$(gh api "$r/git/commits/$head" --jq .tree.sha) &&
      [ -n "$t1" ] && [ "$t1" = "$t2" ] ||
        { echo "$sha is not a tested squash commit"; exit 1; }
```

It also fails unless the tag is `v<major>.<minor>.<patch>` and equals the version in the project's manifest (`build.zig.zon`, `Cargo.toml`, ...). The branch regex expresses the release-branch set without version branches. This replaces re-running the test matrix on the tag.

The release body is that version's CHANGELOG section (carrying every release-notes item `published-compatibility` requires), or without a CHANGELOG notes written to the same headings; never GitHub's generated notes. GitHub shows every newline in release notes as a line break, so the workflow pipes the extracted section through this program, the same in every repo, which joins each paragraph and list item onto one line and leaves code blocks, headings, table rows, and link definitions as they are (CHANGELOG.md keeps its wrapping); notes posted by hand go through `gh release edit --notes-file` with one line per paragraph. A project shipping binaries creates the release as a draft, uploads every asset with a `SHA256SUMS` (which its installer verifies, where it has one), then publishes. Every repo that publishes releases has immutable releases enabled (a security setting; propose it for one that does not), so a published release's tag cannot move and its assets cannot be replaced; its title and notes stay editable.

```sh
awk '
  function flush() { if (buf != "") print buf; buf = "" }
  /^[[:space:]]*(```|~~~)/ { flush(); fence = !fence; row = 0; print; next }
  fence { print; next }
  /^[[:space:]]*$/ { flush(); row = 0; print; next }
  /^[[:space:]]*#+([[:space:]]|$)/ { flush(); row = 0; print; next }
  /^[[:space:]]*\[[^]]+\]:[[:space:]]/ && buf == "" { row = 0; print; next }
  /^[[:space:]]*\|/ && (buf == "" || row) { flush(); row = 1; print; next }
  /^[[:space:]]*>/ && buf ~ /^[[:space:]]*>/ { sub(/^[[:space:]]*>[[:space:]]?/, ""); buf = buf " " $0; next }
  /^[[:space:]]*([-*+]|[0-9]+[.)])[[:space:]]/ || /^[[:space:]]*>/ { flush(); row = 0; buf = $0; next }
  { row = 0; if (buf == "") buf = $0; else { sub(/^[[:space:]]+/, ""); buf = buf " " $0 } }
  END { flush() }
'
```

## Repos without CI

Until the user agrees to add CI (propose it), a published repo without CI has no ruleset: the user's own changes are pushed directly to the target after the local checks, each push with its own yes, and contributor PRs are squash-merged with the merge command of Landing, `$head` being the head the local checks ran on in isolation, with the message and author rules of "Contributor and Dependabot PRs". A release tags, and a version branch starts at, a commit that reached its branch this way.

## Contributor and Dependabot PRs

Review with `review-pull-request`; a PR that is spam, unrelated to the project, or generated without understanding of it gets a short close proposal instead. PR-controlled code stays untrusted through the merge: its builds and tests, local checks included, run only in the isolated environment `review-pull-request` requires (none available: stop and ask). Only git and gh operations that run no PR-controlled code (committing, signing, pushing, the merge command, API calls) run on the host, in a checkout whose git hooks run no repo-tracked code. Dependabot's workflow-pin bumps are among the changes the user reads first (see the top of this skill).

- **Who changes what.** Ask the contributor, in the review, for changes to design, behavior, or tests, and, when maintainer edits are off, for updating a PR that fell behind. When maintainer edits are allowed, push your own fixes (conflicts, formatting, a CHANGELOG entry, a CI bump) to the PR branch as new commits, each with the user's yes. When they are off, a fix the PR's `ci-ok` needs is asked of the contributor, and any other (a CHANGELOG entry) lands as your own PR after the merge. When a PR has waited on its author for 30 days after your latest request (no push, no reply; a reply promising the work restarts the count once), propose to the user finishing it yourself or closing it as not planned with an invitation to reopen.
- **The squash message.** Write it to the repo's conventions in `msg` and check it with `~/.agents/hooks/commit-msg-check.py msg`. GitHub makes the PR's opener the commit's author. Add a `Co-authored-by:` trailer for every other author of the PR's commits except the user, and for the user only when the user's code is in it, as `git config user.name` and `user.email` print in that repo. A co-author line uses the address on that author's commit when GitHub links it to their account (`gh api 'repos/{owner}/{repo}/commits/<sha>' --jq .author.login` is not null), otherwise `<id>+<login>@users.noreply.github.com` (`gh api users/<login> --jq .id`). A PR from another of the user's own accounts gets no co-author line, thanks, or praise. The CHANGELOG entry names no one; the commit's author credits the contributor.
- **Merging.** Ask one yes, showing the PR, its reviewed head SHA, the squash message, its author, and the issues the merge closes. `$head` must be that reviewed head, or the merge `gh pr update-branch` makes on it (first parent the reviewed head, second on the target); any other new head is reviewed again and needs a new yes. The yes covers waiting for `ci-ok` (Landing, step 4), `gh pr update-branch <n>` (merge mode, never `--rebase`) when the base moves without conflict and the branch accepts maintainer pushes (Dependabot's always does), one rerun of a setup failure, and the merge command of Landing with `$email` empty. Contributors' and Dependabot's commits never reach the target; only the squash commit does.
- **Finishing a PR.** When the user chooses to finish a PR that waited 30 days, squash the contributor's work and your fixes into one local commit with a `Co-authored-by:` trailer for each contributor (addresses as above), land it as Landing says, and close the original with a comment linking the merged PR; the user is its author, and the original shows Closed.
- **Closing.** Post any closing comment with the user's yes; it says plainly what landed and what changed, and why.
- **Dependabot PRs** follow the same flow and wait on no one. `dependabot.yml` groups each ecosystem's updates into one PR per repo, monthly.

**Issues and replies.** Reply within 7 days to every person (not Dependabot or another bot) who opened an issue or PR the user has not answered, or whose latest comment or push, on any issue or PR whoever opened it, came after the user's last comment there and asks something of the user or answers the user's request; draft it, and post with the user's yes. Triage each new issue: a bug report missing the version or a minimal reproduction gets a request for them; a feature request is the user's decision (draft a recommendation with its reason; never promise); a question is answered and closed as completed; a duplicate is closed as duplicate, linking the original; one belonging to another repo of the same account is proposed for issue transfer (another account's: reply with a link and close as not planned). An issue waiting on its author for 30 days after the latest request is proposed for closing as not planned with an invitation to reopen. Close as completed only what was fixed or answered, as not planned what was declined or could not be reproduced. A merge that does not close its issue (`Refs`, a fix on a branch other than the default): reply naming where the fix is and which branches still wait for a backport, and propose closing the issue once the last covered branch's PR merges. A fix reply names its release once published, or says it will be in the next release, without a date. No stale bot. Never argue with a hostile or abusive participant: propose hiding the comment, locking the conversation, a temporary interaction limit, or blocking the participant. Each close, lock, hide, limit, block, or transfer needs the user's yes.

## Bringing a repo in

A new published repo starts with all of it; an existing one is brought in once, one step at a time, each with the user's yes, in this order: the settings of "Repository settings and the ruleset", with any existing tag ruleset reduced to restricting updates and deletions (until the next step lands, the old release workflow still refuses untested tags); a PR to the default branch bringing `ci.yml` to the standard (trigger, concurrency, `gate`, `ci-ok`; a workflow under another name, such as `test.yml`, renamed to `ci.yml`, and every README badge for it removed) and the release workflow's check with its permissions, merged once its `ci-ok` passes; the same PR for each open line and branch, against it (a frozen one gets it when reopened); the ruleset, replacing any existing branch ruleset, verified read-only, its targets and the release workflow's regex expressing the release-branch set; deleting leftover `ci/` branches; `.gitattributes`; README Compatibility; `SECURITY.md` and private vulnerability reporting; secret scanning with push protection; Dependabot (version updates for Actions and the repo's Go, Rust, or npm ecosystem; alerts and security updates); watch with all activity. Afterwards verify read-only: `gh api 'repos/{owner}/{repo}' --jq .security_and_analysis` (secret scanning and push protection enabled; Dependabot security updates enabled where Dependabot supports an ecosystem the repo uses), `gh api 'repos/{owner}/{repo}/private-vulnerability-reporting'` enabled, `gh api 'repos/{owner}/{repo}/vulnerability-alerts'` succeeding (alerts on), `dependabot.yml` present, the settings and ruleset as above, and the subscription `subscribed`.

The first repo brought in also settles, in a scratch repository (created and deleted with the user's yes), what GitHub's documentation leaves open: that a ruleset's `pull_request` rule lets a new branch matching its targets be pushed (else "Creating a release branch" has no route and goes to the user); that a squash merge lands exactly the subject and body given, adding no trailers, for a one-commit PR, a PR with a second author, a PR holding an "Update branch" merge, and an empty body (which must land empty); that `--author-email` sets the squash commit's author and it stays verified; that the release check runs with `checks: read` and `pull-requests: read`; that a `ci-ok` from a fork's own Actions run never appears in the base repo's check runs; that a PR behind its base fails `gate`; and that the release check passes for a merged squash commit and fails for a commit that is not one. A behavior that differs stops the bring-in and goes to the user, as does any gap found later: the gate, the ruleset, and the landing yes are not weakened to fit it.

Each account that owns published repos has a public `.github` repository, created with the user's yes, holding default community files that every repo without its own uses: a CONTRIBUTING file (that the checks are the ones the repo's CI workflow runs; that a PR which falls behind its base is updated before it merges; that contributors need not sign, squash, or write a CHANGELOG entry; that PRs are squash-merged with a message the maintainer writes, the PR's author becoming the commit's author; that the maintainer may push fixes to a PR that allows maintainer edits; and that a PR the maintainer finishes is closed with a link to the merged change, crediting the contributor as co-author) and issue forms asking for the project and toolchain versions and a minimal reproduction. A repo adds its own file only where it differs - except issue templates: a repo with any file in its own `.github/ISSUE_TEMPLATE` gets none of the defaults, so it copies every form it keeps. No code of conduct or funding file unless the user asks.
