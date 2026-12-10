---
name: release-discipline
description: Use when tagging, publishing, or cutting a release - a git tag, a release/publish workflow, or shipping a package or binary. Tags only a commit already landed on the branch it releases from, and verifies CI passed on that commit's tree before publishing.
---

# Release discipline

Tag only a commit already on main or a line or series branch (a version branch has no tags; landing on it is its release); those branches receive commits only by squash-merged PRs whose `ci-ok` passed (`repo-workflow`). Before tagging, check that the commit is on that branch and that it is tested: the squash commit of a merged PR whose head passed `ci-ok` with the same tree (`repo-workflow`'s "Releases" has the check); the release workflow re-verifies both before publishing. Nothing is inferred from a branch's history. In a repo without CI, tag only a commit that reached its branch after the local checks passed.

Tagging and publishing each need the user's yes. A version's CHANGELOG section is fixed in the tag's source once tagged. Before the commit that dates it lands, read it as someone new to the project would: every sentence says plainly what changed and claims no more than the code, tests, and README show. Fix any that does not in that commit, and show the section when asking to tag. When one fix ships on several branches, release each as soon as its PR merges, in any order; a port's base precedes its port, and a security advisory waits as `published-compatibility`'s "Fixes" says. Mark a release Latest only when it is the highest version published so far (`gh release create --latest=false`, or the release workflow's `make_latest: false`, otherwise).

Release notes, binary assets, and the release workflow's checks follow `repo-workflow`'s "Releases" section.
