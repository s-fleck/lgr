# Agent instructions for lgr

## Change workflow: one change, one PR, squash merge

`master` is PR-only. Never commit on it or push to it, not even for
small changes. The only exception is when the owner explicitly asks for
it.

1.  **Branch** from an up-to-date `origin/master` before the first edit.
    Name it `feat|fix|docs|chore/<slug>`, or `<type>/<issue>-<slug>` if
    there is an issue. WIP commits are fine because the merge squashes
    them.
2.  **Finish on the branch.** Code, tests, `NEWS.md`, the version bump
    (see below), `man/` and OpenSpec artifacts belong in the same PR.
    Never open a separate PR for bookkeeping. Unrelated changes get
    their own branch and PR.
3.  **Check locally** before pushing: `devtools::test()` when R code
    changed, and `devtools::check()` when the exported API,
    documentation or `DESCRIPTION` changed. The local checks decide
    whether a PR can be merged. CI also runs `R CMD check` on every PR,
    but don’t wait for it. If it fails after the merge, fix it in a new
    PR.
4.  **Open one PR** against `master`. Its title becomes the commit
    subject on `master`, so describe the change and leave out the
    `(#<n>)` suffix, which GitHub adds. The body says what changed and
    why in a few lines, plus `Fixes #<n>` if there is an issue.
5.  **Merge only after the owner approves**, and always as a squash
    merge: `gh pr merge <n> --squash`. If the merge is refused, report
    it. Don’t bypass it with `--admin` or a direct push.
6.  **Clean up** once the PR is confirmed as merged:
    `git switch master && git pull --prune --ff-only && git branch -D <branch>`.
    `-D` is needed because a squash-merged branch is never an ancestor
    of `master`. Delete only the branch that was just merged.

## General

- Prefer **KISS** (Keep It Simple, Stupid) solutions.
- Prioritize **user experience** over clever implementations.
- Avoid introducing abstractions unless they significantly reduce
  complexity or duplication.
- Maintain consistency with the existing architecture and coding style.
- lgr supports R \>= 3.6. Do not use the native pipe `|>` or `\(x)`
  lambdas in the package, its tests or its docs, because they need R
  4.1. This overrides `r-package-style-guide` and
  `r-package-development`.

## Changelog

- Update the NEWS.md file whenever we archive an openspec with
  /opsx-archive. Try to add only one or maximum two entries for a single
  spec. Follow the `r-news-styleguide` skill.

## Version Bump

- Every PR that changes the package bumps the version, as its last step
  before the merge: promote the `NEWS.md` development block to a dated
  `# lgr x.y.z (YYYY-MM-DD)` heading and set the same `Version:` in
  `DESCRIPTION`. No `.9000` suffix.
- Choose the version with the `semver` skill. Before 1.0, breaking
  changes and new features bump the minor version, everything else the
  patch version.
- No bump and no `NEWS.md` entry for PRs that do not affect users of the
  package: only tests, CI, agent tooling or OpenSpec artifacts.
- If another PR was merged first and took the version, update the branch
  from `master` and use the next one.
- Not every version goes to CRAN. Use the `lgr-release` skill when asked
  to tag a release or submit it to CRAN.

## Skills

- Agent tooling lives in `.claude/skills/<name>/SKILL.md` (read by
  Claude Code and opencode alike).
- `r-news-styleguide`, `r-package-development`, `r-package-style-guide`,
  `r-package-testing`, `r-roxygen`, `semver` — vendored from the
  agent-tools repo, byte-identical.
- `lgr-release` — lgr-local: tagging a release and submitting it to
  CRAN.
