---
name: lgr-release
description: Use when releasing the lgr package — checking that master is ready, tagging a version, and preparing the CRAN submission. Triggers on "cut a release", "prep for release", "tag a release", "submit to CRAN". Not for the version bump of a single change, see the version bump rules in AGENTS.md.
metadata:
  author: Stefan Fleck
  version: "2.0.0"
---

# lgr release

Releasing a version of lgr: final checks, tag, CRAN. Every PR already bumps the version and dates its `NEWS.md` entries (see `AGENTS.md`), so a release is simply the current `master`. Not every version is released, so CRAN may skip version numbers.

## When To Use

- "Cut a release" / "prep for release" / "tag a release" / "submit to CRAN".

## Preconditions

- Everything that belongs in the release is merged, and `openspec/changes/` contains no finished change that is not archived.
- You are on an up-to-date `master` with a clean working tree, and its CI passes.
- `Version:` in `DESCRIPTION` equals the newest dated heading in `NEWS.md`, and the development block above it is empty.

## Steps

1. **Review what shipped** — compare the `NEWS.md` versions since the last release tag with the merged PRs and the archived openspec changes. Ask the user about anything user-visible that is missing before continuing.
2. **Check** — run the full test suite and `R CMD check --as-cran`; the `.github/workflows/R-CMD-check.yaml` workflow runs the same. Fix what blocks the release in a normal PR with its own version bump, then start again.
3. **Tag** — after the owner approves, `git tag x.y.z` on the current commit of `origin/master` and push the tag. Use a bare version (`0.5.0`, `0.5.2`); older releases used a `v` prefix.
4. **Submit to CRAN** (only when asked):
   - Create a branch `chore/cran-x.y.z` and refresh `cran-comments.md` — the notes that go with the tarball.
   - Build the tarball from the tagged commit (`R CMD build .`) and submit it.
   - Record the submission in `CRAN-SUBMISSION`: `Version:`, `Date:` (UTC), `SHA:` (the commit SHA that the release tag points to).
   - Open one PR with both files, titled `Submit x.y.z to CRAN`. It needs no version bump, because neither file is part of the package.
5. **If CRAN asks for changes** — fix them in a normal PR, which bumps the version, and release that version.

## Red Flags — Stop And Reconsider

- `DESCRIPTION` `Version:` and the newest dated heading in `NEWS.md` disagree.
- The `NEWS.md` development block contains entries: a PR was merged without its version bump.
- A release is cut with uncommitted or untested changes in the tree.
- `Version:` has a `.9000` development suffix.
- A user-visible change from an archived openspec change is missing from `NEWS.md`.
