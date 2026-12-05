---
name: upgrade-packages
description: Upgrade installed packages and freeze their versions. Use when the user asks to update or pull all packages, or to freeze package versions.
compatibility: Requires a running Emacs server, Git, and local package-vc checkouts under elpa/.
---

Upgrade every installed package-vc package, write a newer release tag into its `:vc` revision, and reinstall that package at the new pin.

## Local settings

This configuration manages packages with package.el.

- Emacs configuration directory: `~/.emacs.d`
- Pins: `:vc` revisions in `init.el`
- Package history: the Git checkout at `elpa/<package>`

Edit these settings when the local layout changes.

The package name is the symbol in `:vc (PACKAGE ...)`. When `:vc` has no package symbol, the package name is the `use-package` name.

## Workflow

1. Start in the Emacs configuration directory.
2. In the running Emacs, evaluate `(package-vc-upgrade-all)` with `emacsclient --eval`. Do not start another Emacs. If `emacsclient` cannot connect, stop.

   The call returns before the pulls finish. Poll that same session until it has no live process whose command ends in `git`, or 10 minutes pass. On timeout, stop before changing any pin.

   `package-vc-upgrade-all` fetches through `vc-pull`. These checkouts are detached, so the pull leaves `HEAD` where it is. A non-zero pull still fetches. Take versions from the fetched upstream tip and its tags, not from checkout `HEAD` and not from the pull's exit status.
3. For each pinned package whose `elpa/<package>` directory is a Git checkout, choose the next pin:

   - The upstream tip is the first ref that exists among `origin/HEAD`, `origin/main`, and `origin/master`.
   - The candidate is the tag `git describe --tags --abbrev=0 <tip>` prints. That is the nearest tag reachable from the tip, in the form the repository uses. When the command fails, there is no candidate.
   - When the current `:rev` resolves to a commit and that commit is a strict ancestor of the candidate, the next pin is that tag. This covers a tag pin and a commit-hash pin. Step 4 writes it into `:rev`.
   - Otherwise the next pin stays the current `:rev` string. This covers a pin that is already that tag, a pin that does not resolve, a pin that is not an ancestor of the candidate, a checkout with no upstream tip, and a checkout with no tag reachable from that tip.

4. In `init.el`, replace only the `:rev` string of each package whose next pin differs from its current pin. Compare with `git diff` first.

5. For each package whose `:rev` changed, reinstall it and its dependencies in the running Emacs.

   Delete the package with `package-delete`, passing force and nosave, so `package-selected-packages` stays unchanged. Then delete each non-built-in dependency named in its `Package-Requires` the same way. Delete the package before its dependencies.

   Reinstall each dependency before the package. A dependency that has its own `:vc` pin is installed with `package-vc-install` at that pin. Any other dependency is installed with `package-install` and dont-select. Do not refresh package archives unless the cached tarball is missing. Then refresh and install the version the archive currently offers.

   Then install the package with `package-vc-install` at the new `:rev`. When the `:vc` form has a `:url`, pass that URL. The checkout then matches the pin that step 6 commits.
6. Leave the diff unstaged. Use the `/report-package-updates` skill to report the changed pins and commit that diff.

## Safety boundaries

- Do not run `package-upgrade`, `package-upgrade-all`, or an archive refresh.
- Do not edit `custom.el` or `local.el`.
- When an uncommitted change already covers a `:rev` line, leave that line and name the pin.
