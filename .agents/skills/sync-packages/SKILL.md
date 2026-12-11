---
name: sync-packages
description: Pull the latest Emacs configuration and reinstall package-vc packages and their dependencies to match the :vc revisions pinned in init.el. Use when syncing installed packages on a machine after updates, or when reinstalling packages to match init.el pins.
compatibility: Requires a running Emacs server, Git, and local package-vc checkouts under elpa/.
---

Pull the latest configuration in `~/.emacs.d`, find every pinned package-vc package whose local checkout does not match its `:vc` revision in `init.el`, and reinstall each such package and its dependencies at the pinned revision.

## Local settings

This configuration manages packages with package.el.

- Emacs configuration directory: `~/.emacs.d`
- Pins: `:vc` revisions in `init.el`
- Package history: the Git checkout at `elpa/<package>`

Edit these settings when the local layout changes.

The package name is the symbol in `:vc (PACKAGE ...)`. When `:vc` has no package symbol, the package name is the `use-package` name.

## Workflow

1. Start in the Emacs configuration directory.
2. Unless invoked from `/upgrade-packages` with local `init.el` pin edits, check that tracked files have no uncommitted changes and pull with `git pull --ff-only`. If tracked files have uncommitted changes or the pull fails, stop.
3. Verify `emacsclient --eval` can connect to the running Emacs server. Do not start another Emacs. If `emacsclient` cannot connect, stop.
4. Select the pinned `:vc` packages to reinstall:

   - When invoked from `/upgrade-packages`, select only the packages whose `:rev` changed in `init.el`.
   - When the user names specific commits or packages, limit selection to those packages.
   - Otherwise, check every `:vc` pin in `init.el` whose `elpa/<package>` directory is a Git checkout. Resolve `<rev>^{commit}` in `elpa/<package>` and compare it with `HEAD`:
     - When `<rev>^{commit}` resolves to `HEAD`, the package is already synced; skip it.
     - When `<rev>^{commit}` resolves to a different commit, select the package.
     - When `<rev>^{commit}` does not resolve locally, compare `<rev>` (ignoring any leading `v`) against the package's installed version in `package-alist`. If they match, skip it; otherwise select the package.
   - Report any pinned package that has no Git checkout at `elpa/<package>` and skip it.
   - If no package needs reinstalling, report that and stop.

5. For each selected package, reinstall it and its dependencies in the running Emacs. Skip a package if it was already reinstalled at its current `:rev` as a dependency of an earlier package.

   Delete the package with `package-delete`, passing force and nosave, so `package-selected-packages` stays unchanged. Then delete each non-built-in dependency named in its `Package-Requires` the same way. Delete the package before its dependencies.

   Reinstall each dependency before the package. A dependency that has its own `:vc` pin is installed with `package-vc-install` at that pin. Any other dependency is installed with `package-install` and dont-select. Do not refresh package archives unless the cached tarball is missing. Then refresh and install the version the archive currently offers.

   Then install the package with `package-vc-install` at its `:rev` from `init.el`. When the `:vc` form has a `:url`, pass that URL.

6. Verify that each reinstalled package's `elpa/<package>` `HEAD` and `package-alist` entry match its `:rev`, that `package-selected-packages` is unchanged, and that `git status --short` shows no unexpected edits. Report the updated packages.

## Safety boundaries

- Do not edit `init.el`, `custom.el`, or `local.el`.
- Do not create commits, push, amend, reset, or force-pull (`git pull --ff-only` only).
- Do not run `package-upgrade`, `package-upgrade-all`, `package-vc-upgrade-all`, or an archive refresh (except when a dependency's cached tarball is missing during reinstall).
