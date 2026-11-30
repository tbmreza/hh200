## npmjs

```sh
npm pack --dry-run
npm pack
npm i <path_to_mauikut_tgz>
# npm login --scope=@mauikut
# npm publish  # `npm version patch` probably required
```

Ideally we test releases for every channel where our deps are available.

- [ ] debian (apt)
- [ ] alpine (docker, github & gitlab ci/cd)
- [ ] nix (macos, windows wsl)
- [ ] windows (winget, scoop)

Awesome but not essential for now:
- [ ] wasm
- [ ] android (as an app that manages and runs .hhs scripts)

Where we don't see prospect users:
- embedded systems (maybe even impossible with haskell GC)

## Arch Linux (pacman)

`releases/arch/PKGBUILD` repackages the release tarball. `.github/workflows/pacman-repo.yml` runs on
every published release: `releases/arch/build-repo.sh <tag>` builds the package and a one-package
repository (`hh200.db`, `hh200.files`), and the workflow uploads them to the `pacman` release (a
prerelease, so it never becomes "latest", which `install.sh` reads). To repackage a version, or to fill
the repository for the first time, run the workflow by hand with the tag (and a higher `pkgrel` to
repackage the same version).

Local build, on Arch, not as root: `releases/arch/build-repo.sh v0.1.0` writes to `releases/arch/repo/`.
The release tarball must already be on GitHub.
