#!/usr/bin/env bash
# Build the hh200 pacman package for a GitHub release and write a pacman repository
# (package + hh200.db + hh200.files) into OUT_DIR, ready to upload to the `pacman` release.
#
# Usage: releases/arch/build-repo.sh <version> [out_dir] [pkgrel]
#   version  release tag, e.g. v0.1.0 (the tarball must already be on GitHub Releases)
#   out_dir  default: releases/arch/repo
#   pkgrel   default: 1
#
# Needs an Arch system (makepkg, repo-add) and must not run as root (makepkg refuses).
set -euo pipefail

VERSION="${1:?Usage: $0 <version> [out_dir] [pkgrel]}"
PKGVER="${VERSION#v}"
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
OUT_DIR="$(mkdir -p "${2:-${SCRIPT_DIR}/repo}" && cd "${2:-${SCRIPT_DIR}/repo}" && pwd)"
PKGREL="${3:-1}"
REPO_NAME="hh200"

BUILD_DIR="$(mktemp -d)"
trap 'rm -rf "${BUILD_DIR}"' EXIT

cp "${SCRIPT_DIR}/PKGBUILD" "${BUILD_DIR}/PKGBUILD"
cd "${BUILD_DIR}"

sed -i -e "s/^pkgver=.*/pkgver=${PKGVER}/" -e "s/^pkgrel=.*/pkgrel=${PKGREL}/" PKGBUILD

# Replace the sha256sums block with the sums of this version's sources.
SUMS="$(makepkg -g 2>/dev/null)"
awk -v sums="${SUMS}" '
  /^sha256sums=\(/ { skip = 1; print sums }
  skip { if ($0 ~ /\)[[:space:]]*$/) skip = 0; next }
  { print }
' PKGBUILD > PKGBUILD.new
mv PKGBUILD.new PKGBUILD

echo "==> Building ${REPO_NAME} ${PKGVER}-${PKGREL}"
makepkg -f --noconfirm

PKG_FILE="$(makepkg --packagelist)"
cp "${PKG_FILE}" "${OUT_DIR}/"

# One package per repo: start the database fresh so it only lists this build.
rm -f "${OUT_DIR}/${REPO_NAME}".{db,files}{,.tar.gz}{,.old}
repo-add "${OUT_DIR}/${REPO_NAME}.db.tar.gz" "${OUT_DIR}/$(basename "${PKG_FILE}")"

# repo-add makes hh200.db and hh200.files symlinks; release assets can't be symlinks,
# and pacman downloads hh200.db by that name, so replace them with real files.
for f in db files; do
  rm -f "${OUT_DIR}/${REPO_NAME}.${f}"
  cp "${OUT_DIR}/${REPO_NAME}.${f}.tar.gz" "${OUT_DIR}/${REPO_NAME}.${f}"
done

cp PKGBUILD "${OUT_DIR}/PKGBUILD"
echo "==> Repository written to ${OUT_DIR}:"
ls -1 "${OUT_DIR}"
