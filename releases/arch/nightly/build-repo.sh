#!/usr/bin/env bash
# Build the hh200-nightly pacman package from a nightly tarball and write a one-package pacman
# repository (package + hh200-nightly.db + hh200-nightly.files) into OUT_DIR.
#
# Usage: releases/arch/nightly/build-repo.sh <tarball> <pkgver> [out_dir]
#   tarball  hh200-nightly-linux-x86_64.tar.gz from hh200/package-release.sh nightly
#   pkgver   e.g. 0.0.1.r142.gcaf194b18f3a (no hyphens; must grow with every build)
#   out_dir  default: releases/arch/nightly/repo
#
# Needs an Arch system (makepkg, repo-add) and must not run as root (makepkg refuses).
set -euo pipefail

TARBALL="$(cd "$(dirname "${1:?Usage: $0 <tarball> <pkgver> [out_dir]}")" && pwd)/$(basename "$1")"
PKGVER="${2:?Usage: $0 <tarball> <pkgver> [out_dir]}"
SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
OUT_DIR="$(mkdir -p "${3:-${SCRIPT_DIR}/repo}" && cd "${3:-${SCRIPT_DIR}/repo}" && pwd)"
REPO_NAME="hh200-nightly"

case "${PKGVER}" in
  *[!A-Za-z0-9._+]*|'') echo "pkgver may only hold letters, digits, '.', '_' and '+': ${PKGVER}" >&2; exit 1 ;;
esac

BUILD_DIR="$(mktemp -d)"
trap 'rm -rf "${BUILD_DIR}"' EXIT

cp "${SCRIPT_DIR}/PKGBUILD" "${BUILD_DIR}/PKGBUILD"
cp "${TARBALL}" "${BUILD_DIR}/hh200-nightly-linux-x86_64.tar.gz"
cd "${BUILD_DIR}"

SUM="$(sha256sum hh200-nightly-linux-x86_64.tar.gz | cut -d' ' -f1)"
sed -i -e "s/^pkgver=.*/pkgver=${PKGVER}/" -e "s/^sha256sums=.*/sha256sums=('${SUM}')/" PKGBUILD

echo "==> Building ${REPO_NAME} ${PKGVER}"
makepkg -f --noconfirm

PKG_FILE="$(makepkg --packagelist)"
cp "${PKG_FILE}" "${OUT_DIR}/"

# One package per repo: start the database fresh so it only lists this build.
rm -f "${OUT_DIR}/${REPO_NAME}".{db,files}{,.tar.gz}{,.old}
repo-add "${OUT_DIR}/${REPO_NAME}.db.tar.gz" "${OUT_DIR}/$(basename "${PKG_FILE}")"

# repo-add makes the .db and .files names symlinks; release assets can't be symlinks.
for f in db files; do
  rm -f "${OUT_DIR}/${REPO_NAME}.${f}"
  cp "${OUT_DIR}/${REPO_NAME}.${f}.tar.gz" "${OUT_DIR}/${REPO_NAME}.${f}"
done

echo "==> Repository written to ${OUT_DIR}:"
ls -1 "${OUT_DIR}"
