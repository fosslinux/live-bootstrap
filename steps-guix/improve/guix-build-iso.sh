#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later

set -e

. /steps/bootstrap.cfg
. /steps/env
. /steps-guix/improve/local-distfiles-http.sh

guix_localstate_dir="/var/guix"
daemon_socket="${guix_localstate_dir}/daemon-socket/socket"
channel_repo="/var/lib/guix/local-channels/guix"
guix_profile="${guix_localstate_dir}/profiles/per-user/root/current-guix"
script_dir="$(dirname -- "$0")"
out_dir="/external/guix-images"
export GUIX_DAEMON_SOCKET="${daemon_socket}"

mkdir -p "${out_dir}"
work_dir="$(mktemp -d "${out_dir}/.build.XXXXXX")"
cleanup() {
    stop_distfiles_http_server
    rm -r -- "${work_dir}"
}
trap cleanup EXIT
trap 'exit 1' INT TERM HUP

# Package the channel's branch and objects without copying its working tree,
# Git configuration, or reflogs.
channel_branch="$(git -C "${channel_repo}" symbolic-ref --short HEAD)"
GUIX_INSTALL_CHANNEL_REPO="${work_dir}/guix"
export GUIX_INSTALL_CHANNEL_REPO
git init -q --bare --template= --initial-branch="${channel_branch}" "${GUIX_INSTALL_CHANNEL_REPO}"
git -C "${channel_repo}" -c pack.threads=1 push -q --no-thin \
    "${GUIX_INSTALL_CHANNEL_REPO}" "refs/heads/${channel_branch}:refs/heads/${channel_branch}"
channel_commit="$(git -C "${channel_repo}" rev-parse "refs/heads/${channel_branch}")"
embedded_commit="$(git --git-dir="${GUIX_INSTALL_CHANNEL_REPO}" rev-parse "refs/heads/${channel_branch}")"
test "${embedded_commit}" = "${channel_commit}"
printf 'Embedding Guix channel %s at %s\n' "${channel_branch}" "${embedded_commit}"

start_distfiles_http_server
iso_store_path="$(
    # The pulled x86_64 Guix comes with its own Guile and compiled modules.
    unset GUILE_LOAD_PATH GUILE_LOAD_COMPILED_PATH GUILE_SYSTEM_PATH \
        GUILE_SYSTEM_COMPILED_PATH GUILE_EXTENSIONS_PATH \
        GNUTLS_GUILE_EXTENSION_DIR LD_LIBRARY_PATH
    "${guix_profile}/bin/guix" system image \
        --system=x86_64-linux \
        -t iso9660 \
        -c "${JOBS}" \
        --max-silent-time=36000 \
        --no-substitutes "${script_dir}/guix-installation-os.scm"
)"

iso_name="guix-system-install-x86_64.iso"
cp "${iso_store_path}" "${work_dir}/${iso_name}"
mv -f "${work_dir}/${iso_name}" "${out_dir}/${iso_name}"
printf '%s\n' "${out_dir}/${iso_name}"
