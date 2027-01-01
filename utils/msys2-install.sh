#!/usr/bin/env bash

# Install MSYS2 packages with pacman on a GitHub Windows runner, retrying with
# backoff.  The MSYS2 mirrors sometimes stall long enough for libcurl's
# low-speed limit to give up ("Operation too slow"), which failed CI on a
# database sync with nothing wrong in the build.  A later try almost always
# gets through.
#
# Usage, from Git Bash (`"shell": "bash"`):
#
#     bash utils/msys2-install.sh mingw-w64-ucrt-x86_64-llvm ...

set -u

pacman="${PACMAN:-/c/msys64/usr/bin/pacman.exe}"
tries="${MSYS2_TRIES:-5}"
delay=15

for ((i = 1; i <= tries; i++)); do
	# -Sy on every try, since the failure is usually in the database sync
	if "$pacman" -Sy --noconfirm --needed "$@"; then
		exit 0
	fi
	if ((i < tries)); then
		echo "pacman failed (try $i of $tries), retrying in ${delay}s" >&2
		sleep "$delay"
		delay=$((delay * 2))
	fi
done

echo "pacman failed $tries times, giving up" >&2
exit 1
