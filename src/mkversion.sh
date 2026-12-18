#!/bin/sh
# Writes src/versions.inc from git, and prints the version.
#
# Nobody edits a version number.  A release is a git tag (v0.63).  A build
# made at the tag says "0.63".  A build made 14 commits later says
# "0.63-14-g1783ae0" (last release, changes since, the commit).  "-dirty"
# on the end means it was built with changes that were not committed.
#
# With no git (a source tarball), the versions.inc that came with the
# tarball is kept.

cd "$(dirname "$0")" || exit 1

v=""
# Only ask git if this source is the repository (not a tarball unpacked
# inside some other repository).
if git ls-files --error-unmatch tr.pas >/dev/null 2>&1; then
    v=$(git describe --tags --always --dirty --match 'v[0-9]*' 2>/dev/null | sed 's/^v//')
fi

if [ -z "$v" ]; then
    if [ -f versions.inc ]; then
        sed -n "s/^CONST Version = 'Linux \(.*\)';/\1/p" versions.inc
        exit 0
    fi
    v=unknown
fi

new="//written by mkversion.sh at build time - do not edit, do not commit
CONST Version = 'Linux $v';
      PostVersion = 'Linux $v';"

# Leave the file alone when nothing changed, so make does not rebuild.
if [ ! -f versions.inc ] || [ "$new" != "$(cat versions.inc)" ]; then
    printf '%s\n' "$new" > versions.inc
fi

echo "$v"
