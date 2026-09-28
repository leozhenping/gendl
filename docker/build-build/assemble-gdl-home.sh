#!/bin/bash
# Copyright 2026 Genworks International
#
# This file is part of the General-purpose Declarative Language
# project (Gendl), free software under the GNU Affero General Public
# License, version 3 or (at your option) any later version.
# Distributed WITHOUT ANY WARRANTY; see
# <https://www.gnu.org/licenses/agpl-3.0.html>.

# Phase 3 of the in-container Gendl image build (docker/Dockerfile):
# assemble the gdl/ home the executable expects beside itself, from
# the checkout, the bundled Quicklisp tree, the executable phase 2
# saved, and the base image's Lisp installation.
#
# This is the docker edition of the three template maps the Genworks
# build manager applies to a Gendl distribution
# (template-maps/linux-gendl-<impl>-{genworks,staging}-map.sexp and
# linux-gendl-<impl>-map.sexp).  Keep the two in step: a new static
# tree an application ships needs a line in the map AND a line here.
#
# Usage: assemble-gdl-home.sh IMPL GENDL_SRC QUICKLISP_SRC STAGING IMPL_HOME DEST
#   IMPL           ccl | sbcl
#   GENDL_SRC      the checkout (e.g. /src/gendl)
#   QUICKLISP_SRC  the bundled Quicklisp tree (e.g. /src/quicklisp)
#   STAGING        where phase 2 left gdl-<impl>
#   IMPL_HOME      the base image's Lisp home: ccl's source tree
#                  (CCL_DEFAULT_DIRECTORY) or SBCL_HOME
#   DEST           the gdl/ directory to create (e.g. /opt/gendl/gdl)

set -euo pipefail

impl="$1"; gendl="$2"; ql="$3"; staging="$4"; impl_home="$5"; dest="$6"
here="$(cd "$(dirname "$0")" && pwd)"

# Compiled files never ride along (the manager filters "fsl$"; SBCL's
# fasls are covered too).
RSYNC="rsync -a --exclude=*.fsl --exclude=*.fasl --exclude=*.lx64fsl --exclude=*.dx64fsl"

# The home of a Quicklisp-installed system, from the dist's installed
# index -- what "<cl-pdf>/afm/" means in a template map.
ql_system_home () {
    local index="$ql/dists/quicklisp/installed/systems/$1.txt"
    [ -f "$index" ] || { echo "assemble-gdl-home: no installed system $1 in $ql" >&2; exit 1; }
    dirname "$ql/$(head -n 1 "$index")"
}

copy_dir () {  # source-dir target-dir
    [ -d "$1" ] || { echo "assemble-gdl-home: missing directory $1" >&2; exit 1; }
    mkdir -p "$2"
    $RSYNC "$1/" "$2/"
}

copy_file () {  # source-file target-file
    [ -f "$1" ] || { echo "assemble-gdl-home: missing file $1" >&2; exit 1; }
    mkdir -p "$(dirname "$2")"
    cp -p "$1" "$2"
}

mkdir -p "$dest/program"

# --- staging map: the executable ---------------------------------------
copy_file "$staging/gdl-$impl" "$dest/program/gdl-$impl"
chmod 755 "$dest/program/gdl-$impl"

# --- genworks map: the checkout and the Quicklisp tree -------------------
copy_dir  "$gendl/emacs"                              "$dest/emacs"
copy_dir  "$(ql_system_home cl-pdf)/afm"              "$dest/afm"
copy_dir  "$(ql_system_home cl-typesetting)/hyphen-patterns" "$dest/hyphen-patterns"
copy_dir  "$(ql_system_home zacl)/test-certs"         "$dest/test-certs"

copy_file "$ql/asdf.lisp"                             "$dest/quicklisp/asdf.lisp"
copy_dir  "$ql/cache"                                 "$dest/quicklisp/cache"
copy_dir  "$ql/dists"                                 "$dest/quicklisp/dists"
copy_dir  "$ql/quicklisp"                             "$dest/quicklisp/quicklisp"
copy_dir  "$ql/local-projects"                        "$dest/quicklisp/local-projects"
copy_file "$ql/setup.lisp"                            "$dest/quicklisp/setup.lisp"
copy_file "$ql/slime-helper.el"                       "$dest/quicklisp/slime-helper.el"

copy_dir  "$gendl/gwl/static"                         "$dest/static"
copy_dir  "$gendl/apps/geysr/static"                  "$dest/geysr-static"
copy_dir  "$gendl/apps/sluice/static"                 "$dest/sluice-static"

copy_file "$here/gdlinit.cl"                          "$dest/gdlinit.cl"
copy_file "$here/run-gdl"                             "$dest/../run-gdl"
chmod 755 "$dest/../run-gdl"
copy_file "$here/configure-glime.el"                  "$dest/emacs/configure-glime.el"
copy_file "$here/load-ql.lisp"                        "$dest/program/load-ql.lisp"

# --- implementation map: what the executable needs from its Lisp ---------
case "$impl" in
    ccl)
        # The saved application's ccl-directory is the directory it
        # lives in; the interface database and the tools go with it.
        copy_dir "$impl_home/library"        "$dest/program/library"
        copy_dir "$impl_home/tools"          "$dest/program/tools"
        # The interface database of the Lisp's own architecture:
        # x86-headers64 on amd64, arm64-headers on arm64.
        headers=""
        for h in x86-headers64 arm64-headers; do
            if [ -d "$impl_home/$h" ]; then
                copy_dir "$impl_home/$h" "$dest/program/$h"
                headers="$h"
            fi
        done
        [ -n "$headers" ] || { echo "assemble-gdl-home: no interface database under $impl_home" >&2; exit 1; }
        ;;
    sbcl)
        copy_dir "$impl_home"                "$dest/program/sbcl"
        ;;
    *)
        echo "assemble-gdl-home: unknown implementation $impl" >&2; exit 1 ;;
esac

echo "assemble-gdl-home: $dest assembled for $impl"
du -sh "$dest"
