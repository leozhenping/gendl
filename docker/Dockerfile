# syntax=docker/dockerfile:1
#
# The free Gendl images (genworks/gendl:<branch>-ccl and -sbcl), built
# from this checkout on the Common Lisp Foundation's implementation
# images -- gitlab.common-lisp.net/cl-docker-images, published as
# clfoundation/ccl and clfoundation/sbcl on Docker Hub.  The Lisp the
# image runs is the base image's: its kernel, its runtime, its
# version, chosen by BASE_IMAGE.  Until 2026-09 these images unpacked
# a distribution zip the Genworks build manager had produced on the
# runner host, and the Lisp was whatever that host had.
#
# Two stages.  The first builds Gendl on the base image's Lisp in the
# three steps the build manager takes for a distribution:
#   1. build-gendl-image.lisp    compile Gendl and its dependencies into
#                                monolithic fasl bundles (with Quicklisp);
#   2. generate-gendl-image.lisp load the bundles into a bare Lisp, load
#                                swank, save gdl-<impl> (no ASDF inside);
#   3. assemble-gdl-home.sh      lay out gdl/ beside it: the bundled
#                                Quicklisp, the static trees, the Lisp's
#                                own library.
# The second stage is the runtime image: the same base image plus the
# packages the services need, /opt/gendl from the first stage, and
# this checkout at /src/gendl.
#
# Build context (docker/build prepares it): gendl-src/ (this checkout),
# quicklisp-src/ (the bundled Quicklisp tree), lisply-corpus/gendl.sexp,
# commits/ (COMMIT and COMMITS, what the image is built from).
#
# Build arguments:
#   BASE_IMAGE   clfoundation/ccl:<tag> or clfoundation/sbcl:<tag>
#   IMPL         ccl | sbcl, matching BASE_IMAGE
#   GENDL_VERSION  for the Quicklisp pre-warm fallback naming (see below)
#   SBCL_DYNAMIC_SPACE_MB  the dynamic space of the SBCL processes that
#                  compile and save the image (the saved core itself
#                  starts with the runtime's default, as the manager's
#                  builds always have; a deployment that needs more
#                  sets GENDL_HEAP_MB, which run-gendl-services passes
#                  as --dynamic-space-size)

ARG BASE_IMAGE=clfoundation/ccl:1.14-clnet-trixie-slim

# ---- Stage 1: Gendl built on the base image's Lisp ----------------------

FROM ${BASE_IMAGE} AS gendl-build

ARG IMPL=ccl
ARG SBCL_DYNAMIC_SPACE_MB=4096
ARG DEBIAN_FRONTEND=noninteractive
ARG CONT_USER=gendl-user

RUN apt-get -y update && \
    apt-get -y install --no-install-recommends \
        openssl libssl-dev zlib1g-dev libc6-dev rsync ca-certificates \
        g++ cmake make curl && \
    rm -rf /var/lib/apt/lists/* && \
    groupadd -g 1000 $CONT_USER && \
    useradd -rm -s /bin/bash -u 1000 -g $CONT_USER $CONT_USER && \
    mkdir -p /src/staging /opt/gendl && chown -R $CONT_USER:$CONT_USER /src /opt/gendl

# The Manifold library, for mesh booleans (the manifold-mesh system):
# one pinned release compiled here; the runtime image takes its two
# shared libraries and its license from /opt/manifold/runtime.  Ahead of
# the source tree, so that this layer is rebuilt only when the script
# changes.
COPY gendl-src/docker/build-build/build-manifold.sh /tmp/build-manifold.sh
RUN sh /tmp/build-manifold.sh /opt/manifold

# The geometry kernel library of the smlib system, for exact solids:
# SMLib 10 from NVIDIA's open-source usd-brep (Apache License 2.0), one
# pinned commit fetched, checked and compiled here with the wrappers of
# smlib/kernel.  The runtime image takes /opt/smlib/runtime.  Ahead of
# the source tree too, and given only the kernel side of smlib/, so that
# this layer is rebuilt only when that side or the script changes.
COPY gendl-src/docker/build-build/build-smlib-kernel.sh /tmp/build-smlib-kernel.sh
COPY gendl-src/smlib/kernel/ /tmp/smlib/kernel/
COPY gendl-src/smlib/NOTICE /tmp/smlib/NOTICE
RUN sh /tmp/build-smlib-kernel.sh /tmp/smlib /opt/smlib

COPY --chown=$CONT_USER:$CONT_USER gendl-src/ /src/gendl/
COPY --chown=$CONT_USER:$CONT_USER quicklisp-src/ /src/quicklisp/

# The library just built exports every foreign name the Lisp side binds,
# bar the ones smlib/kernel/known-absent.txt lists.
RUN bash /src/gendl/smlib/kernel/check-exports /opt/smlib/runtime/smlib64.so \
         /src/gendl/smlib/source /src/gendl/smlib/kernel/known-absent.txt

ENV GENDL_SOURCE=/src/gendl/ \
    QUICKLISP_SOURCE=/src/quicklisp/ \
    GENDL_STAGING=/src/staging/

# The build runs as the user the image runs as (uid 1000, as the
# build manager builds as its builder user, never root): whatever a
# subsystem's initialization records about the home directory at
# build time -- the Ghostscript probe under ~/bin, for one -- then
# names a directory the running image can read.
USER $CONT_USER
ENV HOME=/home/$CONT_USER

# 1. compile
RUN cd /src/gendl && \
    case "$IMPL" in \
      ccl)  ccl -n -b -l docker/build-build/build-gendl-image.lisp ;; \
      sbcl) sbcl --dynamic-space-size ${SBCL_DYNAMIC_SPACE_MB} --non-interactive \
                 --no-sysinit --no-userinit \
                 --load docker/build-build/build-gendl-image.lisp ;; \
      *) echo "Unknown IMPL ${IMPL} (ccl or sbcl)" >&2; exit 1 ;; \
    esac && \
    test -s /src/staging/gendl-fasls.sexp

# 2. generate
RUN cd /src/gendl && \
    case "$IMPL" in \
      ccl)  ccl -n -b -l docker/build-build/generate-gendl-image.lisp ;; \
      sbcl) sbcl --dynamic-space-size ${SBCL_DYNAMIC_SPACE_MB} --non-interactive \
                 --no-sysinit --no-userinit \
                 --load docker/build-build/generate-gendl-image.lisp ;; \
    esac && \
    test -x /src/staging/gdl-${IMPL}

# 3. assemble gdl/
RUN case "$IMPL" in \
      ccl)  impl_home=/usr/local/src/ccl ;; \
      sbcl) impl_home=/usr/local/lib/sbcl ;; \
    esac && \
    bash /src/gendl/docker/build-build/assemble-gdl-home.sh \
         "$IMPL" /src/gendl /src/quicklisp /src/staging "$impl_home" /opt/gendl/gdl

# ---- Stage 2: the runtime image -----------------------------------------

FROM ${BASE_IMAGE}

ARG BASE_IMAGE
ARG IMPL=ccl
ARG GENDL_COMMIT=unknown
ARG QUICKLISP_REF=unknown

# What this image can DO, readable off the image manifest -- the single
# source of truth for image capabilities.  Deployment tooling (Basalt
# and its relatives) states what a role requires -- an engine role
# requires "gendl" -- and verifies the match at start-up.  The label
# key is the tooling's, shared across the image family; the value is
# this engine's.
LABEL basilisk.capabilities="gendl"
LABEL org.opencontainers.image.base.name="${BASE_IMAGE}"
LABEL gendl.lisp="${IMPL}"
LABEL org.opencontainers.image.revision="${GENDL_COMMIT}"
LABEL gendl.quicklisp="${QUICKLISP_REF}"

ARG DEBIAN_FRONTEND=noninteractive
ARG CONT_USER=gendl-user
ARG DOCKER_CLI_VERSION=29.0.2

RUN apt-get -y update && apt-get -y upgrade && apt-get -y autoremove && \
    apt-get -y install openssl libssl-dev iputils-ping telnet ghostscript \
    wamerican rsync curl zlib1g-dev libc6-dev procps libturbojpeg0 && \
    rm -rf /var/cache/apt/* && apt-get clean && \
    groupadd -g 1000 $CONT_USER && \
    useradd -rm -s /bin/bash -u 1000 -g $CONT_USER $CONT_USER && \
    ln -s /home /Users && \
    mkdir -p /opt/ && chown -R $CONT_USER:$CONT_USER /opt && \
    mkdir -p /src/ && chown -R $CONT_USER:$CONT_USER /src && \
    ln -s /projects /home/${CONT_USER}/projects && \
    curl -fsSL https://download.docker.com/linux/static/stable/$(uname -m)/docker-${DOCKER_CLI_VERSION}.tgz | \
    tar xz --strip-components=1 -C /usr/local/bin docker/docker && \
    chmod +x /usr/local/bin/docker

COPY --from=gendl-build --chown=$CONT_USER:$CONT_USER /opt/gendl/ /opt/gendl/

# Mesh booleans: the Manifold library (Apache License 2.0) and its C
# binding, where the system's loader finds them, with the license.
# GENDL_MESH_BOOLEANS says the image is meant to have them, which the
# regression suite holds it to.
COPY --from=gendl-build /opt/manifold/runtime/libmanifold.so.3 \
                        /opt/manifold/runtime/libmanifoldc.so.3 /usr/local/lib/
COPY --from=gendl-build /opt/manifold/runtime/LICENSE /opt/manifold/runtime/VERSION \
                        /usr/local/share/doc/manifold/
RUN ldconfig
ENV GENDL_MESH_BOOLEANS=manifold

# Exact solids: the smlib system's kernel library, built on NVIDIA's
# open-source usd-brep, where smlib::library-path looks for it under the
# Gendl home, and beside it Gendl's notice for it, the kernel's license
# (Apache License 2.0) and the release it was built from.  The directory
# is named for smlib::*release*.
COPY --from=gendl-build --chown=$CONT_USER:$CONT_USER /opt/smlib/runtime/ \
                        /opt/gendl/gdl/geom-kernel/SMLib10.0.1/
# GENDL_SOLIDS says the image is meant to have that kernel, which the
# regression suite holds it to.  A container run with GENDL_SOLIDS=none
# stays on the Batten kernel instead: the library is then not opened.
ENV GENDL_SOLIDS=smlib

# What this image was built from, readable by a program running on it:
# /opt/gendl/COMMIT is Gendl's commit, /opt/gendl/COMMITS a line "name
# commit branch origin" for every repository built in (docker/build writes
# both), and GENDL_COMMIT says Gendl's in the environment.  An image
# built FROM this one inherits GENDL_COMMIT; one that brings its own
# Gendl sets it again.
COPY --chown=$CONT_USER:$CONT_USER ./commits/ /opt/gendl/
ENV GENDL_COMMIT=${GENDL_COMMIT}

COPY --chown=$CONT_USER:$CONT_USER gendl-src/ /src/gendl/

# The Lisply corpus of this checkout (lisply-mcp CORPUS.md), built by
# docker/build; the label tells a deployment where to find it, and it
# copies the file out (never the source) for the console's search.
COPY --chown=$CONT_USER:$CONT_USER ./lisply-corpus/gendl.sexp /opt/gendl/lisply-corpus/gendl.sexp
LABEL lisply.corpus="/opt/gendl/lisply-corpus/gendl.sexp"

USER $CONT_USER

RUN cp /src/gendl/docker/build-build/run-gendl-services \
       /src/gendl/docker/build-build/run-pipeline-tests.sh \
       /src/gendl/docker/build-build/start-services.lisp \
       /src/gendl/docker/build-build/pipeline-tests.lisp \
       /src/gendl/docker/build-build/prewarm-quicklisp.lisp \
       /opt/gendl/ && \
    chmod +x /opt/gendl/run-pipeline-tests.sh && \
    chmod +x /opt/gendl/run-gendl-services && \
    cp -ar /src/gendl/regression/ /opt/gendl-regression/

USER root

RUN cp /src/gendl/docker/build-build/etc/rc.local /etc/

RUN chmod +x /opt/gendl/run-pipeline-tests.sh

USER $CONT_USER
WORKDIR /home/$CONT_USER
ENV HOME=/home/$CONT_USER

ARG GENDL_VERSION=""
# Pre-warm quicklisp at image build time so container startups skip the
# canonical->home quicklisp copy that load-quicklisp otherwise performs on
# first call in every fresh container.  Primary path runs the Lisp (mirrors
# gdl/docker/Dockerfile.enterprise); fallback is a plain copy, since CCL
# has previously been unable to run in docker build contexts (see the
# pipeline-tests note below).  The docker/build script supplies
# GENDL_VERSION for the fallback naming.
RUN cd /opt/gendl && \
    if [ -f ./gdl/program/gdl-ccl ]; then gdlexe=gdl-ccl; else gdlexe=gdl-sbcl; fi && \
    prewarm_ok=false && \
    for attempt in 1 2 3; do \
        if timeout -k 15 180 ./gdl/program/${gdlexe} --load ./prewarm-quicklisp.lisp </dev/null; then \
            prewarm_ok=true; break; \
        else \
            echo "prewarm attempt ${attempt} failed (CCL crash or silent hang in build context, Clozure/ccl#85; success normally takes ~5s so 180s is ample); cleaning up and retrying..."; \
            rm -rf "$HOME"/quicklisp-gendl-*; \
        fi; \
    done && \
    if $prewarm_ok && \
       ls -d "$HOME"/quicklisp-gendl-* >/dev/null 2>&1; then \
        echo "Quicklisp pre-warmed via ${gdlexe}."; \
    elif [ -n "$GENDL_VERSION" ]; then \
        cp -a ./gdl/quicklisp "$HOME/quicklisp-gendl-${GENDL_VERSION}" && \
        echo "Quicklisp pre-copied (${gdlexe} would not run in build context)."; \
    else \
        echo "WARNING: quicklisp pre-warm skipped: ${gdlexe} would not run and no GENDL_VERSION provided."; \
    fi

# can't run CCL in build context for pipeline-tests (likely ASLR issues)
# RUN /opt/gendl/run-pipeline-tests.sh

ENTRYPOINT []
CMD ["/etc/rc.local"]
