FROM debian:latest

# What this image can DO, readable off the image manifest -- the single
# source of truth for image capabilities.  Deployment tooling (Basalt
# and its relatives) states what a role requires -- an engine role
# requires "gendl" -- and verifies the match at start-up.  The label
# key is the tooling's, shared across the image family; the value is
# this engine's.
LABEL basilisk.capabilities="gendl"

ARG DEBIAN_FRONTEND=noninteractive
ARG CONT_USER=gendl-user
ARG DOCKER_CLI_VERSION=29.0.2

RUN apt-get -y update && apt-get -y upgrade && apt-get -y autoremove && \
    apt-get -y install openssl libssl-dev iputils-ping telnet ghostscript \
    wamerican rsync curl zlib1g-dev libc6-dev procps && \
    rm -rf /var/cache/apt/* && apt-get clean && \
    groupadd -g 1000 $CONT_USER && \
    useradd -rm -s /bin/bash -u 1000 -g $CONT_USER $CONT_USER && \
    ln -s /home /Users && \
    mkdir -p /opt/ && chown -R $CONT_USER:$CONT_USER /opt && \
    mkdir -p /src/ && chown -R $CONT_USER:$CONT_USER /src && \
    ln -s /projects /home/${CONT_USER}/projects && \
    curl -fsSL https://download.docker.com/linux/static/stable/x86_64/docker-${DOCKER_CLI_VERSION}.tgz | \
    tar xz --strip-components=1 -C /usr/local/bin docker/docker && \
    chmod +x /usr/local/bin/docker	  


COPY --chown=$CONT_USER:$CONT_USER gendl/. /opt/gendl/

COPY --chown=$CONT_USER:$CONT_USER ./gendl-src/ /src/gendl/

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
