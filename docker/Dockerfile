FROM debian:latest

ARG DEBIAN_FRONTEND=noninteractive

RUN apt-get -y update && apt-get -y upgrade && apt-get -y autoremove && \
    apt-get -y install openssl libssl-dev iputils-ping telnet ghostscript \
    wamerican rsync curl \
    zlib1g-dev libc6-dev && \
    rm -rf /var/cache/apt/* && apt-get clean

# Install Docker CLI using static binary (matching lisply-mcp and skewed-emacs approach)
RUN curl -fsSL https://download.docker.com/linux/static/stable/x86_64/docker-24.0.7.tgz | tar xz --strip-components=1 -C /usr/local/bin docker/docker \
    && chmod +x /usr/local/bin/docker

#RUN deluser ubuntu && \
#    groupadd -g 1000 gendl-user && \
#    useradd -rm -s /bin/bash -u 1000 -g gendl-user -G sudo gendl-user && \
#    ln -s /home /Users

RUN groupadd -g 1000 gendl-user && \
    useradd -m -s /bin/bash -u 1000 -g gendl-user gendl-user && \
    ln -s /home /Users


RUN mkdir -p /opt/gendl && chown gendl-user:gendl-user /opt/gendl/ && \
    mkdir -p /home/gendl-user/projects && \
    chown gendl-user:gendl-user /home/gendl-user/projects && \
    ln -s /home/gendl-user/projects /projects  


COPY --chown=gendl-user:gendl-user gendl-build/. /opt/gendl/
RUN rm /opt/gendl/run-gdl
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/run-gendl-services /opt/gendl/run-gendl-services
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/start-services.lisp /opt/gendl/gdl/start-services.lisp
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/etc/rc.local /etc/rc.local
COPY --chown=gendl-user:gendl-user gendl/docker/pipeline-tests.lisp /opt/gendl/gdl/pipeline-tests.lisp
COPY --chown=gendl-user:gendl-user ./gendl/regression/ /opt/gendl-regression/

# Copy CLAUDE.md documentation files for backend access
RUN mkdir -p /projects/gendl/gwl/lisply-backend
COPY --chown=gendl-user:gendl-user ./gendl/CLAUDE.md /projects/gendl/CLAUDE.md
COPY --chown=gendl-user:gendl-user ./gendl/gwl/lisply-backend/CLAUDE.md /projects/gendl/gwl/lisply-backend/CLAUDE.md


USER gendl-user

# Verify gdl-ccl binary and its dependencies
RUN if [ -e /opt/gendl/gdl/program/gdl-ccl ]; then \
        echo "Checking gdl-ccl binary..."; \
        ldd /opt/gendl/gdl/program/gdl-ccl || true; \
        /opt/gendl/gdl/program/gdl-ccl --version || true; \
    else \
        echo "gdl-ccl not found, will fall back to gdl-sbcl"; \
    fi

WORKDIR /home/gendl-user

# Copy a helper script to run pipeline tests
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/run-pipeline-tests.sh /opt/gendl/run-pipeline-tests.sh
RUN chmod +x /opt/gendl/run-pipeline-tests.sh

# Run pipeline tests with a 60-second timeout
RUN /opt/gendl/run-pipeline-tests.sh


USER root

RUN chown gendl-user /opt

CMD ["/etc/rc.local"]