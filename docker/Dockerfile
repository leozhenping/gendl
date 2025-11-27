FROM debian:latest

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

USER $CONT_USER

RUN cp /src/gendl/docker/build-build/run-gendl-services \
       /src/gendl/docker/build-build/run-pipeline-tests.sh \
       /src/gendl/docker/build-build/start-services.lisp \
       /src/gendl/docker/build-build/pipeline-tests.lisp \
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

# can't run CCL in build context for pipeline-tests (likely ASLR issues)
# RUN /opt/gendl/run-pipeline-tests.sh 

ENTRYPOINT [] 
CMD ["/etc/rc.local"]
