FROM debian:latest

ARG DEBIAN_FRONTEND=noninteractive

ARG CONT_USER=gendl-user

RUN apt-get -y update && apt-get -y upgrade && apt-get -y autoremove && \
    apt-get -y install openssl libssl-dev iputils-ping telnet ghostscript \
    wamerican rsync curl zlib1g-dev libc6-dev procps && \
    rm -rf /var/cache/apt/* && apt-get clean && \
    groupadd -g 1000 $CONT_USER && \
    useradd -rm -s /bin/bash -u 1000 -g $CONT_USER $CONT_USER && \
    ln -s /home /Users && \
    mkdir -p /opt/ && chown -R $CONT_USER:$CONT_USER /opt && \
    mkdir -p /src/ && chown -R $CONT_USER:$CONT_USER /src && \
    curl -fsSL https://download.docker.com/linux/static/stable/x86_64/docker-24.0.7.tgz | \
    tar xz --strip-components=1 -C /usr/local/bin docker/docker && \
    chmod +x /usr/local/bin/docker	  

COPY --chown=$CONT_USER:$CONT_USER gendl/. /opt/gendl/
COPY --chown=$CONT_USER:$CONT_USER gendl-src/docker/build-build/run-gendl-services \
                                   gendl-src/docker/build-build/run-pipeline-tests.sh \    
                                   ./gendl-src/CLAUDE.md /opt/gendl/
COPY --chown=$CONT_USER:$CONT_USER  gendl-src/docker/build-build/start-services.lisp \
                                    gendl-src/docker/build-build/pipeline-tests.lisp \
  ./gendl-src/CLAUDE.md /opt/gendl/gdl/
COPY --chown=$CONT_USER:$CONT_USER gendl-src/docker/build-build/etc/rc.local /etc/
COPY --chown=$CONT_USER:$CONT_USER ./gendl-src/regression/ /opt/gendl-regression/
COPY --chown=$CONT_USER:$CONT_USER ./gendl-src/gwl/lisply-backend/CLAUDE.md /opt/gendl/CLAUDE-Lisply.md
COPY --chown=$CONT_USER:$CONT_USER ./gendl-src/ /src/gendl/


RUN chown $CONT_USER /opt
RUN chmod +x /opt/gendl/run-pipeline-tests.sh 

USER $CONT_USER
WORKDIR /home/$CONT_USER
ENV HOME=/home/$CONT_USER

RUN /opt/gendl/run-pipeline-tests.sh

ENTRYPOINT [] 
CMD ["/etc/rc.local"]
