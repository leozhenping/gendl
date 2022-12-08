FROM ubuntu:latest

ARG DEBIAN_FRONTEND=noninteractive

ENV swank_port=4200
ENV gwl_port=9080


EXPOSE $swank_port
EXPOSE $gwl_port

RUN apt-get -y update && apt-get -y upgrade

RUN  apt-get -y install openssl libssl-dev iputils-ping telnet git git-flow ghostscript && \
     rm -rf /var/cache/apk/* && apt-get clean && groupadd -g 1000 gendl-user && \
     useradd -rm -s /bin/bash -u 1000 -g root -G sudo  gendl-user && ln -s /home /Users

RUN apt-get -y update && apt-get -y upgrade

RUN apt -y install pip

RUN pip install indic_transliteration -U && \
    pip install git+https://github.com/indic-transliteration/indic_transliteration_py/@master -U


RUN mkdir -p /opt

COPY --chown=gendl-user:gendl-user gendl-build/  /opt/gendl/

COPY --chown=gendl-user:gendl-user gendl/docker/run-gendl-swank /home/gendl-user/run-gendl-swank

USER gendl-user

WORKDIR /home/gendl-user
ENV HOME=/home/gendl-user
RUN /opt/gendl/gdl/program/gdl-ccl -n -b -e "(progn (gendl::initialize)(gendl:load-quicklisp))" < /dev/null

USER root

CMD /home/gendl-user/run-gendl-swank







