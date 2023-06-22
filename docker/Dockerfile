FROM ubuntu:latest

ARG DEBIAN_FRONTEND=noninteractive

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
RUN rm /opt/gendl/run-gdl
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/run-gendl-services /opt/gendl/run-gendl-services
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/start-services.lisp /opt/gendl/gdl/start-services.lisp
COPY --chown=gendl-user:gendl-user gendl/docker/build-build/etc/rc.local /etc/rc.local
COPY --chown=gendl-user:gendl-user gendl/docker/pipeline-tests.lisp /opt/gendl/gdl/pipeline-tests.lisp
COPY --chown=gendl-user:gendl-user ./gendl/regression/ /opt/gendl-regression/ 

USER gendl-user
WORKDIR /home/gendl-user
ENV HOME=/home/gendl-user


# RUN /opt/gendl/gdl/program/gdl-ccl -n -b -e "(progn (gendl::initialize)(gendl:load-quicklisp))" < /dev/null
    
RUN test -e /opt/gendl/gdl/program/gdl-ccl && \
    (echo "CCL install detected, running gdl-ccl" && \
     /opt/gendl/gdl/program/gdl-ccl -n -b -e "(progn (gendl::initialize)(gendl:load-quicklisp))" < /dev/null  && \
     export START_HTTP=true && /opt/gendl/gdl/program/gdl-ccl -n -b -l /opt/gendl/gdl/start-services.lisp < /opt/gendl/gdl/pipeline-tests.lisp) || \
     (echo "CCL not detected, running gdl-sbcl" && \
     /opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --eval "(progn (gendl::initialize)(gendl:load-quicklisp))" < /dev/null && \
     export START_HTTP=true && /opt/gendl/gdl/program/gdl-sbcl --no-sysinit --no-userinit --non-interactive --load /opt/gendl/gdl/start-services.lisp < /opt/gendl/gdl/pipeline-tests.lisp )
    

#RUN export START_HTTP=true && /opt/gendl/gdl/program/gdl-ccl -n -b -l /opt/gendl/gdl/start-services.lisp < /opt/gendl/gdl/pipeline-tests.lisp


USER root
CMD /etc/rc.local







