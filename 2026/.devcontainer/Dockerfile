FROM debian:12.15

RUN apt-get update && \
    apt-get install -y build-essential curl git gdb man unzip wget && \
    rm -rf /var/lib/apt/lists/*

WORKDIR /

ARG ALIRE_VERSION=2.1.1
COPY ./install_alire.sh /tmp
RUN ALIRE_VERSION=${ALIRE_VERSION} /tmp/install_alire.sh && \
    rm /tmp/install_alire.sh

ARG UID=1000
ARG GID=1000
ARG CONTAINER_USER=devcontainer
RUN addgroup --gid ${GID} ${CONTAINER_USER} && \
    adduser --uid ${UID} --gid ${GID} ${CONTAINER_USER}
