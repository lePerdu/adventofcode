#!/bin/sh

set -ex

mkdir /tmp/alr
wget -O /tmp/alr/alr.zip \
    "https://github.com/alire-project/alire/releases/download/v${ALIRE_VERSION}/alr-${ALIRE_VERSION}-bin-x86_64-linux.zip"
unzip /tmp/alr/alr.zip -d /tmp/alr
mv /tmp/alr/bin/alr /usr/local/bin
rm -r /tmp/alr
