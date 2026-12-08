FROM ubuntu:24.04

ENV LANG=C.UTF-8

RUN apt-get update \
    && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
        autoconf automake build-essential gettext git gnulib guile-3.0-dev \
        libffi-dev libgirepository1.0-dev libtool pkg-config texinfo texlive \
    && rm -rf /var/lib/apt/lists/*

WORKDIR /app
COPY . .
