FROM ubuntu:24.04

ENV LANG=C.UTF-8

RUN apt-get update \
    && DEBIAN_FRONTEND=noninteractive apt-get install -y --no-install-recommends \
        build-essential gobject-introspection guile-3.0-dev libgirepository1.0-dev libffi-dev \
        pkg-config gir1.2-gtk-4.0 gir1.2-gsound-1.0 \
        libcanberra-pulse sound-theme-freedesktop \
        adwaita-icon-theme dconf-gsettings-backend gsettings-desktop-schemas \
        dbus-x11 xauth xvfb \
    && rm -rf /var/lib/apt/lists/*

COPY guile_gi-*.tar.gz /input/
RUN mkdir /source /build \
    && tar -xzf /input/guile_gi-*.tar.gz -C /source --strip-components=1 \
    && cd /build \
    && command -v g-ir-scanner \
    && /source/configure --prefix=/usr/local --enable-hardening --enable-introspection \
    && make -j"$(nproc)" \
    && (xvfb-run -a make check || { cat test-suite.log; exit 1; }) \
    && grep -Fx ':test-result: PASS init' test/gtk.trs \
    && grep -Fx ':test-result: PASS class-init gets a GtkWidgetClass' test/gtk4-template.trs \
    && make install \
    && guile --no-auto-compile -c '(use-modules (gi))' \
    && test -r /usr/local/share/doc/guile-gi/gtk4-sound.scm \
    && rm -rf /source /build /input
